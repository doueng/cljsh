(ns cljsh.repl
  "The interactive loop: JLine 4 for editing (vi keys with fish's emacs keys
  in insert mode from cljsh.keymap, cljsh.edit's actions, history, completion,
  highlighting, autosuggestions), the fish prompt and T223 cursor rules,
  then classify, evaluate or run, and print."
  (:require [clojure.string :as str]
            [cljsh.state :as st]
            [cljsh.prompt :as prompt])
  (:import [org.jline.reader LineReader LineReaderBuilder Parser ParsedLine EOFError Completer Highlighter Candidate
            Widget Reference UserInterruptException EndOfFileException LineReader$SuggestionType Parser$ParseContext]
           [org.jline.terminal Terminal TerminalBuilder Terminal$Signal Terminal$SignalHandler]
           [org.jline.keymap KeyMap]
           [org.jline.utils AttributedString AttributedStringBuilder AttributedStyle]))

;; ------------------------------------------------------------ cursor (T223)

;; Only state is loaded before the first prompt; the rest loads on a
;; background thread while the prompt is up (see preload!).
;; A lazy fn waits for preload! first: two threads loading the same
;; namespace at once can deadlock or see it half made (an Enter typed
;; under the instant prompt did).
(defonce ^:private preloaded (atom nil))
(defmacro ^:private lazy [sym] `(fn [& args#] (some-> @preloaded deref) (apply (requiring-resolve '~sym) args#)))
(def ^:private incomplete? (lazy cljsh.parse/incomplete?))
(def ^:private take-tty! (lazy cljsh.exec/take-tty!))
(def ^:private reap-jobs! (lazy cljsh.exec/reap-jobs!))
(def ^:private kill (lazy cljsh.posix/kill))
(def ^:private resume-report (lazy cljsh.resume/report))
(def ^:private may-exit? (lazy cljsh.exec/may-exit?))
(def ^:private hangup-jobs! (lazy cljsh.exec/hangup-jobs!))
(def ^:private history-lines (lazy cljsh.history/lines))
(def ^:private history-add! (lazy cljsh.history/add!))

(defn preload!
  "Loads everything the first line needs, off the main thread."
  []
  (reset! preloaded (future (try (require 'cljsh.run 'cljsh.complete 'cljsh.table 'cljsh.edit 'cljsh.guixenv)
                                  ;; Before the first line runs: the Guix session's
                                  ;; variables when started from a stripped env (T219).
                                  ((resolve 'cljsh.guixenv/load!) st/env)
                                  (catch Throwable _ nil)))))

(def cursor-insert "\u001b[?25l")             ; no cursor in insert mode
(def cursor-normal "\u001b[?25h\u001b[4 q")   ; underscore in normal mode
(def cursor-command "\u001b[?25h\u001b[0 q")  ; a command gets the terminal's cursor

(defn- emit! [^Terminal t s] (doto (.writer t) (.print ^String s) (.flush)))

;; ------------------------------------------------------------ prompt

(def ^:private prompt-str cljsh.prompt/prompt-str)

;; ------------------------------------------------------------ parser

(defn- words-of
  "Splits line into completion words with their start offsets."
  [^String line]
  (let [n (count line)]
    (loop [i 0 start nil acc []]
      (if (>= i n)
        (cond-> acc start (conj [start n]))
        (let [c (.charAt line i)]
          (if (or (Character/isWhitespace c) (#{\( \) \[ \] \{ \} \| \; \& \"} c))
            (recur (inc i) nil (cond-> acc start (conj [start i])))
            (recur (inc i) (or start i) acc)))))))

(defn parsed-line [^String line cursor]
  (let [spans (words-of line)
        idx (or (first (keep-indexed (fn [i [s e]] (when (<= s cursor e) i)) spans)) -1)
        spans (if (neg? idx)
                (let [k (count (take-while (fn [[s _]] (< s cursor)) spans))]
                  (vec (concat (take k spans) [[cursor cursor]] (drop k spans))))
                spans)
        idx (if (neg? idx) (count (take-while (fn [[s _]] (< s cursor)) (remove #(= % [cursor cursor]) spans))) idx)
        words (mapv (fn [[s e]] (subs line s e)) spans)
        [ws _] (nth spans idx)]
    (reify ParsedLine
      (word [_] (nth words idx))
      (wordCursor [_] (- cursor ws))
      (wordIndex [_] idx)
      (words [_] words)
      (line [_] line)
      (cursor [_] cursor))))

(def line-parser
  (reify Parser
    (parse [_ line cursor ctx]
      (when (and (= ctx Parser$ParseContext/ACCEPT_LINE) (incomplete? line))
        (throw (EOFError. -1 -1 "incomplete")))
      (parsed-line line cursor))))

;; ------------------------------------------------------------ completion and highlighting
;; Loaded on first use (cljsh.complete) so the first prompt comes sooner.

(def completer
  (reify Completer
    (complete [_ reader line candidates]
      (some-> @preloaded deref)
      ((requiring-resolve 'cljsh.complete/complete) reader line candidates))))

(def highlighter
  (reify Highlighter
    (highlight [_ reader buffer]
      ;; Plain until preload! has loaded cljsh.complete: never block a keystroke on loading.
      (if-let [h (and (find-ns 'cljsh.complete) (resolve 'cljsh.complete/highlight))]
        (h buffer)
        (AttributedString. ^CharSequence buffer)))
    (setErrorPattern [_ _])
    (setErrorIndex [_ _])))

;; ------------------------------------------------------------ evaluation and printing

(defonce ^:private nrepl (atom nil))

(defn start-nrepl!
  "Starts an nREPL server in this shell (live redefinition of commands and
  functions from your editor) and writes .nrepl-port in the config folder."
  [port]
  (if-let [s @nrepl]
    {:nrepl-port (:port s)}
    (let [start (requiring-resolve 'babashka.nrepl.server/start-server!)
          srv (start {:host "127.0.0.1" :port (or port 0) :quiet true})
          port (.getLocalPort ^java.net.ServerSocket (:socket srv))
          f (str (st/home) "/.config/cljsh/.nrepl-port")]
      (reset! nrepl {:server srv :port port})
      (clojure.java.io/make-parents f)
      (spit f (str port))
      {:nrepl-port port})))

(defonce ^:private reader-ref (atom nil))

(defn history-table []
  (map-indexed (fn [i l] {:index i :command l}) (history-lines)))

(def ^:private print-value (lazy cljsh.run/print-value))
(def ^:private print-error (lazy cljsh.run/print-error))
(def ^:private eval-line (lazy cljsh.run/eval-line))

(defn- run-guarded
  "eval-line on a worker thread, so Ctrl+C can interrupt Clojure code. A
  thread that ignores the interrupt is left behind after a second."
  [line ^Terminal t]
  (let [worker (atom nil)
        interrupted-at (atom nil)
        fut (future
              (reset! worker (Thread/currentThread))
              (try (eval-line line #(print-value % t))
                   (catch Throwable e e)))]
    (reset! st/interrupt-hook
            (fn []
              (reset! interrupted-at (System/currentTimeMillis))
              (doseq [g @st/current-pgids] (kill (- g) 2))
              (when-let [w @worker] (.interrupt ^Thread w))))
    (let [r (loop []
              (let [r (try (deref fut 50 ::pending)
                           ;; This thread interrupted: as Ctrl+C, never the shell's end.
                           (catch InterruptedException _
                             (when-let [f @st/interrupt-hook] (f))
                             ::pending))]
                (if (and (= r ::pending) @interrupted-at (> (- (System/currentTimeMillis) @interrupted-at) 1000))
                  (ex-info "interrupted; the evaluation ignored it and keeps running in the background" {:exit 130})
                  (if (= r ::pending) (recur) r))))]
      (reset! st/interrupt-hook nil)
      (reset! st/current-pgids #{})
      (take-tty!)
      r)))

;; ------------------------------------------------------------ the loop

(defn- wrap-widgets!
  "Emits the T223 cursor codes whenever a widget changes the vi keymap."
  [^LineReader r ^Terminal t]
  (let [widgets (.getWidgets r)
        last-map (atom nil)]
    (doseq [[k ^Widget w] (into {} widgets)]
      (.put widgets k
            (reify Widget
              (apply [_]
                (let [res (.apply w)
                      km (.getKeyMap r)]
                  (when (not= km @last-map)
                    (reset! last-map km)
                    (emit! t (if (#{LineReader/VIINS LineReader/MAIN} km) cursor-insert cursor-normal)))
                  res)))))
    last-map))

(def ^:private edit-step (lazy cljsh.edit/step))
(def ^:private edit-sync (lazy cljsh.edit/sync))
(def ^:private edit-state (lazy cljsh.edit/state))
(def ^:private edit-enter (lazy cljsh.edit/enter))
(def ^:private run-line (lazy cljsh.exec/run-line))
(def ^:private parse-line (lazy cljsh.parse/parse))

(defn- set-buffer! [^LineReader r {:keys [buf cur]}]
  (let [b (.getBuffer r)]
    (when (not= buf (str b)) (.clear b) (.write b ^CharSequence buf))
    (.cursor b (int cur))))

(defn- edit-in-editor!
  "Ctrl+X Ctrl+E: the line in $VISUAL or $EDITOR, run as a foreground job with
  the terminal's own modes; the saved text comes back as the line, as in fish."
  [^LineReader r ^Terminal t]
  (let [f (java.io.File/createTempFile "cljsh-line" ".clj")
        attrs (.getAttributes t)
        editor (or (some #(not-empty (get @st/env %)) ["VISUAL" "EDITOR"]) "vi")]
    (try
      (spit f (str (.getBuffer r)))
      (emit! t cursor-command)
      (prompt/restore-tty!)
      (run-line (parse-line (str editor " '" (.getPath f) "'")) {:mode :interactive :emit (fn [_])})
      (take-tty!)
      (.setAttributes t attrs)
      (emit! t cursor-insert)
      (let [s (str/replace (slurp f) #"\n+$" "")]
        (set-buffer! r {:buf s :cur (count s)}))
      ;; The editor drew on the alternate screen, so JLine's picture of
      ;; the line still holds: redisplay just changes what changed.
      (finally (.delete f)
               (.callWidget r LineReader/REDISPLAY)))))

(defn- action-widget
  "The JLine widget for keymap action a: a JLine widget name, one of cljsh.repl's
  own (:clear-screen, :edit-in-editor, :nothing), or a cljsh.edit action."
  [^LineReader r ^Terminal t es a]
  (cond
    (string? a) (reify Widget (apply [_] (.callWidget r ^String a) true))
    (= a :nothing) (reify Widget (apply [_] true))
    (= a :clear-screen) (reify Widget (apply [_] (.callWidget r LineReader/CLEAR_SCREEN) true))
    (= a :edit-in-editor) (reify Widget (apply [_] (edit-in-editor! r t) true))
    ;; Your fish's Ctrl+O and Tab: at an empty prompt, a folder back or
    ;; forward; elsewhere Ctrl+O does nothing and Tab completes.
    (#{:prevd-if-empty :nextd-if-empty} a)
    (reify Widget
      (apply [_]
        (let [b (.getBuffer r)]
          (if (zero? (.length b))
            (do (.write b ^CharSequence (if (= a :prevd-if-empty) "prevd" "nextd"))
                (.callWidget r LineReader/ACCEPT_LINE))
            (when (= a :nextd-if-empty) (.callWidget r LineReader/COMPLETE_WORD))))
        true))
    :else
    (reify Widget
      (apply [_]
        (let [b (.getBuffer r)
              s (str b)]
          (if (and (#{:forward-char :end-of-line} a) (= (.cursor b) (count s)))
            ;; At the end of the line: JLine's own widget takes the autosuggestion.
            (.callWidget r LineReader/END_OF_LINE)
            (let [st (edit-sync (or @es (edit-state)) s (.cursor b))
                  nx (edit-step st a {:history (history-lines)})]
              (reset! es nx)
              (set-buffer! r nx)
              (case (:signal nx)
                :eof (throw (EndOfFileException.))
                :cancel (throw (UserInterruptException. s))
                nil)))
          true)))))

(defn- bind-keys!
  "Binds the keymap (cljsh.keymap) into JLine's maps: :insert into vi insert
  and emacs, :normal into vi normal mode, each key under every byte sequence
  terminals send for it (cljsh.keys). Returns the keymap's problems."
  [^LineReader r ^Terminal t]
  (let [km (try (if-let [f @st/keymap] @f ((requiring-resolve 'cljsh.keycache/prepared)))
                ;; A broken keymap file leaves JLine's own keys, never no shell.
                (catch Throwable e {:problems [(str "keymap: " (ex-message e))]}))
        maps (.getKeyMaps r)
        viins ^KeyMap (.get maps LineReader/VIINS)
        vicmd ^KeyMap (.get maps LineReader/VICMD)
        emacs ^KeyMap (.get maps LineReader/EMACS)
        widgets (.getWidgets r)
        es (atom nil)]
    (.put widgets "cljsh-accept-suggestion-and-run"
          (reify Widget (apply [_] (.callWidget r LineReader/END_OF_LINE) (.callWidget r LineReader/ACCEPT_LINE) true)))
    (doseq [[maps tbl] [[[viins emacs] :insert] [[vicmd] :normal]]
            [_ a seqs] (get km tbl)
            :let [wname (str "cljsh:" (if (keyword? a) (name a) a))]]
      (when-not (.get widgets wname) (.put widgets wname (action-widget r t es a)))
      (doseq [^KeyMap m maps s seqs]
        (.bind m (Reference. wname) ^CharSequence s)))
    ;; A chord's first key bound alone (JLine binds Ctrl+X) would end the
    ;; chord after 10 ms: unbind it, so Ctrl+X waits for Ctrl+E as in fish.
    (doseq [[maps tbl] [[[viins emacs] :insert] [[vicmd] :normal]]
            s (get-in km [:leads tbl])
            ^KeyMap m maps]
      (.unbind m ^CharSequence s))
    ;; Enter by the paren rule (cljsh.edit/enter): in open Clojure a new
    ;; indented line; on a blank line close the forms and run.
    (.put widgets "cljsh-enter"
          (reify Widget
            (apply [_]
              (let [b (.getBuffer r)
                    e (edit-enter (str b) (.cursor b))]
                (cond
                  (= e :accept) (.callWidget r LineReader/ACCEPT_LINE)
                  (= :insert (first e)) (.write b ^CharSequence (second e))
                  :else (do (.clear b) (.write b ^CharSequence (second e)) (.callWidget r LineReader/ACCEPT_LINE)))
                true))))
    (doseq [^KeyMap m [viins vicmd emacs] k [(KeyMap/ctrl \M) (KeyMap/ctrl \J)]]
      (.bind m (Reference. "cljsh-enter") ^CharSequence k))
    (when (= :emacs (:editing-mode km))
      (.put maps LineReader/MAIN emacs))
    (:problems km)))

(defn make-reader [^Terminal t]
  (let [hist (st/history-file)]
    (clojure.java.io/make-parents hist)
    (doto (-> (LineReaderBuilder/builder)
              (.terminal t)
              (.appName "cljsh")
              (.parser line-parser)
              (.completer completer)
              (.highlighter highlighter)
              (.variable LineReader/HISTORY_FILE (java.nio.file.Paths/get hist (into-array String [])))
              (.variable LineReader/HISTORY_SIZE (int 10000))
              ;; Ctrl+O and Tab at an empty prompt run these: not history.
              (.variable LineReader/HISTORY_IGNORE "prevd:nextd")
              (.variable LineReader/SECONDARY_PROMPT_PATTERN "\u00a0. ")
              (.variable "ambiguous-binding" (long 10))
              (.build))
      (as-> r (.put (.getKeyMaps r) LineReader/MAIN (.get (.getKeyMaps r) LineReader/VIINS)))
      (.setAutosuggestion LineReader$SuggestionType/HISTORY))))

(defn repl
  "Runs the interactive shell until exit or Ctrl+D. Returns the exit code."
  [^Terminal t]
  (let [r (make-reader t)
        ran? (atom false)]
    (reset! reader-ref r)
    (doseq [p (bind-keys! r t)] (binding [*out* *err*] (println p)))
    (let [last-map (wrap-widgets! r t)]
      (.handle t Terminal$Signal/INT (reify Terminal$SignalHandler (handle [_ _] (when-let [f @st/interrupt-hook] (f)))))
      (preload!)
      (loop []
        (doseq [l (when (some-> @preloaded realized?) (reap-jobs!))] (binding [*out* *err*] (println l)))
        (reset! last-map LineReader/VIINS)
        (when-let [s (and @ran? (resume-report true))] (emit! t s))
        (emit! t cursor-insert)
        (when-let [e (prompt/take-early! (.getWidth t))] (emit! t e))
        (let [line (try (.readLine r ^String (prompt-str))
                        (catch UserInterruptException _ "")
                        (catch EndOfFileException _ nil)
                        ;; A failing widget, completer or highlighter must not end the shell.
                        (catch Throwable e (print-error e) ""))]
          ;; JLine's Ctrl+C handler interrupts this thread; a flag left set
          ;; would end the next wait with InterruptedException and the shell.
          (Thread/interrupted)
          (if (nil? line)
            (if (may-exit?)
              (do (emit! t cursor-command) (hangup-jobs!) @st/last-exit)
              (recur))
            (do
              (emit! t cursor-command)
              (reset! ran? (not (str/blank? line)))
              (when (and (find-ns 'cljsh.history) (not (#{"prevd" "nextd"} line))) (history-add! line))
              (let [res (run-guarded line t)]
                (cond
                  (and (instance? clojure.lang.ExceptionInfo res) (contains? (ex-data res) :cljsh/exit))
                  (do (hangup-jobs!) (:cljsh/exit (ex-data res)))
                  (instance? Throwable res)
                  (do (print-error res line)
                      (reset! st/last-exit (or (:exit (ex-data res)) (when (instance? InterruptedException res) 130) 1))
                      (recur))
                  :else (recur))))))))))
