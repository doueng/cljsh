(ns cljsh.repl
  "The interactive loop: JLine 4 for editing (vi keys, history, completion,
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
(def ^:private classify (lazy cljsh.parse/classify))
(def ^:private history-lines (lazy cljsh.history/lines))
(def ^:private history-add! (lazy cljsh.history/add!))
(def ^:private history-search (lazy cljsh.history/search))
(def ^:private pi-close (lazy cljsh.parinfer/close))
(def ^:private pi-analyze (lazy cljsh.parinfer/analyze))
(def ^:private pi-indent (lazy cljsh.parinfer/indent))

(defn preload!
  "Loads everything the first line needs, off the main thread."
  []
  (reset! preloaded (future (try (require 'cljsh.run 'cljsh.complete 'cljsh.table 'cljsh.parinfer) (catch Throwable _ nil)))))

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
              (let [r (deref fut 50 ::pending)]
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

(defn- bind-keys! [^LineReader r]
  ;; r is used by the Up and Down widgets below.
  (let [maps (.getKeyMaps r)
        viins ^KeyMap (.get maps LineReader/VIINS)
        vicmd ^KeyMap (.get maps LineReader/VICMD)
        widgets (.getWidgets r)]
    (.put widgets "cljsh-accept-suggestion-and-run"
          (reify Widget (apply [_] (.callWidget r LineReader/END_OF_LINE) (.callWidget r LineReader/ACCEPT_LINE) true)))
    (.put widgets "cljsh-nothing" (reify Widget (apply [_] true)))
    (doseq [^KeyMap m [viins vicmd (.get maps LineReader/EMACS)]]
      ;; Alt+Space is keyleader's prefix (Rex, Hyprland); never act on it.
      (.bind m (Reference. "cljsh-nothing") (str (char 27) " ")))
    (.bind viins (Reference. "cljsh-accept-suggestion-and-run") (KeyMap/ctrl \F))
    (.bind viins (Reference. LineReader/HISTORY_INCREMENTAL_SEARCH_BACKWARD) (KeyMap/ctrl \R))
    (.bind vicmd (Reference. LineReader/HISTORY_INCREMENTAL_SEARCH_BACKWARD) (KeyMap/ctrl \R))
    (.bind viins (Reference. LineReader/CLEAR_SCREEN) (KeyMap/ctrl \L))
    ;; Enter in open Clojure: a new line indented under the open form; on a
    ;; blank line, close the forms by indentation and run (cljsh.parinfer).
    (.put widgets "cljsh-enter"
          (reify Widget
            (apply [_]
              (let [b (.getBuffer r)
                    s (str b)]
                (if (and (= :clj (classify s)) (incomplete? s))
                  (let [lines (str/split s #"\n" -1)
                        closed (when (and (> (count lines) 1) (str/blank? (peek lines)))
                                 (pi-close (str/join "\n" (pop lines))))
                        before (subs s 0 (.cursor b))]
                    (if closed
                      (do (.clear b) (.write b ^CharSequence closed) (.callWidget r LineReader/ACCEPT_LINE))
                      (.write b ^CharSequence (str "\n" (when-not (:in-string? (pi-analyze before))
                                                         (apply str (repeat (pi-indent before) \space)))))))
                  (.callWidget r LineReader/ACCEPT_LINE))
                true))))
    (doseq [^KeyMap m [viins vicmd] k [(KeyMap/ctrl \M) (KeyMap/ctrl \J)]]
      (.bind m (Reference. "cljsh-enter") ^CharSequence k))
    ;; Up and Down search history for lines starting with what is typed, as
    ;; in fish; in a multi-line buffer they move between its lines first.
    (let [search (atom nil) ; {:prefix :idx :shown}: the Up and Down search under way
          step (fn [dir]
                 (let [hist (history-lines)
                       n (count hist)
                       b (.getBuffer r)
                       s (str b)
                       st (if (= s (:shown @search)) @search {:prefix s :idx n :shown s})
                       hit (history-search hist (:prefix st) s (:idx st) dir)
                       [i e] (or hit (when (= dir :down) [n (:prefix st)]))]
                   (when e
                     (reset! search (assoc st :idx i :shown e))
                     (doto b (.clear) (.write ^CharSequence e)))
                   true))
          line-or (fn [line-widget dir]
                    (reify Widget
                      (apply [_]
                        (let [b (.getBuffer r)
                              s (str b)
                              cur (.cursor b)
                              on-edge? (if (= dir :up)
                                         (not (str/includes? (subs s 0 cur) "\n"))
                                         (not (str/includes? (subs s cur) "\n")))]
                          (if on-edge? (step dir) (.callWidget r line-widget))
                          true))))]
      (.put widgets "cljsh-up" (line-or LineReader/UP_LINE :up))
      (.put widgets "cljsh-down" (line-or LineReader/DOWN_LINE :down)))
    (doseq [^KeyMap m [viins vicmd]
            [seqs w] [[["\u001b[A" "\u001bOA"] "cljsh-up"]
                      [["\u001b[B" "\u001bOB"] "cljsh-down"]]
            s seqs]
      (.bind m (Reference. w) ^CharSequence s))
    (.bind viins (Reference. LineReader/BACKWARD_KILL_WORD) (str (char 27) (char 127)))))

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
    (bind-keys! r)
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
          (if (nil? line)
            (if (may-exit?)
              (do (emit! t cursor-command) (hangup-jobs!) @st/last-exit)
              (recur))
            (do
              (emit! t cursor-command)
              (reset! ran? (not (str/blank? line)))
              (when (find-ns 'cljsh.history) (history-add! line))
              (let [res (run-guarded line t)]
                (cond
                  (and (instance? clojure.lang.ExceptionInfo res) (contains? (ex-data res) :cljsh/exit))
                  (do (hangup-jobs!) (:cljsh/exit (ex-data res)))
                  (instance? Throwable res)
                  (do (print-error res line)
                      (reset! st/last-exit (or (:exit (ex-data res)) (when (instance? InterruptedException res) 130) 1))
                      (recur))
                  :else (recur))))))))))
