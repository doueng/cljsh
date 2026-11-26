(ns cljsh.repl
  "The interactive loop: JLine 4 for editing (vi keys, history, completion,
  highlighting, autosuggestions), the fish prompt and T223 cursor rules,
  then classify, evaluate or run, and print."
  (:require [clojure.string :as str]
            [cljsh.state :as st])
  (:import [org.jline.reader LineReader LineReaderBuilder Parser ParsedLine EOFError Completer Highlighter Candidate
            Widget Reference UserInterruptException EndOfFileException LineReader$SuggestionType Parser$ParseContext]
           [org.jline.terminal Terminal TerminalBuilder Terminal$Signal Terminal$SignalHandler]
           [org.jline.keymap KeyMap]
           [org.jline.utils AttributedString AttributedStringBuilder AttributedStyle]))

;; ------------------------------------------------------------ cursor (T223)

;; Only state is loaded before the first prompt; the rest loads on a
;; background thread while the prompt is up (see preload!).
(defmacro ^:private lazy [sym] `(fn [& args#] (apply (requiring-resolve '~sym) args#)))
(def ^:private incomplete? (lazy cljsh.parse/incomplete?))
(def ^:private classify (lazy cljsh.parse/classify))
(def ^:private parse-line (lazy cljsh.parse/parse))
(def ^:private eval-form (lazy cljsh.exec/eval-form))
(def ^:private run-line (lazy cljsh.exec/run-line))
(def ^:private take-tty! (lazy cljsh.exec/take-tty!))
(def ^:private reap-jobs! (lazy cljsh.exec/reap-jobs!))
(def ^:private kill (lazy cljsh.posix/kill))

(defn preload!
  "Loads everything the first line needs, off the main thread."
  []
  (future (try (require 'cljsh.exec 'cljsh.complete 'cljsh.table) (catch Throwable _ nil))))

(def cursor-insert "\u001b[?25l")             ; no cursor in insert mode
(def cursor-normal "\u001b[?25h\u001b[4 q")   ; underscore in normal mode
(def cursor-command "\u001b[?25h\u001b[0 q")  ; a command gets the terminal's cursor

(defn- emit! [^Terminal t s] (doto (.writer t) (.print ^String s) (.flush)))

;; ------------------------------------------------------------ prompt

(defn- git-root [dir]
  (loop [f (java.io.File. ^String dir)]
    (when f
      (if (.exists (java.io.File. f ".git")) (str f) (recur (.getParentFile f))))))

(defn prompt-cwd
  "The folder as fish's set_prompt_cwd shows it: repo name plus path inside
  a git work tree, else the path with ~ for home."
  []
  (let [cwd @st/cwd]
    (if-let [root (git-root cwd)]
      (str/lower-case (str (.getName (java.io.File. ^String root)) (subs cwd (count root))))
      (let [h (st/home)] (if (str/starts-with? cwd h) (str "~" (subs cwd (count h))) cwd)))))

(defn default-prompt
  "Your fish prompt: 🐟, a no-break-space cell marker, the folder in bold
  bright magenta, a second line with the marker; the exit code in red
  when the last command failed."
  []
  (let [code @st/last-exit]
    (str "🐟\u00a0\u001b[1;95m" (prompt-cwd) "\u001b[0m"
         (when-not (zero? code) (str " \u001b[31m" code "\u001b[0m"))
         "\n\u00a0  ")))

(defn- prompt-str [] (or (when-let [f @st/prompt-fn] (try (f) (catch Throwable _ nil))) (default-prompt)))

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
  (when-let [^LineReader r @reader-ref]
    (for [e (iterator-seq (.iterator (.getHistory r)))] {:index (.index e) :command (.line e)})))

(defn- term-size [^Terminal t]
  (let [w (.getWidth t) h (.getHeight t)]
    [(if (pos? w) w 120) (if (pos? h) h 40)]))

(defn print-value
  "Prints v as a table or pprint, at most one screen of rows."
  [v ^Terminal t]
  (let [[w h] (if t (term-size t) [120 1000])
        s ((requiring-resolve 'cljsh.table/render) v {:width w :max-rows (if t (max 20 (- h 4)) 1000) :color (boolean t)})]
    (when s (println s) (flush))
    (let [u (the-ns 'user)]
      (intern u '*3 @(ns-resolve u '*2))
      (intern u '*2 @(ns-resolve u '*1))
      (intern u '*1 v))))

(defn- print-error [^Throwable e]
  (intern (the-ns 'user) '*e e)
  (binding [*out* *err*]
    (let [d (ex-data e)
          msg (if (instance? InterruptedException e) "interrupted" (or (ex-message e) (str (class e))))]
      (println (str "\u001b[31merror:\u001b[0m " msg
                    (when (and d (not (:exit d)) (seq (dissoc d :type :sci/error :file :line :column)))
                      (str " " (pr-str (dissoc d :type :sci/error :file :line :column)))))))
    (flush)))

(defn eval-line
  "Runs one line: Clojure lines are read and evaluated, others parsed and
  run. Values are printed with print. Returns the exit code."
  [line print]
  (case (classify line)
    :blank @st/last-exit
    :clj (let [forms (binding [*read-eval* false]
                       (let [r (java.io.PushbackReader. (java.io.StringReader. line))]
                         (loop [acc []]
                           (let [f (read {:eof ::eof} r)]
                             (if (= ::eof f) acc (recur (conj acc f)))))))]
           (doseq [f forms]
             (let [v (eval-form f)] (print v)))
           (reset! st/last-exit 0)
           0)
    :shell (run-line (parse-line line) {:mode :interactive :emit print :src line})))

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
    (.bind viins (Reference. LineReader/BACKWARD_KILL_WORD) (str (char 27) (char 127)))))

(defn make-reader [^Terminal t]
  (let [hist (str (st/home) "/.local/share/cljsh/history")]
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
  (let [r (make-reader t)]
    (reset! reader-ref r)
    (bind-keys! r)
    (let [last-map (wrap-widgets! r t)]
      (.handle t Terminal$Signal/INT (reify Terminal$SignalHandler (handle [_ _] (when-let [f @st/interrupt-hook] (f)))))
      (preload!)
      (loop []
        (doseq [l (when (find-ns 'cljsh.exec) (reap-jobs!))] (binding [*out* *err*] (println l)))
        (reset! last-map LineReader/VIINS)
        (emit! t cursor-insert)
        (let [line (try (.readLine r ^String (prompt-str))
                        (catch UserInterruptException _ "")
                        (catch EndOfFileException _ nil))]
          (if (nil? line)
            (do (emit! t cursor-command) @st/last-exit)
            (do
              (emit! t cursor-command)
              (let [res (run-guarded line t)]
                (cond
                  (and (instance? clojure.lang.ExceptionInfo res) (contains? (ex-data res) :cljsh/exit))
                  (:cljsh/exit (ex-data res))
                  (instance? Throwable res)
                  (do (print-error res)
                      (reset! st/last-exit (or (:exit (ex-data res)) (when (instance? InterruptedException res) 130) 1))
                      (recur))
                  :else (recur))))))))))
