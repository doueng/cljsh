(ns cljsh.repl
  "The interactive loop: cljsh's own line editor (cljsh.editor: vi keys with
  fish's emacs keys in insert mode from cljsh.keymap, cljsh.edit's actions,
  history, completion, autosuggestions), the fish prompt and
  cursor rules, then classify, evaluate or run, and print."
  (:require [clojure.string :as str]
            [cljsh.editor :as editor]
            [cljsh.prompt :as prompt]
            [cljsh.state :as st]
            [cljsh.term :as term]))

;; Only state, prompt and the editor's reader and screen load before the
;; first prompt; the rest loads on a background thread while the prompt is
;; up (see preload!). A lazy fn waits for preload! first: two threads
;; loading the same namespace at once can deadlock or see it half made (an
;; Enter typed under the instant prompt did).
(defonce ^:private preloaded (atom nil))
(defmacro ^:private lazy [sym] `(fn [& args#] (some-> @preloaded deref) (apply (requiring-resolve '~sym) args#)))
(def ^:private incomplete? (lazy cljsh.parse/incomplete?))
(def ^:private take-tty! (lazy cljsh.exec/take-tty!))
(def ^:private reap-jobs! (lazy cljsh.exec/reap-jobs!))
(def ^:private interrupt! (lazy cljsh.exec/interrupt!))
(def ^:private resume-report (lazy cljsh.resume/report))
(def ^:private may-exit? (lazy cljsh.exec/may-exit?))
(def ^:private hangup-jobs! (lazy cljsh.exec/hangup-jobs!))
(def ^:private history-lines (lazy cljsh.history/lines))
(def ^:private history-add! (lazy cljsh.history/add!))
(def ^:private history-record! (lazy cljsh.history/record!))
(def ^:private history-rich (lazy cljsh.history/rich-entries))
(def ^:private history-search (lazy cljsh.history/search))
(def ^:private highlight-spans (lazy cljsh.highlight/spans))
(def ^:private highlight-schema-hint (lazy cljsh.highlight/schema-hint))
(def ^:private preview-lines (lazy cljsh.preview/preview-lines))
(def ^:private explore-val (lazy cljsh.explore/explore))

(defn preload!
  "Loads everything the first line needs, off the main thread."
  []
  (reset! preloaded (future (try (require 'cljsh.run 'cljsh.complete 'cljsh.table 'cljsh.edit 'cljsh.vi
                                          'cljsh.history 'cljsh.highlight 'cljsh.preview 'cljsh.guixenv)
                                 ;; Before the first line runs: the Guix session's
                                 ;; variables when started from a stripped env.
                                 ((resolve 'cljsh.guixenv/load!) st/env)
                                 (catch Throwable _ nil)))))

(def cursor-insert editor/cursor-insert)
(def cursor-normal editor/cursor-normal)
(def cursor-command editor/cursor-command)

(def ^:private prompt-str cljsh.prompt/prompt-str)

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

(defn history-table []
  (history-rich))

(def ^:private print-value (lazy cljsh.run/print-value))
(def ^:private print-error (lazy cljsh.run/print-error))
(def ^:private eval-line (lazy cljsh.run/eval-line))

(defn- run-guarded
  "eval-line on a worker thread, so Ctrl+C can interrupt Clojure code. A
  thread that ignores the interrupt is left behind after a second."
  [line]
  (let [worker (atom nil)
        interrupted-at (atom nil)
        fut (future
              (reset! worker (Thread/currentThread))
              (try (eval-line line #(print-value % true))
                   (catch Throwable e e)))]
    (reset! st/interrupt-hook
            (fn []
              (reset! interrupted-at (System/currentTimeMillis))
              (interrupt!)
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

;; ------------------------------------------------------------ the editor's context

(def ^:private edit-step (lazy cljsh.edit/step))
(def ^:private edit-state (lazy cljsh.edit/state))
(def ^:private edit-enter (lazy cljsh.edit/enter))
(def ^:private vi-step (lazy cljsh.vi/step))
(def ^:private vi-clamp (lazy cljsh.vi/clamp))
(def ^:private complete (lazy cljsh.complete/complete))
(def ^:private run-line (lazy cljsh.exec/run-line))
(def ^:private parse-line (lazy cljsh.parse/parse))

(defn- edit-in-editor!
  "Ctrl+X Ctrl+E: the line in $VISUAL or $EDITOR, run as a foreground job with
  the terminal's own modes; the saved text comes back as the line, as in fish."
  [es]
  (let [f (java.io.File/createTempFile "cljsh-line" ".clj")
        editor (or (some #(not-empty (get @st/env %)) ["VISUAL" "EDITOR"]) "vi")]
    (try
      (spit f (:buf es))
      (term/emit! cursor-command)
      (prompt/restore-tty!)
      (run-line (parse-line (str editor " '" (.getPath f) "'")) {:mode :interactive :emit (fn [_])})
      (take-tty!)
      (term/raw!)
      (term/emit! cursor-insert)
      (let [s (str/replace (slurp f) #"\n+$" "")]
        (assoc es :buf s :cur (count s) :yank nil :hist nil :tok nil :arg nil))
      (finally (.delete f)))))

(defn- history-now [] (when (some-> @preloaded realized?) (history-lines)))

(defn- explore-in-prompt!
  "Alt+E: opens the interactive TUI explorer on *1; if the user yanks an
  access path with `y`, inserts it at the cursor."
  [es]
  (let [v (some-> (ns-resolve (the-ns 'user) '*1) deref)]
    (if (nil? v)
      es
      (do
        (term/emit! cursor-command)
        (prompt/restore-tty!)
        (let [yanked (try (explore-val v) (catch Throwable _ nil))]
          (term/raw!)
          (term/emit! cursor-insert)
          (if (and (string? yanked) (seq yanked))
            (let [{:keys [buf cur]} es
                  nb (str (subs buf 0 cur) yanked (subs buf cur))]
              (assoc es :buf nb :cur (+ cur (count yanked)) :yank nil :hist nil :tok nil :arg nil))
            es))))))

(defn- context
  "The editor's context: its functions and key lookups (cljsh.editor/handle)."
  [tries]
  {:step (fn [es a] (edit-step es a {:history (history-lines)}))
   :vi vi-step
   :clamp vi-clamp
   :enter edit-enter
   :incomplete? incomplete?
   :history history-lines
   :history-now history-now
   :search-fn (fn [pat] (history-search pat @st/cwd))
   :spans (fn [buf cur] (when (and @st/prompt-highlight? (some-> @preloaded realized?)) (highlight-spans buf cur)))
   :schema-hint (fn [buf cur] (when (and @st/prompt-highlight? (some-> @preloaded realized?)) (highlight-schema-hint buf cur)))
   :preview (fn [buf width] (when (some-> @preloaded realized?) (preview-lines buf width)))
   :complete complete
   :edit-state edit-state
   :tries tries
   :effect (fn [fx es]
             (case fx
               :edit-in-editor (edit-in-editor! es)
               :explore (explore-in-prompt! es)
               es))})

(defn- keymap-tries
  "Insert and normal mode's key lookups from the keymap (cljsh.keymap),
  and its problems."
  []
  (let [km (try (if-let [f @st/keymap] @f ((requiring-resolve 'cljsh.keycache/prepared)))
                ;; A broken keymap file leaves the editor's own keys, never no shell.
                (catch Throwable e {:problems [(str "keymap: " (ex-message e))]}))
        ;; Any other widget name is taken as the editor action of that name;
        ;; loading cljsh.edit here to check it would race preload!.
        t (editor/tries km (constantly true))]
    {:tries {:insert (:insert t) :normal (:normal t)}
     :problems (into (vec (:problems km)) (:problems t))}))

;; ------------------------------------------------------------ the loop

(defn repl
  "Runs the interactive shell until exit or Ctrl+D. Returns the exit code."
  []
  (let [ran? (atom false)
        {:keys [tries problems]} (keymap-tries)
        ctx (context tries)]
    (doseq [p problems] (binding [*out* *err*] (println p)))
    ;; Ctrl+C while a line runs in the shell's own group (Clojure code).
    (term/on-signal! "INT" #(when-let [f @st/interrupt-hook] (f)))
    (preload!)
    (loop []
      (doseq [l (when (some-> @preloaded realized?) (reap-jobs!))] (binding [*out* *err*] (println l)))
      (when-let [s (and @ran? (resume-report true))] (term/emit! s))
      (when-let [e (prompt/take-early! (term/width))] (term/emit! e))
      (term/raw!)
      (let [line (try (editor/read-line! (prompt-str) ctx)
                      ;; A failing key, completion or colour must not end the shell.
                      (catch Throwable e (prompt/restore-tty!) (print-error e) ""))]
        (prompt/restore-tty!)
        ;; A Ctrl+C meant for a line that ended may have left the flag set;
        ;; it would end the next wait with InterruptedException and the shell.
        (Thread/interrupted)
        (if (nil? line)
          (if (may-exit?)
            (do (term/emit! cursor-command) (hangup-jobs!) @st/last-exit)
            (recur))
          (do
            (term/emit! cursor-command)
            (reset! ran? (not (str/blank? line)))
            (let [t0 (System/currentTimeMillis)
                  cwd-before @st/cwd
                  res (run-guarded line)
                  dur (- (System/currentTimeMillis) t0)
                  exit-code (cond
                              (and (instance? clojure.lang.ExceptionInfo res) (contains? (ex-data res) :cljsh/exit))
                              (:cljsh/exit (ex-data res))
                              (instance? Throwable res)
                              (or (:exit (ex-data res)) (when (instance? InterruptedException res) 130) 1)
                              :else (or @st/last-exit 0))]
              (history-record! line {:cwd cwd-before :exit exit-code :duration-ms dur :started-at t0})
              (cond
                (and (instance? clojure.lang.ExceptionInfo res) (contains? (ex-data res) :cljsh/exit))
                (do (hangup-jobs!) (:cljsh/exit (ex-data res)))
                (instance? Throwable res)
                (do (print-error res line)
                    (reset! st/last-exit exit-code)
                    (recur))
                :else (recur)))))))))
