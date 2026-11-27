(ns cljsh.main
  "Entry point. cljsh starts the interactive shell; cljsh -c LINE runs one
  line; cljsh FILE runs a file of lines."
  (:require [babashka.ffi :as ffi]
            [cljsh.state :as st]))

;; cljsh.prompt loads in interactive!, after the terminal build has started.
(defn- pv [sym] @(ns-resolve 'cljsh.prompt sym))

(defn- libc [sym args ret & xs] (apply (ffi/cfn sym args ret) xs))

(def version "0.1.0")

(defn- setup-user-ns! []
  (binding [*ns* (create-ns 'user)]
    (refer-clojure)
    (require '[cljsh.api :refer :all]
             '[clojure.string :as str]
             '[clojure.set :as set]
             '[clojure.pprint :refer [pprint]])
    (doseq [s '[*1 *2 *3 *e]] (intern *ns* s nil))))

(defn config-file [] (str (or (get @st/env "XDG_CONFIG_HOME") (str (st/home) "/.config")) "/cljsh/init.clj"))

(defn- load-config! []
  (let [f (config-file)]
    (when (.exists (java.io.File. ^String f))
      (try (binding [*ns* (the-ns 'user)] (load-file f))
           (catch Throwable e
             ;; Below the instant prompt, which then stays: the editor draws
             ;; a fresh one under the message.
             (when-let [early (and (find-ns 'cljsh.prompt) (pv 'early))]
               (when (some? @early) (reset! early nil) (println)))
             (binding [*out* *err*] (println (str "cljsh: error in " f ": " (ex-message e)))))))))

(defn- run-lines
  "Runs lines without a terminal; prints values as plain tables."
  [lines]
  (let [eval-line (requiring-resolve 'cljsh.run/eval-line)
        print-value (requiring-resolve 'cljsh.run/print-value)]
    (loop [[l & more] lines buf ""]
      (if (nil? l)
        @st/last-exit
        (let [line (if (= "" buf) l (str buf "\n" l))]
          (if ((requiring-resolve 'cljsh.parse/incomplete?) line)
            (recur more line)
            (let [r (try (eval-line line #(print-value % nil)) (catch Throwable e e))]
              (cond (and (instance? clojure.lang.ExceptionInfo r) (contains? (ex-data r) :cljsh/exit))
                    (:cljsh/exit (ex-data r))
                    (instance? Throwable r)
                    (do ((requiring-resolve 'cljsh.run/print-error) r line)
                        (reset! st/last-exit (or (:exit (ex-data r)) 1))
                        (recur more ""))
                    :else (recur more "")))))))))

(defn- echo-off!
  "Turns off the terminal's echo until the editor is ready, so keys typed
  under the instant prompt are drawn once, by the editor. Returns a fn that
  puts the terminal's modes back. JLine saves the modes it finds when it
  starts and restores them on close, so main restores them again after."
  []
  (let [arena (ffi/global-arena)
        saved (ffi/alloc arena 64)
        quiet (ffi/alloc arena 64)]
    (when (and (zero? (libc "tcgetattr" [:int :pointer] :int 0 saved))
               (zero? (libc "tcgetattr" [:int :pointer] :int 0 quiet)))
      ;; struct termios: c_lflag at byte 12; ECHO is 0x8.
      (ffi/write quiet :int (bit-and-not (ffi/read quiet :int 12) 0x8) 12)
      (libc "tcsetattr" [:int :int :pointer] :int 0 0 quiet)
      (fn [] (libc "tcsetattr" [:int :int :pointer] :int 0 0 saved)))))

(defn- hangup-on-exit!
  "cljsh.exec/hangup-all! when anything ran; after a normal exit there is
  nothing left to hang up."
  []
  (when-let [f (and (find-ns 'cljsh.exec) (resolve 'cljsh.exec/hangup-all!))] (f)))

(defn- interactive! []
  ;; JLine 4 probes the terminal on start. Its grapheme-cluster probe prints
  ;; test emoji and reads the cursor twice: 57 ms of a 72 ms start here.
  (System/setProperty "org.jline.terminal.graphemeCluster" "false")
  (System/setProperty "org.jline.terminal.probe.timeout" "50")
  ;; Building the terminal takes 10 to 18 ms and is the longest step to the
  ;; editor, so it starts first and the rest loads meanwhile. Whether it saw
  ;; the echo on or off does not matter: the editor restores the modes main
  ;; found before each line and after close.
  (let [term-f (future (-> (org.jline.terminal.TerminalBuilder/builder) (.system true) (.build)))
        ;; The keymap loads meanwhile too, from its cache when current; only
        ;; that thread loads cljsh.keys and cljsh.keymap, and the editor waits for it.
        _ (reset! st/keymap (future (require 'cljsh.keycache) ((resolve 'cljsh.keycache/prepared))))
        restore (echo-off!)
        _ (require 'cljsh.prompt)
        _ (reset! (pv 'restore-tty) restore)
        _ ((pv 'print-early!))
        ;; In a Rex pane, report cljsh for program resume (T234) while the
        ;; terminal is still ours alone to write to.
        _ (when (get @st/env "OSC7577_TOKEN")
            (when-let [s ((requiring-resolve 'cljsh.resume/report) true)] (print s) (flush)))
        _ (setup-user-ns!)
        _ (require 'cljsh.repl)
        term @term-f]
    (reset! st/tty 0)
    ;; Ignore SIGTSTP, SIGTTOU, SIGTTIN and SIGQUIT; lead our own process group
    ;; and own the terminal. cljsh.posix would cost 4 ms to load here.
    (doseq [s [20 22 21 3]] (libc "signal" [:int :pointer] :pointer s (ffi/segment 1)))
    (libc "setpgid" [:int :int] :int 0 0)
    (reset! st/shell-pgid (libc "getpgrp" [] :int))
    (libc "tcsetpgrp" [:int :int] :int 0 @st/shell-pgid)
    ;; The pane closes (SIGHUP) or SIGTERM: bb runs its exit hooks, and this
    ;; one hangs up every job, as bash does, so none outlives the shell.
    (.addShutdownHook (Runtime/getRuntime) (Thread. ^Runnable hangup-on-exit!))
    (load-config!)
    (try ((requiring-resolve 'cljsh.repl/repl) term)
         (finally (.close ^org.jline.terminal.Terminal term)
                  ((pv 'restore-tty!))))))

(defn -main [& args]
  (when (seq args) (setup-user-ns!))
  (let [code (case (first args)
               ("-v" "--version") (do (println "cljsh" version) 0)
               "-c" (do (load-config!) (run-lines (clojure.string/split-lines (or (second args) ""))))
               nil (if (= 1 (libc "isatty" [:int] :int 0))
                     (interactive!)
                     (do (setup-user-ns!) (run-lines (line-seq (java.io.BufferedReader. *in*)))))
               (run-lines (clojure.string/split-lines (slurp (first args)))))]
    (shutdown-agents)
    (System/exit (or code 0))))
