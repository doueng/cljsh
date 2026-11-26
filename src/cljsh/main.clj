(ns cljsh.main
  "Entry point. cljsh starts the interactive shell; cljsh -c LINE runs one
  line; cljsh FILE runs a file of lines."
  (:require [babashka.ffi :as ffi]
            [cljsh.state :as st]))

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
             (binding [*out* *err*] (println (str "cljsh: error in " f ": " (ex-message e)))))))))

(defn- run-lines
  "Runs lines without a terminal; prints values as plain tables."
  [lines]
  (let [eval-line (requiring-resolve 'cljsh.repl/eval-line)
        print-value (requiring-resolve 'cljsh.repl/print-value)]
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
                    (do (binding [*out* *err*] (println (str "error: " (or (ex-message r) r))))
                        (reset! st/last-exit (or (:exit (ex-data r)) 1))
                        (recur more ""))
                    :else (recur more "")))))))))

(defn- interactive! []
  ;; JLine 4 probes the terminal on start. Its grapheme-cluster probe prints
  ;; test emoji and reads the cursor twice: 57 ms of a 72 ms start here.
  (System/setProperty "org.jline.terminal.graphemeCluster" "false")
  (System/setProperty "org.jline.terminal.probe.timeout" "50")
  ;; The terminal's probes wait on round trips; load code meanwhile.
  (let [term-f (future (-> (org.jline.terminal.TerminalBuilder/builder) (.system true) (.build)))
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
    (load-config!)
    (try ((requiring-resolve 'cljsh.repl/repl) term)
         (finally (.close ^org.jline.terminal.Terminal term)))))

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
