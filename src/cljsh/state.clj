(ns cljsh.state
  "The shell's mutable state: environment, working directory, last exit
  code, jobs, aliases and commands. One process, one shell.")

(defonce env (atom (into (sorted-map) (System/getenv))))
(defonce cwd (atom (System/getProperty "user.dir")))
(defonce last-exit (atom 0))
(defonce jobs (atom (sorted-map)))
(defonce aliases (atom {}))
(defonce commands
  ;; name -> fully qualified symbol of a fn taking string args (and :in input).
  ;; Built-ins resolve on first use so start-up loads none of them.
  (atom {"ls" 'cljsh.builtins/ls "ps" 'cljsh.builtins/ps "df" 'cljsh.builtins/df
         "find" 'cljsh.builtins/find-files "open" 'cljsh.builtins/open
         "http-get" 'cljsh.builtins/http-get "from" 'cljsh.value/from "to" 'cljsh.value/to
         "parse" 'cljsh.parsers/parse "env" 'cljsh.builtins/env-table
         "sys" 'cljsh.builtins/sys "du" 'cljsh.builtins/du "http" 'cljsh.builtins/http
         "git-status" 'cljsh.builtins/git-status "jj-status" 'cljsh.builtins/jj-status
         "jj-log" 'cljsh.builtins/jj-log "services" 'cljsh.builtins/services
         "which" 'cljsh.builtins/which
         "explore" 'cljsh.explore/explore
         "describe" 'cljsh.help/describe "help" 'cljsh.help/help}))
(defonce tty (atom nil))          ; terminal fd when interactive, else nil
(defonce shell-pgid (atom nil))
(defonce interrupt-hook (atom nil)) ; fn called on Ctrl+C while evaluating
(defonce current-pgids (atom #{}))  ; process groups of the line being run
(defonce current-threads (atom #{})) ; threads running Clojure for the line in the foreground
(defonce prompt-fn (atom nil))      ; user prompt: (fn [] string)
(def default-prompt-symbol "λ")   ; built in; set-prompt-symbol! overrides it
(defonce prompt-symbol (atom default-prompt-symbol)) ; the symbol that leads the default prompt
(defonce prompt-highlight? (atom false)) ; opt-in live syntax highlighting and schema hints (plain prompt by default)
(defonce dirs (atom {:back [] :fwd []})) ; folder history (cljsh.dirs)
(defonce keymap (atom nil))         ; a future of cljsh.keymap/prepare, started by main

(defn home [] (or (get @env "HOME") (System/getProperty "user.home")))

(defn history-file
  "$XDG_DATA_HOME/cljsh/history, by default ~/.local/share/cljsh/history."
  []
  (str (or (not-empty (get @env "XDG_DATA_HOME")) (str (home) "/.local/share")) "/cljsh/history"))

(defn resolve-path
  "Absolute path string of p against the shell's working directory."
  [p]
  (let [p (str p)
        p (cond (= p "~") (home)
                (clojure.string/starts-with? p "~/") (str (home) (subs p 1))
                :else p)
        f (java.io.File. p)]
    (str (.normalize (.toPath (if (.isAbsolute f) f (java.io.File. ^String @cwd p)))))))

(defn env-vector [extra]
  (mapv (fn [[k v]] (str k "=" v)) (merge @env extra)))
