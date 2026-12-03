(ns cljsh.help
  "help and describe. help with no argument gives the rules and the
  commands; help NAME the doc of a command, function, alias or program;
  help commands a table of them all. describe says what a value is."
  (:require [clojure.string :as str]
            [cljsh.state :as st]))

(def shell-docs
  {"cd" "cd [DIR]: change folder; cd - goes back, cd alone goes home."
   "exit" "exit [CODE]: leave cljsh. With jobs left the first exit warns; the second hangs them up."
   "jobs" "jobs: the background and stopped jobs, as maps; finished ones are reported first."
   "fg" "fg [%N]: bring a job to the foreground; a Clojure job's value is printed."
   "bg" "bg [%N]: let a stopped job run in the background."
   "prevd" "prevd: back to the folder before, in the folder history (Ctrl+O at an empty prompt)."
   "nextd" "nextd: forward in the folder history (Tab at an empty prompt)."
   "dirh" "dirh: the folder history, as maps."
   "z" "z WORDS: jump to the folder zoxide ranks first for WORDS; every cd feeds it."
   "export" "export NAME=VALUE ...: set environment variables for programs."
   "unset" "unset NAME ...: remove environment variables."
   "pwd" "pwd: the folder you are in."
   "source" "source FILE: load a Clojure file into the user namespace."
   "alias" "alias [NAME=LINE]: list aliases, or make one; (defalias name line) in config."
   "history" "history: the lines you ran, oldest first, as {:index :command}."
   "nrepl" "nrepl [PORT]: start an nREPL server in this shell for your editor."
   "help" "help [NAME|commands|keys]: this help."})

(def overview
  "cljsh: a shell with Clojure syntax that passes data between commands.

  A line starting with ( [ { # : or ' is Clojure; anything else is a command line.
    ls | where :size gt 10kb | sort-desc :size | select :name :size
    (->> (ps) (top 5 :mem) (column :name))
    git status && jj-status | count-by :status
  In a command line a (form) is a value spliced as arguments, a | (form) stage gets
  the input last, like ->>, and ^name runs the program even when a command shares
  its name (^ls, ^find, ^du). Programs pass bytes; into Clojure they come as lazy
  lines; out of Clojure strings, lines or JSON.
  Enter in an open form indents; Enter on a blank line closes the forms and runs.
  Tab after : offers the keys of the value flowing in. *1 *2 *3 *e as in a REPL.
  A | :key stage gets a field or a column: ls | :name. (form) & is a Clojure job.
  .. and ... climb folders; prevd, nextd, z; !! and !$ as in fish.

  help commands   every command and function, with its doc
  help keys       every key and what it does (~/.config/cljsh/keymap.edn)
  help NAME       one of them; describe VALUE says what a value is
  Config: ~/.config/cljsh/init.clj (defalias, defcmd, set-prompt!,
  set-prompt-symbol!).")

(defn- first-line [s] (some-> s str/trim (str/split-lines) first str/trim))

(defn- var-doc [v]
  (when v
    (let [m (meta v)
          real (some-> (:cljsh/impl m) requiring-resolve meta)
          m (if real real m)]
      {:doc (:doc m) :arglists (:arglists m)})))

(defn- command-var [name]
  (when-let [sym (get @st/commands name)]
    (when (symbol? sym) (try (requiring-resolve sym) (catch Exception _ nil)))))

(defn- user-var [name]
  (try (ns-resolve (the-ns 'user) (symbol name)) (catch Exception _ nil)))

(defn- std-names [] @(requiring-resolve 'cljsh.std/names))

(defn commands
  "Every command and function with its kind and one line of doc."
  []
  (concat
   (for [n (sort (keys shell-docs))] {:name n :kind :shell :doc (first-line (shell-docs n))})
   (for [n (sort (keys @st/commands))
         :let [v (command-var n)]]
     {:name n :kind :data :doc (or (first-line (:doc (var-doc v))) (when-not v "(defcmd)"))})
   (for [s (std-names)] {:name (str s) :kind :std :doc (first-line (:doc (var-doc (requiring-resolve (symbol "cljsh.std" (str s))))))})
   (for [[n e] (sort @st/aliases)] {:name n :kind :alias :doc (str "→ " e)})))

(defn keys-table
  "Every bound key: its mode, the key, the action and what it does."
  []
  (let [km (:keymap ((requiring-resolve 'cljsh.keymap/load-keymap)))
        docs (merge @(requiring-resolve 'cljsh.edit/actions) @(requiring-resolve 'cljsh.keymap/glue-actions))]
    (for [tbl [:insert :normal]
          [k a] (sort-by key (get km tbl))]
      {:mode (if (= :insert tbl) (if (= :emacs (:editing-mode km)) :emacs :insert) :normal)
       :key k :action a :doc (if (keyword? a) (get docs a "unknown action") "JLine widget")})))

(defn help
  "help: the rules and how to learn more. help NAME: the doc of a command,
  function, alias or program. help commands: all of them as a table. help
  keys: the keymap (~/.config/cljsh/keymap.edn over cljsh's defaults)."
  [& [topic]]
  (let [n (some-> topic str (str/replace #"^:" ""))]
    (cond
      (nil? n) overview
      (= n "commands") (commands)
      (= n "keys") (keys-table)
      (shell-docs n) (shell-docs n)
      (contains? @st/aliases n) (str n " is an alias for: " (get @st/aliases n))
      (command-var n) (let [{:keys [doc arglists]} (var-doc (command-var n))]
                        (str n " (data command)" (when arglists (str " " (pr-str arglists))) "\n  " doc))
      (some #{(symbol n)} (std-names))
      (let [{:keys [doc arglists]} (var-doc (requiring-resolve (symbol "cljsh.std" n)))]
        (str n " (cljsh.std, a Clojure function)" " " (pr-str arglists) "\n  " doc))
      (user-var n) (let [v (user-var n) {:keys [doc arglists]} (var-doc v)]
                     (str (symbol v) (when arglists (str " " (pr-str arglists))) "\n  " (or doc "(no doc)")))
      :else (if-let [p ((requiring-resolve 'cljsh.exec/which) n)]
              (str n " is a program: " p "\n  Try " n " --help, or man " n ".")
              (str "help: nothing called " n ". help commands lists them all.")))))

;; ------------------------------------------------------------ describe

(defn- type-name [x]
  (cond (nil? x) "nil" (string? x) "string" (keyword? x) "keyword" (symbol? x) "symbol"
        (boolean? x) "boolean" (integer? x) "integer" (ratio? x) "ratio" (number? x) "number"
        (map? x) "map" (vector? x) "vector" (set? x) "set" (seq? x) "seq" (fn? x) "function"
        (instance? java.time.Instant x) "instant" (instance? java.time.temporal.Temporal x) "time"
        (instance? java.io.InputStream x) "byte stream"
        :else (.getSimpleName (class x))))

(defn- key-types
  "{key \"type\"} over maps, a type joined with | when it varies."
  [maps]
  (let [ks (into [] (comp (mapcat keys) (distinct)) maps)]
    (into (array-map)
          (for [k ks] [k (str/join "|" (distinct (map #(type-name (get % k)) (filter #(contains? % k) maps))))]))))

(defn- fmt-keys [kt] (str "{" (str/join ", " (map (fn [[k t]] (str k " " t)) kt)) "}"))

(defn describe
  "What a value is, as nushell's describe: ls | describe gives
  \"lazy seq of 23 maps {:name string, :type keyword, :size integer, ...}\".
  Looks at 1000 items at most, so an endless seq is safe."
  [v]
  (cond
    (map? v) (str "map " (fmt-keys (into (array-map) (map (fn [[k x]] [k (type-name x)]) v))))
    (or (seq? v) (sequential? v) (set? v))
    (let [items (take 1001 v)
          n (count items)
          items (take 1000 items)
          kind (cond (vector? v) "vector" (set? v) "set" (instance? clojure.lang.IPending v) "lazy seq" :else "list")
          types (distinct (map type-name items))
          count-s (if (> n 1000) "1000+" (str n))]
      (cond (zero? n) (str "empty " kind)
            (= ["map"] types) (str kind " of " count-s (if (= "1" count-s) " map " " maps ") (fmt-keys (key-types items)))
            :else (str kind " of " count-s " " (str/join "|" types) (when-not (= "1" count-s) "s"))))
    :else (type-name v)))
