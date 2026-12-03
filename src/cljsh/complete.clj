(ns cljsh.complete
  "Tab completion. It offers commands in
  command position, keywords of the last value after :, Clojure symbols
  inside forms, and paths everywhere else."
  (:require [clojure.string :as str]
            [cljsh.exec :as exec]
            [cljsh.parse :as parse]
            [cljsh.state :as st]))

;; ------------------------------------------------------------ candidates

(defonce ^:private exe-cache (atom nil))

(defn executables
  "Names of the programs on PATH (cached per PATH)."
  []
  (let [path (get @st/env "PATH" "")]
    (if (= path (first @exe-cache))
      (second @exe-cache)
      (let [names (into (sorted-set)
                        (mapcat (fn [d] (let [f (java.io.File. ^String d)]
                                          (when (.isDirectory f)
                                            (for [^java.io.File x (.listFiles f) :when (.canExecute x)] (.getName x))))))
                        (str/split path #":"))]
        (reset! exe-cache [path names])
        names))))

(defn command-names []
  (concat (keys @st/commands) exec/shell-builtins (keys @st/aliases)
          (map str @(requiring-resolve 'cljsh.std/names)) (executables)))

(defn- in-form?
  "True when position i of line is inside a Clojure form."
  [^String line i]
  (or (= :clj (parse/classify line))
      (let [s (subs line 0 (min i (count line)))]
        (not (parse/clj-balanced? (str/replace s #"^[^(\[{]*" ""))))))

(defn- command-position?
  "True when word, which ends at i, starts a pipeline stage."
  [^String line i word]
  (let [before (subs line 0 (max 0 (- (min i (count line)) (count word))))]
    (or (str/blank? before) (re-find #"(\||&&|\|\||;)\s*$" before))))

(declare path-candidates)

(defn- value-keywords []
  (let [v (some-> (ns-resolve (the-ns 'user) '*1) deref)
        maps (cond (map? v) [v]
                   (or (seq? v) (sequential? v)) (filter map? (take 50 v))
                   :else [])]
    (distinct (mapcat keys maps))))

;; ------------------------------------------------------------ keys of the value flowing in

(def command-keys
  "The keys of the maps each data command returns, so Tab after : knows
  them before anything runs."
  {"ls" [:name :type :size :modified :mode :target :user :group]
   "find" [:path :name :type :size :modified :mode :target]
   "find-files" [:path :name :type :size :modified :mode :target]
   "ps" [:pid :ppid :name :state :user :cpu-s :mem :threads :command]
   "df" [:filesystem :type :mount :size :used :avail :use%]
   "du" [:path :size :files]
   "env" [:name :value] "env-table" [:name :value]
   "jobs" [:job :state :pgid :command]
   "history" [:index :command :cwd :exit :duration-ms :started-at]
   "alias" [:alias :expands-to]
   "git-status" [:path :staged :worktree :from]
   "jj-status" [:path :status :from]
   "jj-log" [:change :commit :author :time :bookmarks :empty :conflict :description]
   "services" [:service :state]
   "which" [:name :kind :path]
   "sys" [:host :kernel :uptime-s :mem-total :mem-available :swap-used :load]
   "stats" [:count :sum :mean :min :median :max]
   "count-by" [:value :count] "enumerate" [:index :item] "transpose" [:key :value]
   "help" [:name :kind :doc]})

(def parse-keys
  "Keys of what parse KIND returns, when they are fixed."
  {"df" [:filesystem :size :used :avail :use% :mount]
   "ls-l" [:name :type :mode :links :user :group :size :date :target]
   "git-status" [:path :staged :worktree :from]
   "jj-diff" [:path :status :from]
   "herd" [:service :state]
   "passwd" [:user :uid :gid :gecos :home :shell]
   "mount" [:filesystem :mount :type :options]
   "env" [:name :value]})

(def ^:private row-preserving
  "Clojure stages that pass rows through with the same keys."
  #{"filter" "remove" "sort-by" "sort" "take" "drop" "take-while" "drop-while" "take-last"
    "drop-last" "reverse" "distinct" "dedupe" "shuffle" "first" "last" "second" "rand-nth"
    "where" "?" "sort-desc" "uniq" "uniq-by" "top" "find-text" "compact" "default"
    "update-col" "vec" "doall"})

(defonce ^:private file-schema-cache (atom {}))

(defn- peek-file-keys
  "Peeks the first 4 KB of a .csv/.tsv/.json/.jsonl file to infer its schema
  keys for Tab completion and live schema hints, cached by [path mtime]."
  [raw-path]
  (when (string? raw-path)
    (let [clean (str/replace raw-path #"^['\"]|['\"]$" "")
          path (st/resolve-path clean)
          f (java.io.File. ^String path)]
      (when (and (.isFile f) (.canRead f))
        (let [k [path (.lastModified f)]]
          (if-let [hit (find @file-schema-cache k)]
            (val hit)
            (let [ext (some-> (re-find #"\.([^./]+)$" clean) second str/lower-case)
                  res (try
                        (with-open [in (java.io.FileInputStream. f)]
                          (let [buf (byte-array 4096)
                                n (.read in buf)]
                            (when (pos? n)
                              (let [head (String. buf 0 n "UTF-8")]
                                (case ext
                                  ("csv" "tsv")
                                  (let [sep (if (= ext "tsv") #"\t" #",")
                                        line1 (first (str/split-lines head))]
                                    (when line1
                                      (mapv (comp keyword #(str/replace (str/lower-case (str/trim %)) #"\s+" "-")
                                                  #(str/replace % #"^\"|\"$" ""))
                                            (str/split line1 sep))))
                                  ("json" "jsonl")
                                  (let [ks (distinct (map (comp keyword second)
                                                          (re-seq #"\"([A-Za-z_][A-Za-z0-9_.-]*)\"\s*:" head)))]
                                    (when (seq ks) (vec (take 24 ks))))
                                  nil)))))
                        (catch Exception _ nil))]
              (swap! file-schema-cache assoc k res)
              res)))))))

(defn- cmd-schema-meta
  "Reads :cljsh/schema metadata from a user-defined defcmd if present."
  [name]
  (when-let [c (get @st/commands name)]
    (or (:cljsh/schema (meta c))
        (when (symbol? c) (some-> (resolve c) meta :cljsh/schema)))))

(defn- extract-kws [ws]
  (vec (keep #(when (re-matches #":[\w.*+!?<>=-]+" %) (keyword (subs % 1))) ws)))

(defn- propagate-stage
  "Algebraic schema transfer function: given the schema flowing into a stage
  (a vector of keywords or nil), returns the schema flowing out of that stage."
  [in-schema ^String text]
  (let [t (str/trim text)
        [_ form-head] (re-find #"^#?\(\s*([^\s()\[\]{}]+)" t)
        ws (if (str/blank? t) [] (str/split t #"\s+"))
        [w1 w2 & wmore] ws
        head (or form-head (str/replace (str w1) #"^\^" ""))
        kw-args (if form-head
                  (mapv (comp keyword second) (re-seq #":([\w.*+!?<>=-]+)" t))
                  (extract-kws (rest ws)))]
    (case head
      "select" (if (seq kw-args) kw-args in-schema)
      "reject" (if (and in-schema (seq kw-args))
                 (let [drop-set (set kw-args)] (vec (remove drop-set in-schema)))
                 in-schema)
      "rename" (if (and in-schema (>= (count kw-args) 2))
                 (let [[from to] kw-args]
                   (mapv #(if (= % from) to %) in-schema))
                 in-schema)
      "insert" (if (seq kw-args)
                 (let [k (first kw-args)]
                   (if in-schema
                     (if (some #{k} in-schema) in-schema (conj (vec in-schema) k))
                     [k]))
                 in-schema)
      "open" (peek-file-keys w2)
      "parse" (get parse-keys w2)
      ("count-by" "enumerate" "transpose" "stats") (get command-keys head)
      (cond
        (row-preserving head) in-schema
        (get command-keys head) (get command-keys head)
        (cmd-schema-meta head) (cmd-schema-meta head)
        (and (nil? form-head) w1 (str/starts-with? w1 ":")) nil
        :else nil))))

(defn top-level-pipes
  "Offsets of the | that split line's stages before i, outside quotes and forms."
  [^String line i]
  (let [lim (min i (count line))]
    (loop [k 0 depth 0 q nil acc []]
      (if (>= k lim)
        acc
        (let [c (.charAt line k)]
          (cond
            q (cond
                (= c \\) (recur (+ k 2) depth q acc)
                (= c q) (recur (inc k) depth nil acc)
                :else (recur (inc k) depth q acc))
            (#{\' \"} c) (recur (inc k) depth c acc)
            (#{\( \[ \{} c) (recur (inc k) (inc depth) q acc)
            (#{\) \] \}} c) (recur (inc k) (max 0 (dec depth)) q acc)
            (and (= c \|) (zero? depth) (not= \| (get line (inc k))) (not= \| (get line (dec k))))
            (recur (inc k) depth q (conj acc k))
            :else (recur (inc k) depth q acc)))))))

(defn input-keys
  "Keys of the maps flowing into the place at i in line, computed via
  algebraic schema propagation through every stage before the current one."
  [^String line i]
  (if (= :clj (parse/classify line))
    (let [before (subs line 0 (min i (count line)))
          calls (re-seq #"\(\s*([a-z][\w-]*)[\s)]" before)]
      (some (fn [[_ n]] (or (get command-keys n) (cmd-schema-meta n))) (reverse calls)))
    (let [pipes (top-level-pipes line i)]
      (when (seq pipes)
        (let [bounds (map vector (cons -1 pipes) (concat pipes [i]))
              stages (mapv (fn [[a b]] (subs line (inc a) b)) bounds)]
          (reduce propagate-stage nil (butlast stages)))))))

;; ------------------------------------------------------------ arguments

(defn- arg-candidates
  "Completions for an argument of a command that knows its values, or nil."
  [^String line cursor word]
  (let [before (subs line 0 (min cursor (count line)))
        stage (str/triml (subs before (inc (or (last (top-level-pipes line cursor)) -1))))
        [cmd & args] (str/split stage #"\s+")
        nth-arg (dec (count (str/split (str stage "x") #"\s+")))
        pick (fn [group vs] (for [v vs :when (str/starts-with? v word)] {:value v :group group}))]
    (case cmd
      "cd" (filter #(str/ends-with? (:value %) "/") (path-candidates word))
      "parse" (when (= 1 nth-arg) (pick "kinds" (sort (map name (keys @(requiring-resolve 'cljsh.parsers/parsers))))))
      ("from" "to") (when (= 1 nth-arg) (pick "formats" ["json" "jsonl" "edn" "csv" "tsv" "toml" "lines"]))
      "http" (when (= 1 nth-arg) (pick "methods" ["get" "post" "put" "patch" "delete" "head"]))
      ("fg" "bg") (pick "jobs" (map #(str "%" %) (keys @st/jobs)))
      "help" (pick "commands" (sort (distinct (concat (keys @st/commands) exec/shell-builtins))))
      nil)))

(defn- symbols []
  (let [u (the-ns 'user)]
    (concat (map str (keys (ns-map u)))
            (for [[a n] (ns-aliases u) s (keys (ns-publics n))] (str a "/" s))
            ["def" "if" "do" "let" "fn" "loop" "recur" "quote" "try" "catch" "finally" "throw"])))

(defn path-candidates
  "Completions of word as a path, relative to the working directory."
  [word]
  (let [expanded (cond (= word "~") (str (st/home) "/")
                       (str/starts-with? word "~/") (str (st/home) (subs word 1))
                       :else word)
        slash (str/last-index-of expanded "/")
        dir-part (if slash (subs expanded 0 (inc slash)) "")
        shown-dir (if slash (subs word 0 (inc (str/last-index-of word "/"))) "")
        prefix (if slash (subs expanded (inc slash)) expanded)
        dir (java.io.File. ^String (st/resolve-path (if (= "" dir-part) "." dir-part)))]
    (for [n (sort (or (seq (.list dir)) []))
          :when (str/starts-with? n prefix)
          :when (or (str/starts-with? prefix ".") (not (str/starts-with? n ".")))
          :let [d? (.isDirectory (java.io.File. dir ^String n))]]
      {:value (str shown-dir n (when d? "/")) :display (str n (when d? "/")) :complete (not d?)})))

(defn candidates
  "Completion maps {:value :display :group :complete} for the word at
  cursor in line."
  [line cursor word]
  (cond
    (str/starts-with? word ":")
    (let [in (input-keys line cursor)]
      (concat (for [k in :let [s (str k)] :when (str/starts-with? s word)] {:value s :group "keys of the input"})
              (for [k (value-keywords) :let [s (str k)] :when (and (str/starts-with? s word) (not (some #{k} in)))]
                {:value s :group "keys of *1"})))
    (in-form? line cursor)
    (for [s (distinct (symbols)) :when (str/starts-with? s word)] {:value s :group "clojure"})
    (and (command-position? line cursor word) (not (str/includes? word "/")))
    (for [c (distinct (command-names)) :when (str/starts-with? c word)] {:value c :group "commands"})
    :else (or (seq (arg-candidates line cursor word)) (path-candidates word))))

(defn word-start
  "Where the word the cursor ends begins: after the last space or bracket,
  pipe, semicolon, ampersand or quote before the cursor."
  [^String line cursor]
  (loop [i cursor]
    (if (and (pos? i) (not (let [c (.charAt line (dec i))]
                             (or (Character/isWhitespace c) (#{\( \) \[ \] \{ \} \| \; \& \"} c)))))
      (recur (dec i))
      i)))

(defn complete
  "{:start where the word begins :candidates [{:value :display :group
  :complete}]} for the word ending at cursor in line."
  [^String line cursor]
  (let [start (word-start line cursor)
        word (subs line start cursor)]
    {:start start
     :candidates (vec (for [c (take 2000 (candidates line cursor word))]
                        (update c :complete #(if (nil? %) true %))))}))
