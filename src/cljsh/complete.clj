(ns cljsh.complete
  "Tab completion and syntax colours. Completion offers commands in
  command position, keywords of the last value after :, Clojure symbols
  inside forms, and paths everywhere else."
  (:require [clojure.string :as str]
            [cljsh.exec :as exec]
            [cljsh.parse :as parse]
            [cljsh.state :as st])
  (:import [org.jline.reader Candidate ParsedLine]
           [org.jline.utils AttributedString AttributedStringBuilder AttributedStyle]))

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
  {"ls" [:name :type :size :modified :mode :target]
   "find" [:path :name :type :size :modified :mode :target]
   "find-files" [:path :name :type :size :modified :mode :target]
   "ps" [:pid :ppid :name :state :user :cpu-s :mem :threads :command]
   "df" [:filesystem :type :mount :size :used :avail :use%]
   "du" [:path :size :files]
   "env" [:name :value] "env-table" [:name :value]
   "jobs" [:job :state :pgid :command]
   "history" [:index :command]
   "alias" [:alias :expands-to]
   "git-status" [:path :staged :worktree :from]
   "jj-status" [:path :status :from]
   "jj-log" [:change :commit :author :time :bookmarks :empty :conflict :description]
   "services" [:service :state]
   "sys" [:host :kernel :uptime-s :mem-total :mem-available :swap-used :load]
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
    "where" "sort-desc" "uniq" "uniq-by" "top" "find-text" "compact" "default" "select" "reject"
    "insert" "update-col" "vec" "doall"})

(defn- stage-keys
  "Keys of what a stage's text produces, or :same when it passes its input
  through, or nil when unknown."
  [^String text]
  (let [t (str/trim text)
        [_ form-head] (re-find #"^#?\(\s*([^\s()\[\]{}]+)" t)
        [w1 w2] (str/split t #"\s+")]
    (cond form-head (if (row-preserving form-head) :same (get command-keys form-head))
          (= w1 "parse") (get parse-keys w2)
          (row-preserving w1) :same
          :else (get command-keys (str/replace (str w1) #"^\^" "")))))

(defn- top-level-pipes
  "Offsets of the | that split line's stages before i, outside quotes and forms."
  [^String line i]
  (loop [k 0 depth 0 q nil acc []]
    (if (>= k i)
      acc
      (let [c (.charAt line k)]
        (cond q (recur (inc k) depth (cond (= c \\) (do nil q) (= c q) nil :else q) acc)
              (#{\' \"} c) (recur (inc k) depth c acc)
              (#{\( \[ \{} c) (recur (inc k) (inc depth) q acc)
              (#{\) \] \}} c) (recur (inc k) (max 0 (dec depth)) q acc)
              (and (= c \|) (zero? depth) (not= \| (get line (inc k))) (not= \| (get line (dec k))))
              (recur (inc k) depth q (conj acc k))
              :else (recur (inc k) depth q acc))))))

(defn input-keys
  "Keys of the maps flowing into the place at i in line, from the data
  commands before it, nil when unknown. In a command line: walk back over
  the stages before the current one; in Clojure: the last data command
  called before i, as in (->> (ps) (filter #(> (:mem %) ...)))."
  [^String line i]
  (if (= :clj (parse/classify line))
    (let [before (subs line 0 (min i (count line)))
          calls (re-seq #"\(\s*([a-z][\w-]*)[\s)]" before)]
      (some (fn [[_ n]] (get command-keys n)) (reverse calls)))
    (let [pipes (top-level-pipes line i)
          bounds (map vector (cons -1 pipes) (concat pipes [i]))
          stages (mapv (fn [[a b]] (subs line (inc a) b)) bounds)]
      (loop [k (- (count stages) 2)]
        (when (>= k 0)
          (let [r (stage-keys (stages k))]
            (cond (= :same r) (recur (dec k))
                  :else r)))))))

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

(defn complete [_reader ^ParsedLine pl ^java.util.List out]
  (let [line (.line pl) cursor (.cursor pl) word (subs (.word pl) 0 (.wordCursor pl))]
    (doseq [{:keys [value display group complete]} (take 2000 (candidates line cursor word))]
      (.add out (Candidate. value (or display value) group nil nil nil (if (nil? complete) true complete))))))

;; ------------------------------------------------------------ highlighting

(def ^:private s-cmd (.foreground AttributedStyle/DEFAULT AttributedStyle/GREEN))
(def ^:private s-bad (.foreground AttributedStyle/DEFAULT AttributedStyle/RED))
(def ^:private s-str (.foreground AttributedStyle/DEFAULT AttributedStyle/YELLOW))
(def ^:private s-kw (.foreground AttributedStyle/DEFAULT AttributedStyle/CYAN))
(def ^:private s-num (.foreground AttributedStyle/DEFAULT AttributedStyle/MAGENTA))
(def ^:private s-op (.bold AttributedStyle/DEFAULT))
(def ^:private s-dim (.faint AttributedStyle/DEFAULT))
(def ^:private s-var (.foreground AttributedStyle/DEFAULT AttributedStyle/BLUE))

(defn- clj-spans
  "Style spans [start end style] for Clojure text s beginning at offset."
  [^String s offset]
  (let [n (count s)]
    (loop [i 0 acc []]
      (if (>= i n)
        acc
        (let [c (.charAt s i)]
          (cond
            (= c \") (let [e (loop [k (inc i)] (cond (>= k n) n (= \\ (.charAt s k)) (recur (+ k 2)) (= \" (.charAt s k)) (inc k) :else (recur (inc k))))
                           e (min e n)]
                       (recur e (conj acc [(+ offset i) (+ offset e) s-str])))
            (= c \;) (recur n (conj acc [(+ offset i) (+ offset n) s-dim]))
            (= c \:) (let [e (loop [k (inc i)] (if (and (< k n) (not (re-matches #"[\s()\[\]{}\",]" (str (.charAt s k))))) (recur (inc k)) k))]
                       (recur e (conj acc [(+ offset i) (+ offset e) s-kw])))
            (and (Character/isDigit c) (or (zero? i) (re-matches #"[\s(\[{]" (str (.charAt s (dec i))))))
            (let [e (loop [k i] (if (and (< k n) (re-matches #"[0-9.xXa-fA-FNM/]" (str (.charAt s k)))) (recur (inc k)) k))]
              (recur e (conj acc [(+ offset i) (+ offset e) s-num])))
            (#{\( \) \[ \] \{ \}} c) (recur (inc i) (conj acc [(+ offset i) (+ offset i 1) s-dim]))
            :else (recur (inc i) acc)))))))

(defn- known-command? [w]
  (or (contains? @st/commands w) (exec/shell-builtins w) (contains? @st/aliases w)
      (str/starts-with? w "^")
      (some? (exec/which w))
      (let [v (try (ns-resolve (the-ns 'user) (symbol w)) (catch Exception _ nil))] (and v (fn? @v)))))

(defn- shell-spans [^String line]
  (let [toks (try (parse/tokenize line) (catch Exception _ nil))]
    (loop [[t & ts] toks cmd-pos true acc []]
      (if (nil? t)
        acc
        (if (:op t)
          (recur ts (contains? #{:pipe :and :or :seq :bg} (:op t)) (conj acc [(:start t) (:end t) s-op]))
          (let [w (:word t)
                txt (subs line (:start t) (:end t))
                clj (when (and (= 1 (count w)) (:clj (first w))) (clj-spans txt (:start t)))
                assign? (and cmd-pos (re-matches #"[A-Za-z_][A-Za-z0-9_]*=.*" txt))
                style (cond clj nil
                            assign? s-var
                            cmd-pos (if (known-command? txt) s-cmd s-bad)
                            (re-find #"^['\"]" txt) s-str
                            (str/starts-with? txt "$") s-var
                            :else nil)]
            (recur ts (and cmd-pos assign?)
                   (cond-> (into acc clj) style (conj [(:start t) (:end t) style])))))))))

(defn spans [^String line]
  (case (parse/classify line)
    :clj (clj-spans line 0)
    :shell (shell-spans line)
    []))

(defn highlight ^AttributedString [^String line]
  (let [sb (AttributedStringBuilder.)
        sp (sort-by first (spans line))]
    (loop [i 0 [[s e style] & more] sp]
      (cond
        (nil? s) (do (.append sb (subs line (min i (count line)))) (.toAttributedString sb))
        (< s i) (recur i more)
        :else (do (.append sb (subs line i s))
                  (.styled sb ^AttributedStyle style ^CharSequence (subs line s (min e (count line))))
                  (recur (min e (count line)) more))))))
