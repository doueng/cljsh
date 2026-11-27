(ns cljsh.std
  "Nushell's table idioms as Clojure functions. Each takes the rows last,
  so it threads with ->> and works as a pipeline stage: ls | where :size gt
  10kb | select :name :size | sort-desc :size. In a command line, :key is a
  keyword, numbers are numbers and 10kb, 1.5mib and the like are bytes.
  None shadows a clojure.core name."
  (:require [clojure.string :as str]))

(defn- arg
  "A word from a command line as a value: 10kb is 10000 bytes, 10kib is
  10240; other strings stay strings."
  [x]
  (if-let [[_ n u] (and (string? x) (re-matches #"(?i)(\d+(?:\.\d+)?)\s*(b|kb|mb|gb|tb|kib|mib|gib|tib)" x))]
    (long (* (parse-double n)
             (case (str/lower-case u)
               "b" 1 "kb" 1e3 "mb" 1e6 "gb" 1e9 "tb" 1e12
               "kib" 1024 "mib" 1048576 "gib" 1073741824 "tib" 1099511627776)))
    x))

(defn- op-fn [op]
  (if (fn? op)
    ;; A Clojure fn such as >: a row it cannot compare (nil) does not match.
    #(try (boolean (op %1 %2)) (catch Exception _ false))
    (case (str op)
      ;; In a command line > and < redirect, so the words gt ge lt le work there.
      (">" "gt") #(and (some? %1) (pos? (compare %1 %2)))
      (">=" "ge") #(and (some? %1) (not (neg? (compare %1 %2))))
      ("<" "lt") #(and (some? %1) (neg? (compare %1 %2)))
      ("<=" "le") #(and (some? %1) (not (pos? (compare %1 %2))))
      ("=" "==" "eq") #(= %1 %2)
      ("!=" "not=" "ne") #(not= %1 %2)
      ("=~" "like") #(boolean (and %1 (re-find (re-pattern (str %2)) (str %1))))
      ("!~" "not-like") #(not (and %1 (re-find (re-pattern (str %2)) (str %1))))
      ("in") #(contains? (set %2) %1)
      ("starts-with") #(str/starts-with? (str %1) (str %2))
      ("ends-with") #(str/ends-with? (str %1) (str %2))
      (throw (ex-info (str "where: unknown operator " op) {:ops ["gt" "ge" "lt" "le" "eq" "ne" "like" "not-like" "in" "starts-with" "ends-with" "> >= < <= = != =~ !~ in a form"]})))))

(defn- cmp-value
  "v made comparable with what is in the rows: a keyword for a keyword
  column written as a word."
  [v sample]
  (cond (and (keyword? sample) (string? v)) (keyword (str/replace v #"^:" ""))
        :else v))

(defn where
  "Rows that match. (where pred rows), (where :key rows) for a truthy key,
  (where {:type :dir} rows) for equal values, or (where :key op value rows)
  with op gt ge lt le eq ne like (regex) not-like in starts-with ends-with,
  or in a form > >= < <= = != =~ !~: ls | where :size gt 10kb,
  ps | where :name like emacs, (where :size > \"10kb\" (ls))."
  ([pred rows]
   (cond (map? pred) (filter (fn [r] (every? (fn [[k v]] (= v (get r k))) pred)) rows)
         (keyword? pred) (filter pred rows)
         :else (filter pred rows)))
  ([k op v rows]
   (let [f (op-fn op) v (arg v)]
     (filter (fn [r] (let [x (get r k)] (f x (cmp-value v x)))) rows))))

(defn select
  "Only these keys of each row (or of one map): ls | select :name :size."
  [& ks+rows]
  (let [ks (butlast ks+rows) rows (last ks+rows)]
    (if (map? rows) (select-keys rows ks) (map #(select-keys % ks) rows))))

(defn reject
  "Each row without these keys: ps | reject :command."
  [& ks+rows]
  (let [ks (butlast ks+rows) rows (last ks+rows)]
    (if (map? rows) (apply dissoc rows ks) (map #(apply dissoc % ks) rows))))

(defn column
  "The values of one key, as nushell's get: ls | column :name."
  [k rows]
  (map #(get % k) rows))

(defn columns
  "The keys the rows have, in order of first appearance."
  [rows]
  (if (map? rows) (vec (keys rows)) (into [] (comp (mapcat keys) (distinct)) rows)))

(defn sort-desc
  "Rows sorted by key (or fn), largest first: ls | sort-desc :size."
  [k rows]
  (sort-by k #(compare %2 %1) rows))

(defn top
  "The n rows with the largest key: ps | top 5 :mem."
  [n k rows]
  (take (arg n) (sort-desc k rows)))

(defn uniq
  "Rows without repeats, first kept: (uniq rows). Lazy."
  [rows]
  (distinct rows))

(defn uniq-by
  "Rows whose key (or fn) value was not seen before: ps | uniq-by :name."
  [k rows]
  (let [seen (volatile! #{})]
    (filter (fn [r] (let [v (k r)] (when-not (contains? @seen v) (vswap! seen conj v) true))) rows)))

(defn count-by
  "How many rows have each value of key (or fn), most first, as rows
  {:value :count}: ps | count-by :user."
  [k rows]
  (->> (frequencies (map k rows))
       (map (fn [[v n]] {:value v :count n}))
       (sort-by :count >)))

(defn group-rows
  "Rows grouped by key (or fn) as {value [rows]}, as nushell's group-by;
  each group prints as its own table with (group-rows :type (ls))."
  [k rows]
  (group-by k rows))

(defn- numbers [k rows] (keep #(let [v (if k (get % k) %)] (when (number? v) v)) rows))

(defn sum
  "The sum of key over rows, or of numbers: ls | sum :size."
  ([xs] (reduce + 0 (numbers nil xs)))
  ([k rows] (reduce + 0 (numbers k rows))))

(defn avg
  "The mean of key over rows (nil for none): ps | avg :mem."
  ([xs] (avg nil xs))
  ([k rows] (let [ns (numbers k rows)] (when (seq ns) (/ (reduce + ns) (double (count ns)))))))

(defn stats
  "Count, sum, mean, min, median and max of key over rows: ls | stats :size."
  [k rows]
  (let [ns (vec (sort (numbers k rows))) n (count ns)]
    (when (pos? n)
      {:count n :sum (reduce + ns) :mean (/ (reduce + ns) (double n))
       :min (first ns) :median (ns (quot n 2)) :max (peek ns)})))

(defn rename
  "Each row with key from renamed to to: ls | rename :name :file."
  [from to rows]
  (map #(if (contains? % from) (-> % (assoc to (get % from)) (dissoc from)) %) rows))

(defn insert
  "Each row with key k set to (f row): ls | (insert :kb #(quot (:size %) 1024))."
  [k f rows]
  (map #(assoc % k (f %)) rows))

(defn update-col
  "Each row with key k's value replaced by (f value), when it has k."
  [k f rows]
  (map #(if (contains? % k) (update % k f) %) rows))

(defn compact
  "Rows without nils, or (compact :key rows) without rows whose key is nil."
  ([rows] (remove nil? rows))
  ([k rows] (remove #(nil? (get % k)) rows)))

(defn enumerate
  "Each item as {:index i :item x}."
  [rows]
  (map-indexed (fn [i x] {:index i :item x}) rows))

(defn find-text
  "Rows where some value contains text, ignoring case, as nushell's find:
  ps | find-text emacs."
  [text rows]
  (let [t (str/lower-case (str text))]
    (filter (fn [r] (some #(str/includes? (str/lower-case (str %)) t) (if (map? r) (vals r) [r]))) rows)))

(defn transpose
  "A map as rows {:key :value}, or rows of one map back into it."
  [x]
  (if (map? x)
    (map (fn [[k v]] {:key k :value v}) x)
    (into {} (map (juxt :key :value) x))))

(defn length
  "How many items, as nushell's length; like count."
  [rows]
  (count rows))

(defn each
  "(f item) for each item, as nushell's each; like map with the fn first."
  [f rows]
  (map f rows))

(defn default
  "Each row with key k set to v where it is missing or nil."
  [k v rows]
  (map #(if (nil? (get % k)) (assoc % k (arg v)) %) rows))

(defn flatten-rows
  "Rows whose key holds a seq made into one row per element:
  (flatten-rows :options (parse :mount text))."
  [k rows]
  (mapcat (fn [r] (let [vs (get r k)] (if (sequential? vs) (map #(assoc r k %) vs) [r]))) rows))

(defn window
  "Rows in groups of n, as nushell's chunks: (window 3 (range 10))."
  [n rows]
  (partition-all (arg n) rows))

(def names
  "The functions here, for cljsh.api and help."
  '[where select reject column columns sort-desc top uniq uniq-by count-by group-rows sum avg stats
    rename insert update-col compact enumerate find-text transpose length each default flatten-rows window])
