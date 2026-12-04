(ns cljsh.std
  "Nushell's table idioms as Clojure functions. Each takes the rows last,
  so it threads with ->> and works as a pipeline stage: ls | where :size >
  10kb | select :name :size | sort-desc :size. In a command line, :key is a
  keyword (with dotted paths like :a.b for nested maps), numbers are numbers,
  10kb/1.5mib are bytes, and 5m/2h/7d compare as durations against Instants.
  None shadows a clojure.core name."
  (:require [clojure.string :as str])
  (:import [java.time Duration Instant]))

(defn parse-duration-ms
  "Parses a duration literal like 500ms, 30s, 5m, 2h, 7d, 2w into
  milliseconds, or nil if s is not a duration."
  [s]
  (when-let [[_ n u] (and (string? s)
                          (re-matches #"(?i)(\d+(?:\.\d+)?)\s*(ms|s|m|h|d|w)" s))]
    (long (* (parse-double n)
             (case (str/lower-case u)
               "ms" 1 "s" 1000 "m" 60000 "h" 3600000
               "d" 86400000 "w" 604800000)))))

(defn ago
  "An Instant `dur` in the past: (ago \"5m\"), (ago \"2h\"), (ago \"7d\").
  Accepts a duration string or milliseconds."
  [dur]
  (let [ms (if (number? dur) (long dur) (or (parse-duration-ms (str dur))
                                            (throw (ex-info (str "ago: invalid duration " dur) {:duration dur}))))]
    (.minusMillis (Instant/now) ms)))

(defn arg
  "A word from a command line as a value: 10kb is 10000 bytes, 10kib is
  10240; other strings stay strings."
  [x]
  (if-let [[_ n u] (and (string? x) (re-matches #"(?i)(\d+(?:\.\d+)?)\s*(b|kb|mb|gb|tb|kib|mib|gib|tib)" x))]
    (long (* (parse-double n)
             (case (str/lower-case u)
               "b" 1 "kb" 1e3 "mb" 1e6 "gb" 1e9 "tb" 1e12
               "kib" 1024 "mib" 1048576 "gib" 1073741824 "tib" 1099511627776)))
    x))

(defn unit-literal
  "Evaluates a bare byte or duration unit literal produced by cljsh.parse."
  [s]
  (if (parse-duration-ms s) (ago s) (arg s)))

(defn key-getter
  "Fast accessor for key k (or fn): supports dotted keyword paths like :a.b
  for nested maps while keeping plain keyword lookup O(1)."
  [k]
  (cond
    (keyword? k)
    (let [nm (name k)]
      (if (str/includes? nm ".")
        (let [path (mapv keyword (str/split nm #"\."))]
          (fn [r]
            (if (and (map? r) (contains? r k))
              (get r k)
              (get-in r path))))
        (fn [r] (get r k))))
    (fn? k) k
    :else (fn [r] (get r k))))

(defn get-path
  "Reads key k from map r, traversing dotted keyword paths like :a.b."
  [r k]
  (if (and (keyword? k) (str/includes? (name k) "."))
    (if (and (map? r) (contains? r k))
      (get r k)
      (get-in r (mapv keyword (str/split (name k) #"\."))))
    (get r k)))

(defn- cmp-value
  "v made comparable with what is in the rows: a keyword for a keyword
  column written as a word, or an Instant for a duration string."
  [v sample]
  (cond (and (keyword? sample) (string? v)) (keyword (str/replace v #"^:" ""))
        (and (instance? Instant sample) (string? v))
        (if-let [ms (parse-duration-ms v)] (.minusMillis (Instant/now) ms) v)
        :else v))

(defn- compile-op
  "Compiles (op, raw-val) once per stage so regexes, sets and duration
  instants are never re-built per row."
  [op raw-v]
  (let [v (arg raw-v)
        op (cond (= op >) ">" (= op >=) ">=" (= op <) "<" (= op <=) "<=" (= op =) "=" (= op not=) "!=" :else op)]
    (if (fn? op)
      (fn [x] (try (boolean (op x (cmp-value v x))) (catch Exception _ false)))
      (case (str op)
        (">" "gt")
        (let [dur-ms (parse-duration-ms v)
              dur-inst (when dur-ms (.minusMillis (Instant/now) dur-ms))]
          (fn [x]
            (and (some? x)
                 (let [rhs (if (and dur-inst (instance? Instant x)) dur-inst (cmp-value v x))]
                   (pos? (compare x rhs))))))
        (">=" "ge")
        (let [dur-ms (parse-duration-ms v)
              dur-inst (when dur-ms (.minusMillis (Instant/now) dur-ms))]
          (fn [x]
            (and (some? x)
                 (let [rhs (if (and dur-inst (instance? Instant x)) dur-inst (cmp-value v x))]
                   (not (neg? (compare x rhs)))))))
        ("<" "lt")
        (let [dur-ms (parse-duration-ms v)
              dur-inst (when dur-ms (.minusMillis (Instant/now) dur-ms))]
          (fn [x]
            (and (some? x)
                 (let [rhs (if (and dur-inst (instance? Instant x)) dur-inst (cmp-value v x))]
                   (neg? (compare x rhs))))))
        ("<=" "le")
        (let [dur-ms (parse-duration-ms v)
              dur-inst (when dur-ms (.minusMillis (Instant/now) dur-ms))]
          (fn [x]
            (and (some? x)
                 (let [rhs (if (and dur-inst (instance? Instant x)) dur-inst (cmp-value v x))]
                   (not (pos? (compare x rhs)))))))
        ("=" "==" "eq")
        (let [kw-v (when (string? v) (keyword (str/replace v #"^:" "")))]
          (fn [x] (= x (if (and kw-v (keyword? x)) kw-v v))))
        ("!=" "not=" "ne")
        (let [kw-v (when (string? v) (keyword (str/replace v #"^:" "")))]
          (fn [x] (not= x (if (and kw-v (keyword? x)) kw-v v))))
        ("=~" "like")
        (let [re (re-pattern (str v))]
          (fn [x] (boolean (and x (re-find re (str x))))))
        ("!~" "not-like")
        (let [re (re-pattern (str v))]
          (fn [x] (not (and x (re-find re (str x))))))
        ("in")
        (let [s (set v)]
          (fn [x] (contains? s x)))
        ("starts-with")
        (let [p (str v)]
          (fn [x] (str/starts-with? (str x) p)))
        ("ends-with")
        (let [p (str v)]
          (fn [x] (str/ends-with? (str x) p)))
        (throw (ex-info (str "where: unknown operator " op)
                        {:ops ["gt" "ge" "lt" "le" "eq" "ne" "like" "not-like" "in" "starts-with" "ends-with" "> >= < <= = != =~ !~"]}))))))

(defn where-pred
  "Predicate fn of a row for where."
  ([pred]
   (cond (map? pred) (let [pairs (mapv (fn [[k v]] [(key-getter k) v]) pred)]
                       (fn [r] (every? (fn [[g v]] (= v (g r))) pairs)))
         (keyword? pred) (key-getter pred)
         :else pred))
  ([k op v]
   (let [g (key-getter k)
         f (compile-op op v)]
     (fn [r] (f (g r))))))

(defn where
  "Rows that match. (where pred rows), (where :key rows) for a truthy key,
  (where {:type :dir} rows) for equal values, or (where :key op value rows)
  with op > >= < <= gt ge lt le eq ne like (regex) not-like in starts-with
  ends-with: ls | where :size > 10kb, ps | where :name like emacs."
  ([pred] (filter (where-pred pred)))
  ([pred rows] (filter (where-pred pred) rows))
  ([k op v] (filter (where-pred k op v)))
  ([k op v rows] (filter (where-pred k op v) rows)))

(defn- select-row [ks r]
  (if (some #(and (keyword? %) (str/includes? (name %) ".")) ks)
    (reduce (fn [m k]
              (let [v (get-path r k)]
                (if (some? v) (assoc m k v) m)))
            {} ks)
    (select-keys r ks)))

(defn select
  "Only these keys of each row (or of one map): ls | select :name :size."
  [& ks+rows]
  (let [ks (vec (butlast ks+rows)) rows (last ks+rows)]
    (if (map? rows) (select-row ks rows) (map #(select-row ks %) rows))))

(defn reject
  "Each row without these keys: ps | reject :command."
  [& ks+rows]
  (let [ks (butlast ks+rows) rows (last ks+rows)]
    (if (map? rows) (apply dissoc rows ks) (map #(apply dissoc % ks) rows))))

(defn column
  "The values of one key, as nushell's get: ls | column :name."
  ([k] (map (key-getter k)))
  ([k rows] (map (key-getter k) rows)))

(defn columns
  "The keys the rows have, in order of first appearance."
  [rows]
  (if (map? rows) (vec (keys rows)) (into [] (comp (mapcat keys) (distinct)) rows)))

(defn sort-desc
  "Rows sorted by key (or fn), largest first: ls | sort-desc :size."
  [k rows]
  (sort-by (key-getter k) #(compare %2 %1) rows))

;; ------------------------------------------------------------ O(N log k) top

(defn- heap-sift-up! [^objects h ^objects keys-arr ^long idx]
  (loop [i idx]
    (when (pos? i)
      (let [p (unsigned-bit-shift-right (dec i) 1)]
        (when (neg? (compare (aget keys-arr i) (aget keys-arr p)))
          (let [tr (aget h i) tk (aget keys-arr i)]
            (aset h i (aget h p)) (aset keys-arr i (aget keys-arr p))
            (aset h p tr) (aset keys-arr p tk))
          (recur p))))))

(defn- heap-sift-down! [^objects h ^objects keys-arr ^long n ^long idx]
  (loop [i idx]
    (let [l (+ (* 2 i) 1)]
      (when (< l n)
        (let [r (inc l)
              smallest (if (and (< r n) (neg? (compare (aget keys-arr r) (aget keys-arr l)))) r l)]
          (when (neg? (compare (aget keys-arr smallest) (aget keys-arr i)))
            (let [tr (aget h i) tk (aget keys-arr i)]
              (aset h i (aget h smallest)) (aset keys-arr i (aget keys-arr smallest))
              (aset h smallest tr) (aset keys-arr smallest tk))
            (recur smallest)))))))

(defn top
  "The n rows with the largest key in O(N log n) time: ps | top 5 :mem."
  [n k rows]
  (let [limit (long (arg n))
        g (key-getter k)]
    (cond
      (<= limit 0) ()
      (> limit 4096) (take limit (sort-desc k rows))
      :else
      (let [h (object-array limit)
            ks (object-array limit)
            cnt (reduce
                 (fn [^long sz r]
                   (let [kv (g r)]
                     (cond
                       (< sz limit)
                       (do (aset h sz r)
                           (aset ks sz kv)
                           (heap-sift-up! h ks sz)
                           (inc sz))
                       (pos? (compare kv (aget ks 0)))
                       (do (aset h 0 r)
                           (aset ks 0 kv)
                           (heap-sift-down! h ks limit 0)
                           sz)
                       :else sz)))
                 0 rows)
            pairs (vec (for [i (range cnt)] [(aget ks i) (aget h i)]))]
        (mapv second (sort-by first #(compare %2 %1) pairs))))))

(defn uniq
  "Rows without repeats, first kept: (uniq rows). Lazy."
  ([] (distinct))
  ([rows] (distinct rows)))

(defn uniq-by
  "Rows whose key (or fn) value was not seen before: ps | uniq-by :name."
  ([k]
   (let [g (key-getter k)]
     (fn [rf]
       (let [seen (volatile! #{})]
         (fn
           ([] (rf))
           ([result] (rf result))
           ([result r]
            (let [v (g r)]
              (if (contains? @seen v)
                result
                (do (vswap! seen conj v) (rf result r))))))))))
  ([k rows]
   (let [g (key-getter k)
         seen (volatile! #{})]
     (filter (fn [r] (let [v (g r)] (when-not (contains? @seen v) (vswap! seen conj v) true))) rows))))

(defn count-by
  "How many rows have each value of key (or fn), most first, as rows
  {:value :count}: ps | count-by :user."
  [k rows]
  (let [g (key-getter k)
        freqs (persistent!
               (reduce (fn [m r]
                         (let [v (g r)]
                           (assoc! m v (inc (or (get m v) 0)))))
                       (transient {}) rows))]
    (->> freqs
         (map (fn [[v n]] {:value v :count n}))
         (sort-by :count >))))

(defn group-rows
  "Rows grouped by key (or fn) as {value [rows]}, as nushell's group-by;
  each group prints as its own table with (group-rows :type (ls))."
  [k rows]
  (group-by (key-getter k) rows))

(defn- numbers [k rows]
  (let [g (when k (key-getter k))]
    (keep #(let [v (if g (g %) %)] (when (number? v) v)) rows)))

(defn sum
  "The sum of key over rows, or of numbers: ls | sum :size."
  ([xs] (reduce (fn [acc x] (if (number? x) (+ acc x) acc)) 0 xs))
  ([k rows]
   (let [g (key-getter k)]
     (reduce (fn [acc r] (let [v (g r)] (if (number? v) (+ acc v) acc))) 0 rows))))

(defn avg
  "The mean of key over rows (nil for none): ps | avg :mem."
  ([xs] (avg nil xs))
  ([k rows]
   (let [g (when k (key-getter k))
         [s n] (reduce (fn [[s n] r]
                         (let [v (if g (g r) r)]
                           (if (number? v) [(+ s v) (inc n)] [s n])))
                       [0 0] rows)]
     (when (pos? n) (/ s (double n))))))

(defn stats
  "Count, sum, mean, min, median and max of key over rows: ls | stats :size."
  [k rows]
  (let [ns (vec (sort (numbers k rows))) n (count ns)]
    (when (pos? n)
      (let [s (reduce + 0 ns)]
        {:count n :sum s :mean (/ s (double n))
         :min (first ns) :median (ns (quot n 2)) :max (peek ns)}))))

(defn rename
  "Each row with key from renamed to to: ls | rename :name :file."
  ([from to] (map #(if (contains? % from) (-> % (assoc to (get % from)) (dissoc from)) %)))
  ([from to rows] (map #(if (contains? % from) (-> % (assoc to (get % from)) (dissoc from)) %) rows)))

(defn insert
  "Each row with key k set to (f row): ls | (insert :kb #(quot (:size %) 1024))."
  ([k f] (map #(assoc % k (f %))))
  ([k f rows] (map #(assoc % k (f %)) rows)))

(defn update-col
  "Each row with key k's value replaced by (f value), when it has k."
  ([k f] (map #(if (contains? % k) (update % k f) %)))
  ([k f rows] (map #(if (contains? % k) (update % k f) %) rows)))

(defn compact
  "Rows without nils, or (compact :key rows) without rows whose key is nil."
  ([rows] (remove nil? rows))
  ([k rows] (let [g (key-getter k)] (remove #(nil? (g %)) rows))))

(defn enumerate
  "Each item as {:index i :item x}."
  [rows]
  (map-indexed (fn [i x] {:index i :item x}) rows))

(defn find-text
  "Rows where some value contains text, ignoring case, as nushell's find:
  ps | find-text emacs."
  ([text]
   (let [t (str/lower-case (str text))]
     (filter (fn [r] (some #(str/includes? (str/lower-case (str %)) t) (if (map? r) (vals r) [r]))))))
  ([text rows]
   (let [t (str/lower-case (str text))]
     (filter (fn [r] (some #(str/includes? (str/lower-case (str %)) t) (if (map? r) (vals r) [r]))) rows))))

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
  ([f] (map f))
  ([f rows] (map f rows)))

(defn default
  "Each row with key k set to v where it is missing or nil."
  ([k v] (let [av (arg v)] (map #(if (nil? (get % k)) (assoc % k av) %))))
  ([k v rows] (let [av (arg v)] (map #(if (nil? (get % k)) (assoc % k av) %) rows))))

(defn flatten-rows
  "Rows whose key holds a seq made into one row per element:
  (flatten-rows :options (parse :mount text))."
  [k rows]
  (let [g (key-getter k)]
    (mapcat (fn [r] (let [vs (g r)] (if (sequential? vs) (map #(assoc r k %) vs) [r]))) rows)))

(defn window
  "Rows in groups of n, as nushell's chunks: (window 3 (range 10))."
  [n rows]
  (partition-all (arg n) rows))

;; ------------------------------------------------------------ pipeline fusion helpers

(defn stage-xf
  "Returns a transducer for a fusible cljsh.std / core stage given its
  command name and parsed args, or nil when the stage cannot fuse."
  [cmd args]
  (case cmd
    "where" (case (count args)
              1 (filter (where-pred (first args)))
              3 (filter (where-pred (nth args 0) (nth args 1) (nth args 2)))
              nil)
    "select" (when (seq args) (let [ks (vec args)] (map #(select-row ks %))))
    "reject" (when (seq args) (let [ks (vec args)] (map #(apply dissoc % ks))))
    "column" (when (= 1 (count args)) (map (key-getter (first args))))
    "rename" (when (= 2 (count args)) (rename (first args) (second args)))
    "insert" (when (= 2 (count args)) (insert (first args) (second args)))
    "update-col" (when (= 2 (count args)) (update-col (first args) (second args)))
    "compact" (case (count args)
                0 (remove nil?)
                1 (let [g (key-getter (first args))] (remove #(nil? (g %))))
                nil)
    "uniq" (when (empty? args) (distinct))
    "uniq-by" (when (= 1 (count args)) (uniq-by (first args)))
    "find-text" (when (= 1 (count args)) (find-text (first args)))
    "default" (when (= 2 (count args)) (default (first args) (second args)))
    "take" (when (= 1 (count args)) (take (long (arg (first args)))))
    "drop" (when (= 1 (count args)) (drop (long (arg (first args)))))
    nil))

(defn stage-sink
  "Returns a reducing sink fn (fn [xf rows] -> result) when cmd is a terminal
  aggregation that can fuse directly with upstream transducers via transduce."
  [cmd args]
  (case cmd
    "sum" (case (count args)
            0 (fn [xf rows] (transduce xf (fn ([acc] acc) ([acc x] (if (number? x) (+ acc x) acc))) 0 rows))
            1 (let [g (key-getter (first args))]
                (fn [xf rows] (transduce xf (fn ([acc] acc) ([acc r] (let [v (g r)] (if (number? v) (+ acc v) acc)))) 0 rows)))
            nil)
    "length" (when (empty? args)
               (fn [xf rows] (transduce xf (fn ([acc] acc) ([acc _] (inc acc))) 0 rows)))
    "count-by" (when (= 1 (count args))
                 (let [g (key-getter (first args))]
                   (fn [xf rows]
                     (let [freqs (persistent!
                                  (transduce xf
                                             (fn ([m] m)
                                                 ([m r] (let [v (g r)] (assoc! m v (inc (or (get m v) 0))))))
                                             (transient {}) rows))]
                       (->> freqs
                            (map (fn [[v n]] {:value v :count n}))
                            (sort-by :count >))))))
    "top" (when (= 2 (count args))
            (let [limit (long (arg (first args)))
                  k (second args)
                  g (key-getter k)]
              (when (and (pos? limit) (<= limit 4096))
                (fn [xf rows]
                  (let [h (object-array limit)
                        ks (object-array limit)
                        cnt (transduce
                             xf
                             (fn
                               ([sz] sz)
                               ([^long sz r]
                                (let [kv (g r)]
                                  (cond
                                    (< sz limit)
                                    (do (aset h sz r) (aset ks sz kv) (heap-sift-up! h ks sz) (inc sz))
                                    (pos? (compare kv (aget ks 0)))
                                    (do (aset h 0 r) (aset ks 0 kv) (heap-sift-down! h ks limit 0) sz)
                                    :else sz))))
                             0 rows)
                        pairs (vec (for [i (range cnt)] [(aget ks i) (aget h i)]))]
                    (mapv second (sort-by first #(compare %2 %1) pairs)))))))
    nil))

(def names
  "The functions here, for cljsh.api and help."
  '[where select reject column columns sort-desc top uniq uniq-by count-by group-rows sum avg stats
    rename insert update-col compact enumerate find-text transpose length each default flatten-rows window ago])
