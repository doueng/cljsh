(ns cljsh.value
  "Where values meet bytes. Bytes from a program become a lazy seq of lines;
  values going to a program become text: a string as is, a seq of strings as
  lines, maps as one JSON object per line. from and to convert formats."
  (:require [cheshire.core :as json]
            [clojure.data.csv :as csv]
            [clojure.edn :as edn]
            [clojure.string :as str])
  (:import [java.io BufferedReader InputStreamReader OutputStream BufferedOutputStream]
           [java.nio.charset StandardCharsets]))

(defn- line-bytes ^bytes [x]
  (.getBytes (str (cond (string? x) x
                        (map? x) (json/generate-string x)
                        (keyword? x) (name x)
                        :else (pr-str x))
                  "\n")
             StandardCharsets/UTF_8))

(defn write-value!
  "Writes v to out as text by the rules above, then closes out. A reader that
  goes away early (EPIPE) ends the write quietly."
  [v ^OutputStream out]
  (let [o (BufferedOutputStream. out 65536)]
    (try
      (cond (nil? v) nil
            (bytes? v) (.write o ^bytes v)
            (string? v) (.write o (.getBytes (if (or (= "" v) (str/ends-with? v "\n")) ^String v (str v "\n")) StandardCharsets/UTF_8))
            (map? v) (.write o (line-bytes v))
            (instance? java.io.InputStream v) (with-open [^java.io.InputStream i v] (.transferTo i o))
            (or (sequential? v) (seq? v) (set? v)) (doseq [x v] (.write o (line-bytes x)))
            :else (.write o (line-bytes v)))
      (.flush o)
      (catch java.io.IOException _ nil)
      (finally (try (.close o) (catch Exception _ nil))))))

(defn value->string [v]
  (let [b (java.io.ByteArrayOutputStream.)] (write-value! v b) (.toString b "UTF-8")))

(defn reader-lines
  "Lazy seq of the lines of reader r. on-end runs once when the lines run
  out or reading fails; it may throw to report a failed program."
  [^BufferedReader r on-end]
  ;; core's line-seq is compiled into bb; a lazy-seq written here is
  ;; interpreted per line (9x slower) and concat for an end hook doubles the
  ;; time. So on-end is nil for program output: cljsh.exec checks exit codes
  ;; when the line is done instead.
  (if on-end
    (concat (line-seq r) (lazy-seq (try (.close r) (catch Exception _ nil)) (on-end) nil))
    (line-seq r)))

(defn stream-reader ^BufferedReader [^java.io.InputStream in]
  (BufferedReader. (InputStreamReader. in StandardCharsets/UTF_8) 65536))

;; ------------------------------------------------------------ formats

(defn- text-of [x]
  (cond (string? x) x
        (nil? x) ""
        (or (seq? x) (sequential? x)) (str/join "\n" x)
        (instance? java.io.InputStream x) (slurp x)
        :else (str x)))

(defn- csv-maps [rows]
  (let [[hdr & rows] rows
        ks (map (comp keyword #(str/replace (str/lower-case (str/trim %)) #"\s+" "-")) hdr)]
    (map #(zipmap ks %) rows)))

(defn- toml-value [s]
  (let [s (str/trim s)]
    (cond (re-matches #"\".*\"" s) (edn/read-string s)
          (re-matches #"'.*'" s) (subs s 1 (dec (count s)))
          (re-matches #"[+-]?\d+" s) (parse-long s)
          (re-matches #"[+-]?\d+\.\d+([eE][+-]?\d+)?" s) (parse-double s)
          (#{"true" "false"} s) (= "true" s)
          (str/starts-with? s "[") (mapv toml-value (remove str/blank? (str/split (subs s 1 (dec (count s))) #",")))
          :else s)))

(defn parse-toml
  "A small TOML reader: tables, dotted table headers, key = value with
  strings, numbers, booleans and flat arrays. Enough for config files."
  [text]
  (loop [[l & ls] (str/split-lines text) path [] m {}]
    (if (nil? l)
      m
      (let [l (str/trim (str/replace l #"\s+#[^\"']*$" ""))]
        (cond (or (str/blank? l) (str/starts-with? l "#")) (recur ls path m)
              (re-matches #"\[\[.*\]\]" l) (let [p (mapv keyword (str/split (subs l 2 (- (count l) 2)) #"\."))]
                                                (recur ls (conj p (count (get-in m p))) (update-in m p (fnil conj []) {})))
              (re-matches #"\[.*\]" l) (recur ls (mapv keyword (str/split (subs l 1 (dec (count l))) #"\.")) m)
              :else (let [[k v] (str/split l #"=" 2)
                          ks (map (comp keyword str/trim #(str/replace % "\"" "")) (str/split k #"\."))]
                      (recur ls path (assoc-in m (into path ks) (toml-value (or v ""))))))))))

(defn from
  "Parses text (a string, a seq of lines or a stream) in format fmt:
  :json, :jsonl, :edn, :csv, :tsv, :toml, :lines. Keys become keywords.
  As a command: some-cmd | from json"
  ([fmt] (fn [in] (from fmt in)))
  ([fmt in]
   (case (keyword (name fmt))
     :json (json/parse-string (text-of in) true)
     :jsonl (map #(json/parse-string % true) (remove str/blank? (if (string? in) (str/split-lines in) in)))
     :edn (edn/read-string (text-of in))
     :csv (csv-maps (csv/read-csv (text-of in)))
     :tsv (csv-maps (csv/read-csv (text-of in) :separator \tab))
     :toml (parse-toml (text-of in))
     :lines (if (string? in) (str/split-lines in) in)
     (throw (ex-info (str "from: unknown format " fmt) {:formats [:json :jsonl :edn :csv :tsv :toml :lines]})))))

(defn to
  "Prints value v in format fmt: :json, :jsonl, :edn, :csv, :tsv. Returns a string."
  ([fmt] (fn [v] (to fmt v)))
  ([fmt v]
   (case (keyword (name fmt))
     :json (json/generate-string v {:pretty true})
     :jsonl (str/join (map #(str (json/generate-string %) "\n") v))
     :edn (with-out-str (clojure.pprint/pprint v))
     (:csv :tsv) (let [ks (into [] (comp (mapcat keys) (distinct)) v)
                       w (java.io.StringWriter.)]
                   (csv/write-csv w (cons (map name ks) (map (fn [m] (map #(let [x (get m %)] (if (keyword? x) (name x) (str x))) ks)) v))
                                  :separator (if (= :tsv (keyword (name fmt))) \tab \,))
                   (str w))
     (throw (ex-info (str "to: unknown format " fmt) {})))))
