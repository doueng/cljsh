(ns cljsh.parsers
  "Turn the text output of common programs into data, in the spirit of jc.
  (parse :df lines) or, in a pipeline, ^df -k | parse df. Input is a string
  or a seq of lines. Numbers become numbers; headers become keywords."
  (:require [clojure.string :as str]))

(defn- lines-of [in] (if (string? in) (str/split-lines in) (vec in)))

(defn- num-or-str [s]
  (cond (re-matches #"-?\d+" s) (parse-long s)
        (re-matches #"-?\d+\.\d+" s) (parse-double s)
        :else s))

(defn- key-of [h] (keyword (str/replace (str/lower-case (str/trim h)) #"[^a-z0-9%]+" "-")))

(defn columns
  "Whitespace-aligned text with a header row (like nushell's detect columns).
  The last column takes the rest of each line, so commands keep their spaces."
  ([in] (columns in {}))
  ([in {:keys [rename]}]
   (let [[hdr & rows] (remove str/blank? (lines-of in))
         hdr (reduce (fn [h [from to]] (str/replace h from to)) hdr rename)
         ks (mapv key-of (str/split (str/trim hdr) #"\s+"))
         n (count ks)]
     (for [r rows]
       (zipmap ks (map num-or-str (str/split (str/trim r) #"\s+" n)))))))

(defn df
  "Output of df or df -k: the same keys as the df built-in, sizes in bytes."
  [in]
  (let [[hdr :as ls] (remove str/blank? (lines-of in))
        unit (if-let [[_ n] (re-find #"(?i)(\d+)K-blocks" (str hdr))] (* 1024 (parse-long n)) 1)
        rows (columns ls {:rename {"Mounted on" "Mounted-on"}})
        size-key (first (filter #(re-find #"blocks|size" (name %)) (keys (first rows))))]
    (for [r rows]
      (let [b #(when (number? %) (* unit %))]
        {:filesystem (:filesystem r) :size (b (get r size-key)) :used (b (:used r))
         :avail (b (or (:available r) (:avail r))) :use% (some-> (:use% r) str (str/replace "%" "") parse-long)
         :mount (:mounted-on r)}))))

(defn kv
  "Lines of key: value or key=value into one map."
  [in]
  (into {} (for [l (lines-of in)
                 :let [[_ k v] (re-find #"^\s*([^:=]+?)\s*[:=]\s*(.*)$" l)]
                 :when k]
             [(key-of k) (num-or-str (str/trim v))])))

(defn ls-l
  "Output of ls -l (without -h)."
  [in]
  (for [l (lines-of in)
        :let [m (re-matches #"^([-dlcbps][-rwxsStT]{9}[.+@]?)\s+(\d+)\s+(\S+)\s+(\S+)\s+(\d+)\s+(\w{3}\s+\d+\s+[\d:]+)\s+(.*)$" l)]
        :when m
        :let [[_ mode links user group size date name] m
              [name target] (str/split name #" -> " 2)]]
    (cond-> {:name name :type ({\d :dir \l :link \- :file} (first mode) :other) :mode (subs mode 1 10)
             :links (parse-long links) :user user :group group :size (parse-long size) :date date}
      target (assoc :target target))))

(defn git-status
  "Output of git status --porcelain (v1)."
  [in]
  (for [l (lines-of in) :when (>= (count l) 4)
        :let [x (subs l 0 1) y (subs l 1 2) path (subs l 3)
              [from to] (str/split path #" -> " 2)
              code {"M" :modified "A" :added "D" :deleted "R" :renamed "C" :copied "U" :unmerged "?" :untracked "!" :ignored " " nil}]]
    (cond-> {:path (or to from) :staged (code x) :worktree (code y)}
      to (assoc :from from))))

(defn passwd
  "/etc/passwd lines."
  [in]
  (for [l (lines-of in) :when (not (str/blank? l))
        :let [[user _ uid gid gecos home shell] (str/split l #":" -1)]]
    {:user user :uid (parse-long uid) :gid (parse-long gid) :gecos gecos :home home :shell shell}))

(defn mount
  "Output of mount."
  [in]
  (for [l (lines-of in)
        :let [m (re-matches #"^(\S+) on (.+) type (\S+) \((.*)\)$" l)]
        :when m
        :let [[_ dev mnt type opts] m]]
    {:filesystem dev :mount mnt :type type :options (str/split opts #",")}))

(defn env
  "KEY=VALUE lines (env, printenv)."
  [in]
  (for [l (lines-of in) :let [[k v] (str/split l #"=" 2)] :when v] {:name k :value v}))

(defn jj-diff
  "Output of jj diff --summary (or jj status's file lines): {:path :status},
  :from for a rename or copy written as dir/{old => new}."
  [in]
  (for [l (lines-of in)
        :let [[_ c path] (re-matches #"^([MADRC]) (.+)$" (str/trim l))]
        :when c
        :let [[_ pre old new post] (re-matches #"^(.*)\{(.*) => (.*)\}(.*)$" path)]]
    (cond-> {:path (if new (str pre new post) path)
             :status ({"M" :modified "A" :added "D" :deleted "R" :renamed "C" :copied} c)}
      new (assoc :from (str pre old post)))))

(defn herd
  "Output of herd status: {:service :state}."
  [in]
  (loop [[l & more] (lines-of in) state nil acc []]
    (if (nil? l)
      acc
      (if-let [[_ h] (re-matches #"^(\S.*):\s*$" l)]
        (recur more (condp re-find (str/lower-case h)
                      #"started|running" (if (re-find #"timer" (str/lower-case h)) :timer :running)
                      #"stopped" :stopped
                      #"one-shot" :one-shot
                      #"timer" :timer
                      (keyword (str/replace (str/lower-case h) #"\s+" "-")))
               acc)
        (if-let [[_ s] (re-matches #"^\s+[-+*]\s+(\S+).*$" l)]
          (recur more state (conj acc {:service s :state state}))
          (recur more state acc))))))

(defn pairs
  "Lines of KEY=\"value\" pairs (lsblk -P, blkid, /etc/os-release): one map
  per line, or one map for a file of one pair per line."
  [in]
  (let [rows (for [l (lines-of in) :when (not (str/blank? l)) :when (not (str/starts-with? (str/trim l) "#"))]
               (into {} (for [[_ k q v] (re-seq #"([A-Za-z_][\w.:-]*)=(?:\"((?:[^\"\\\\]|\\\\.)*)\"|(\S*))" l)]
                          [(key-of k) (num-or-str (or q v ""))])))]
    (if (every? #(= 1 (count %)) rows) (apply merge rows) rows)))

(def parsers
  {:columns columns
   :jj-diff jj-diff
   :herd herd
   :pairs pairs
   :df df
   :ps columns
   :free #(columns (cons (str "kind " (first (lines-of %))) (rest (lines-of %))))
   :kv kv
   :ls-l ls-l
   :git-status git-status
   :passwd passwd
   :mount mount
   :env env})

(defn parse
  "Parses input (a string or lines) as kind, a keyword or name from
  (keys parsers). As a command: some-program | parse df"
  ([kind] (fn [in] (parse kind in)))
  ([kind in]
   (let [f (get parsers (keyword (name kind)))]
     (when-not f (throw (ex-info (str "parse: unknown kind " kind) {:kinds (sort (keys parsers))})))
     (f in))))
