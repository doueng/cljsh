(ns cljsh.builtins
  "Data commands. Each returns Clojure data, mostly a lazy seq of maps, and
  takes string arguments so it works both as `ls -a /tmp` and as (ls \"-a\" \"/tmp\")."
  (:require [clojure.string :as str]
            [cljsh.state :as st]
            [cljsh.value :as value])
  (:import [java.io File]
           [java.nio.file Files LinkOption Path Paths FileSystems]
           [java.nio.file.attribute PosixFileAttributes PosixFilePermissions]))

(defn- pslurp
  "Reads a whole file. /proc files need a plain stream: bb's slurp fails on
  them with EINVAL."
  [path]
  (with-open [in (java.io.FileInputStream. (str path))] (slurp in)))

(def ^:private nofollow (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))

(defn- flags+args [args] (let [{f true a false} (group-by #(and (str/starts-with? % "-") (> (count %) 1)) args)] [(set (mapcat #(rest %) f)) a]))

(defn file-info
  "A map describing one file: :name :type :size :modified :mode, plus :target for a link."
  [^Path p name]
  (let [a ^PosixFileAttributes (Files/readAttributes p PosixFileAttributes ^"[Ljava.nio.file.LinkOption;" nofollow)
        type (cond (.isSymbolicLink a) :link (.isDirectory a) :dir (.isRegularFile a) :file :else :other)]
    (cond-> {:name name :type type :size (.size a)
             :modified (.toInstant (.lastModifiedTime a))
             :mode (PosixFilePermissions/toString (.permissions a))}
      (= type :link) (assoc :target (str (Files/readSymbolicLink p))))))

(defn ls
  "Lists directories (default the working directory) as a lazy seq of maps,
  sorted by name. -a includes hidden files. A file argument lists itself."
  [& args]
  (let [[flags paths] (flags+args args)
        all? (flags \a)
        paths (or (seq paths) ["."])]
    (mapcat (fn [p]
              (let [abs (st/resolve-path p)
                    f (File. ^String abs)]
                (cond
                  (.isDirectory f)
                  (let [names (sort (cond->> (seq (.list f)) (not all?) (remove #(str/starts-with? % "."))))
                        prefix (when (next paths) (str p "/"))]
                    ;; Large folders stat in parallel chunks: pmap keeps the seq lazy,
                    ;; reading only a few chunks ahead of what is used.
                    (let [info (fn [n] (try (file-info (.toPath (File. f ^String n)) (str prefix n))
                                            (catch java.nio.file.NoSuchFileException _ nil)))]
                      (if (< (count names) 2048)
                        (keep info names)
                        (mapcat identity (pmap #(doall (keep info %)) (partition-all 1024 names))))))
                  (or (.exists f) (Files/isSymbolicLink (.toPath f))) [(file-info (.toPath f) p)]
                  :else (throw (ex-info (str "ls: no such file or directory: " p) {:path p})))))
            paths)))

;; ------------------------------------------------------------ ps

(def proc-reads
  "How many /proc/PID entries ps has read; tests check that ps is lazy."
  (atom 0))

(defonce ^:private users
  (delay (into {} (for [l (str/split-lines (try (pslurp "/etc/passwd") (catch Exception _ "")))
                        :let [[n _ uid] (str/split l #":")]
                        :when uid]
                    [uid n]))))

(def ^:private page-size 16384)
(def ^:private clk-tck 100.0)

(defn proc-info
  "A map for the process with id pid, from /proc, or nil when it is gone."
  [pid]
  (swap! proc-reads inc)
  (try
    (let [stat (pslurp (str "/proc/" pid "/stat"))
          l (str/index-of stat "(") r (str/last-index-of stat ")")
          comm (subs stat (inc l) r)
          f (str/split (subs stat (+ r 2)) #" ")
          status (pslurp (str "/proc/" pid "/status"))
          uid (second (re-find #"Uid:\s+(\d+)" status))
          rss-kb (some-> (re-find #"VmRSS:\s+(\d+)" status) second parse-long)
          cmdline (str/trim (str/replace (pslurp (str "/proc/" pid "/cmdline")) (char 0) \space))]
      {:pid (parse-long pid)
       :ppid (parse-long (nth f 1))
       :name comm
       :state (case (nth f 0) "R" :running "S" :sleeping "D" :disk "Z" :zombie "T" :stopped "t" :traced "I" :idle (keyword (nth f 0)))
       :user (get @users uid uid)
       :cpu-s (/ (+ (parse-long (nth f 11)) (parse-long (nth f 12))) clk-tck)
       :mem (* 1024 (or rss-kb 0))
       :threads (parse-long (nth f 17))
       :command (if (str/blank? cmdline) (str "[" comm "]") cmdline)})
    (catch java.io.IOException _ nil)))

(defn ps
  "Processes as a lazy seq of maps (:pid :ppid :name :state :user :cpu-s :mem
  :threads :command), read from /proc one process at a time."
  [& _args]
  (let [pids (->> (.list (File. "/proc")) (filter #(re-matches #"\d+" %)) (sort-by parse-long))]
    (keep proc-info pids)))

;; ------------------------------------------------------------ df

(defn df
  "Mounted file systems with a size: :filesystem :type :mount :size :used :avail :use%."
  [& _args]
  (let [mounts (for [l (str/split-lines (pslurp "/proc/mounts"))
                     :let [[dev mnt type] (str/split l #" ")]]
                 [dev (str/replace mnt "\\040" " ") type])]
    (->> mounts
         (keep (fn [[dev mnt type]]
                 (try
                   (let [f (File. ^String mnt)
                         total (.getTotalSpace f) avail (.getUsableSpace f) free (.getFreeSpace f)]
                     (when (pos? total)
                       {:filesystem dev :type type :mount mnt :size total :used (- total free) :avail avail
                        :use% (Math/round (* 100.0 (/ (double (- total free)) total)))}))
                   (catch Exception _ nil))))
         (distinct))))

;; ------------------------------------------------------------ find

(defn find-files
  "Walks directories (default .) lazily, depth first, returning file maps
  with :path. Flags: -name GLOB, -type f|d|l, -maxdepth N. Hidden folders
  are walked too. Use ^find for GNU find."
  [& args]
  (let [[roots opts] (loop [as args roots [] opts {}]
                       (if-let [a (first as)]
                         (case a
                           "-name" (recur (nnext as) roots (assoc opts :name (second as)))
                           "-type" (recur (nnext as) roots (assoc opts :type ({"f" :file "d" :dir "l" :link} (second as))))
                           "-maxdepth" (recur (nnext as) roots (assoc opts :maxdepth (parse-long (second as))))
                           (recur (next as) (conj roots a) opts))
                         [(or (seq roots) ["."]) opts]))
        matcher (when-let [n (:name opts)] (.getPathMatcher (FileSystems/getDefault) (str "glob:" n)))
        walk (fn walk [^File dir rel depth]
               (lazy-seq
                (mapcat (fn [n]
                          (let [f (File. dir ^String n)
                                r (if (= rel ".") n (str rel "/" n))
                                info (try (assoc (file-info (.toPath f) n) :path r) (catch Exception _ nil))]
                            (when info
                              (concat
                               (when (and (or (nil? matcher) (.matches matcher (.getFileName (.toPath f))))
                                          (or (nil? (:type opts)) (= (:type opts) (:type info))))
                                 [info])
                               (when (and (= :dir (:type info)) (or (nil? (:maxdepth opts)) (< depth (:maxdepth opts))))
                                 (walk f r (inc depth)))))))
                        (sort (or (seq (.list dir)) [])))))]
    (mapcat (fn [root] (walk (File. ^String (st/resolve-path root)) root 1)) roots)))

;; ------------------------------------------------------------ open, http, env

(defn open
  "Reads a file and parses it by extension: .json .jsonl .edn .csv .tsv
  .toml become data; anything else is returned as a string."
  [path & _]
  (let [abs (st/resolve-path path)
        ext (some-> (re-find #"\.([A-Za-z0-9]+)$" abs) second str/lower-case)
        text (slurp abs)]
    (if (#{"json" "jsonl" "ndjson" "edn" "csv" "tsv" "toml"} ext)
      (value/from (if (= ext "ndjson") :jsonl ext) text)
      text)))

(defn http-get
  "GETs url. A JSON body is parsed into data; other bodies are strings."
  [url & _]
  (let [get (requiring-resolve 'babashka.http-client/get)
        resp (get url {:throw false})
        ct (str (get-in resp [:headers "content-type"]))]
    (when (>= (:status resp) 400)
      (throw (ex-info (str "http-get: " (:status resp) " " url) {:status (:status resp) :body (:body resp)})))
    (if (str/includes? ct "json") (value/from :json (:body resp)) (:body resp))))

(defn env-table
  "The shell's environment as {:name :value} maps."
  [& _]
  (for [[k v] (sort @st/env)] {:name k :value v}))

(defn sys
  "This machine: host, kernel, uptime, memory and load."
  [& _]
  (let [mem (into {} (for [l (str/split-lines (pslurp "/proc/meminfo"))
                           :let [[_ k v] (re-find #"^(\w+):\s+(\d+)" l)] :when k]
                       [k (* 1024 (parse-long v))]))
        [l1 l5 l15] (str/split (pslurp "/proc/loadavg") #" ")]
    {:host (str/trim (pslurp "/proc/sys/kernel/hostname"))
     :kernel (str/trim (pslurp "/proc/sys/kernel/osrelease"))
     :uptime-s (long (parse-double (first (str/split (pslurp "/proc/uptime") #" "))))
     :mem-total (get mem "MemTotal") :mem-available (get mem "MemAvailable")
     :swap-used (- (get mem "SwapTotal" 0) (get mem "SwapFree" 0))
     :load [(parse-double l1) (parse-double l5) (parse-double l15)]}))
