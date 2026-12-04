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
  "A map describing one file: :name :type :size :modified :mode, plus :target
  for a link. With long?, also ls -l's :user :group (bb's file system has
  no unix view, so no :links)."
  ([^Path p name] (file-info p name false))
  ([^Path p name long?]
   (let [a ^PosixFileAttributes (Files/readAttributes p PosixFileAttributes ^"[Ljava.nio.file.LinkOption;" nofollow)
         type (cond (.isSymbolicLink a) :link (.isDirectory a) :dir (.isRegularFile a) :file :else :other)]
     (cond-> {:name name :type type :size (.size a)
              :modified (.toInstant (.lastModifiedTime a))
              :mode (PosixFilePermissions/toString (.permissions a))}
       long? (assoc :user (.getName (.owner a)) :group (.getName (.group a)))
       (= type :link) (assoc :target (str (Files/readSymbolicLink p)))))))

(defonce ^:private fastbb-dir-stat
  (delay (when (find-ns 'fastbb.parallel) (resolve 'fastbb.parallel/dir-stat))))

(defonce ^:private fastbb-du
  (delay (when (find-ns 'fastbb.parallel) (resolve 'fastbb.parallel/du))))

(defonce ^:private uid-names
  (delay (into {} (for [l (str/split-lines (try (pslurp "/etc/passwd") (catch Exception _ "")))
                        :let [[n _ uid] (str/split l #":")]
                        :when (and uid (re-matches #"\d+" uid))]
                    [(parse-long uid) n]))))

(defonce ^:private gid-names
  (delay (into {} (for [l (str/split-lines (try (pslurp "/etc/group") (catch Exception _ "")))
                        :let [[n _ gid] (str/split l #":")]
                        :when (and gid (re-matches #"\d+" gid))]
                    [(parse-long gid) n]))))

(defn- parallel-ls-entries [abs prefix all? long?]
  ;; fastbb.parallel/dir-stat already returns entries sorted by :name.
  (let [raw (@fastbb-dir-stat abs (boolean all?))
        u-map (when long? @uid-names)
        g-map (when long? @gid-names)]
    (map (fn [m]
           (let [nm (if prefix (str prefix (:name m)) (:name m))
                 base {:name nm
                       :type (:type m)
                       :size (:size m)
                       :modified (java.time.Instant/ofEpochMilli (long (:mtime-ms m)))
                       :mode (:mode m)}]
             (cond-> base
               long? (assoc :user (get u-map (:uid m) (str (:uid m)))
                            :group (get g-map (:gid m) (str (:gid m))))
               (:target m) (assoc :target (:target m)))))
         raw)))

(defn ls
  "Lists directories (default the working directory) as a lazy seq of maps,
  sorted by name. -a includes hidden files; -l adds :user :group. A
  file argument lists itself. -h is accepted and changes nothing: sizes are
  numbers, which the table shows human-readable."
  [& args]
  (let [[flags paths] (flags+args args)
        all? (flags \a)
        long? (boolean (flags \l))
        paths (or (seq paths) ["."])]
    (mapcat (fn [p]
              (let [abs (st/resolve-path p)
                    f (File. ^String abs)]
                (cond
                  (.isDirectory f)
                  (let [prefix (when (next paths) (str p "/"))]
                    (if @fastbb-dir-stat
                      (parallel-ls-entries abs prefix all? long?)
                      (let [names (sort (cond->> (seq (.list f)) (not all?) (remove #(str/starts-with? % "."))))
                            info (fn [n] (try (file-info (.toPath (File. f ^String n)) (str prefix n) long?)
                                              (catch java.nio.file.NoSuchFileException _ nil)))]
                        (if (< (count names) 2048)
                          (keep info names)
                          (mapcat identity (pmap #(doall (keep info %)) (partition-all 1024 names)))))))
                  (or (.exists f) (Files/isSymbolicLink (.toPath f))) [(file-info (.toPath f) p long?)]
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

(defonce ^:private native-proc-info
  (delay (when (find-ns 'cljsh.native) (resolve 'cljsh.native/proc-info))))

(defn proc-info
  "A map for the process with id pid, from /proc, or nil when it is gone."
  [pid]
  (swap! proc-reads inc)
  (if-let [npi @native-proc-info]
    (when-let [m (npi (str pid))]
      (let [uid (:uid m)]
        (-> m (dissoc :uid) (assoc :user (get @users uid uid)))))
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
      (catch java.io.IOException _ nil))))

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
  with :path. Flags: -name GLOB, -type f|d|l, -maxdepth N, and -exclude GLOB
  (repeatable), which skips entries whose name matches and does not walk
  into them, as tree -I does. Hidden folders are walked too. Use ^find for
  GNU find."
  [& args]
  (let [[roots opts] (loop [as args roots [] opts {}]
                       (if-let [a (first as)]
                         (case a
                           "-name" (recur (nnext as) roots (assoc opts :name (second as)))
                           "-type" (recur (nnext as) roots (assoc opts :type ({"f" :file "d" :dir "l" :link} (second as))))
                           "-maxdepth" (recur (nnext as) roots (assoc opts :maxdepth (parse-long (second as))))
                           "-exclude" (recur (nnext as) roots (update opts :exclude (fnil conj []) (second as)))
                           (recur (next as) (conj roots a) opts))
                         [(or (seq roots) ["."]) opts]))
        glob (fn [g] (.getPathMatcher (FileSystems/getDefault) (str "glob:" g)))
        matcher (some-> (:name opts) glob)
        excluded? (let [ms (mapv glob (:exclude opts))]
                    (fn [^File f] (let [n (.getFileName (.toPath f))] (some #(.matches ^java.nio.file.PathMatcher % n) ms))))
        walk (fn walk [^File dir rel depth]
               (lazy-seq
                (mapcat (fn [n]
                          (let [f (File. dir ^String n)
                                r (cond (= rel ".") n (str/ends-with? rel "/") (str rel n) :else (str rel "/" n))
                                info (when-not (excluded? f) (try (assoc (file-info (.toPath f) n) :path r) (catch Exception _ nil)))]
                            (when info
                              (concat
                               (when (and (or (nil? matcher) (.matches matcher (.getFileName (.toPath f))))
                                          (or (nil? (:type opts)) (= (:type opts) (:type info))))
                                 [info])
                               (when (and (= :dir (:type info)) (or (nil? (:maxdepth opts)) (< depth (:maxdepth opts))))
                                 (walk f r (inc depth)))))))
                        (sort (or (seq (.list dir)) [])))))]
    (mapcat (fn [root] (walk (File. ^String (st/resolve-path root)) root 1)) roots)))

;; ------------------------------------------------------------ du

(defn- walk-size
  "Apparent bytes (files and folders, as du -b counts) and file count under
  path, not following links; what it cannot read counts as nothing. The
  walk is babashka.fs's, compiled, so only the callbacks are interpreted."
  [path]
  (let [size (volatile! 0) files (volatile! 0)]
    ((requiring-resolve 'babashka.fs/walk-file-tree) path
     {:pre-visit-dir (fn [_ ^java.nio.file.attribute.BasicFileAttributes a] (vswap! size + (.size a)) :continue)
      :visit-file (fn [_ ^java.nio.file.attribute.BasicFileAttributes a] (vswap! size + (.size a)) (vswap! files inc) :continue)
      :visit-file-failed (fn [_ _] :skip-subtree)})
    [@size @files]))

(defn- tree-size
  "walk-size of f, with f's own entries walked on several threads.
  Uses fastbb.parallel/du native multi-core walk when running on fastbb."
  [^File f]
  (if-let [native-du @fastbb-du]
    (native-du (str f))
    (if (and (.isDirectory f) (not (Files/isSymbolicLink (.toPath f))))
      (reduce (fn [[s n] [s2 n2]] [(+ s s2) (+ n n2)])
              [(.length f) 0]
              (pmap #(walk-size (str f "/" %)) (or (seq (.list f)) [])))
      (walk-size (str f)))))

(defn du
  "Disk use: for each path (default each entry of the working directory),
  {:path :size :files}, apparent bytes, links not followed; lazy, one entry
  at a time. -a includes hidden entries. ^du is the program."
  [& args]
  (let [[flags paths] (flags+args args)
        paths (or (seq paths)
                  (sort (cond->> (seq (.list (File. ^String @st/cwd))) (not (flags \a)) (remove #(str/starts-with? % ".")))))]
    (for [p paths
          :let [[size files] (tree-size (File. ^String (st/resolve-path p)))]]
      {:path p :size size :files files})))

;; ------------------------------------------------------------ which

(defn which
  "What each name runs, as maps {:name :kind :path}, in the order cljsh
  tries them: :alias (:path is the line it expands to), :builtin (a shell
  built-in), :command (a data command or defcmd), :program (its file),
  :function (a Clojure function in the user namespace). Only the first,
  the one that runs, unless -a, which lists every match, each program on
  PATH included. ^which is the program."
  [& args]
  (let [[flags names] (flags+args args)
        all? (flags \a)
        dirs (str/split (get @st/env "PATH" "") #":")
        builtins @(requiring-resolve 'cljsh.exec/shell-builtins)]
    (mapcat
     (fn [n]
       (let [v (try (ns-resolve (the-ns 'user) (symbol n)) (catch Exception _ nil))
             hits (concat
                   (when-let [e (get @st/aliases n)] [{:name n :kind :alias :path e}])
                   (when (builtins n) [{:name n :kind :builtin :path nil}])
                   (when-let [c (get @st/commands n)] [{:name n :kind :command :path (if (symbol? c) (str c) nil)}])
                   (for [d dirs
                         :let [f (File. ^String d ^String n)]
                         :when (and (.canExecute f) (not (.isDirectory f)))]
                     {:name n :kind :program :path (str f)})
                   (when (and v (fn? @v)) [{:name n :kind :function :path (str (symbol v))}]))]
         (if all? (distinct hits) (take 1 hits))))
     names)))

;; ------------------------------------------------------------ git, jj, herd

(defn- program-out
  "stdout of argv run in the shell's folder and environment; throws with
  its stderr when it fails."
  [& argv]
  (let [r @(apply babashka.process/process {:dir @st/cwd :env @st/env :out :string :err :string} argv)]
    (when-not (zero? (:exit r))
      (throw (ex-info (str (first argv) ": " (str/trim (:err r))) {:exit (:exit r)})))
    (:out r)))

(defn git-status
  "git status as data: one map per changed path, {:path :staged :worktree}
  (each :modified :added :deleted :renamed :copied :unmerged :untracked or
  nil), :from for a rename. The branch is the seq's metadata: (meta *1)."
  [& args]
  (let [out (apply program-out "git" "status" "--porcelain" "--branch" args)
        [head & lines] (str/split-lines out)
        [_ branch upstream] (re-find #"^## (\S+?)(?:\.\.\.(\S+))?(?: |$)" (str head))
        ahead (some-> (re-find #"ahead (\d+)" (str head)) second parse-long)
        behind (some-> (re-find #"behind (\d+)" (str head)) second parse-long)]
    (with-meta (vec ((requiring-resolve 'cljsh.parsers/git-status) lines))
      {:branch branch :upstream upstream :ahead (or ahead 0) :behind (or behind 0)})))

(defn jj-status
  "jj's working-copy change as data: one map per changed path, {:path
  :status} (:modified :added :deleted :renamed :copied), :from for a rename
  or copy. The change is the metadata: (meta *1) gives :change :commit
  :description :conflict."
  [& args]
  (let [rev (or (first args) "@")
        info (program-out "jj" "log" "--no-graph" "-r" rev "-T"
                          "change_id.short() ++ \"\\t\" ++ commit_id.short() ++ \"\\t\" ++ conflict ++ \"\\t\" ++ description.first_line() ++ \"\\n\"")
        [change commit conflict desc] (str/split (str/trim-newline info) #"\t" 4)]
    (with-meta (vec ((requiring-resolve 'cljsh.parsers/jj-diff) (program-out "jj" "diff" "--summary" "-r" rev)))
      {:change change :commit commit :conflict (= "true" conflict) :description (or desc "")})))

(defn jj-log
  "jj log as data: {:change :commit :author :time :bookmarks :empty
  :conflict :description} for each revision; arguments go to jj log, as
  in jj-log -r 'trunk()..@'."
  [& args]
  (let [tmpl (str "change_id.short() ++ \"\\t\" ++ commit_id.short() ++ \"\\t\" ++ author.email() ++ \"\\t\""
                  " ++ committer.timestamp().format(\"%Y-%m-%dT%H:%M:%S%:z\") ++ \"\\t\" ++ bookmarks.join(\",\") ++ \"\\t\""
                  " ++ empty ++ \"\\t\" ++ conflict ++ \"\\t\" ++ description.first_line() ++ \"\\n\"")
        out (apply program-out "jj" "log" "--no-graph" "-T" tmpl args)]
    (for [l (str/split-lines out) :when (not (str/blank? l))
          :let [[change commit author time bookmarks empty conflict desc] (str/split l #"\t" 8)]]
      {:change change :commit commit :author author
       :time (try (java.time.OffsetDateTime/parse time) (catch Exception _ time))
       :bookmarks (if (str/blank? bookmarks) [] (str/split bookmarks #","))
       :empty (= "true" empty) :conflict (= "true" conflict) :description (or desc "")})))

(defn services
  "Your Shepherd services (herd status) as {:service :state}, :state
  :running, :stopped, :one-shot or :timer."
  [& _]
  ((requiring-resolve 'cljsh.parsers/herd) (program-out "herd" "status")))

;; ------------------------------------------------------------ http

(defn http
  "An HTTP request: http get URL, http post URL BODY, also put, patch,
  delete and head. A map or seq body is sent as JSON; piped input is the
  body. A JSON response is parsed into data; others are strings. Throws on
  a status of 400 or more, with the response in ex-data."
  [method url & [body]]
  (let [request (requiring-resolve 'babashka.http-client/request)
        json? (or (map? body) (sequential? body))
        resp (request (cond-> {:method (keyword (str/lower-case (name method))) :uri url :throw false}
                        (some? body) (assoc :body (if json? ((requiring-resolve 'cheshire.core/generate-string) body) (str body)))
                        json? (assoc :headers {"content-type" "application/json"})))
        ct (str (get-in resp [:headers "content-type"]))]
    (when (>= (:status resp) 400)
      (throw (ex-info (str "http " (name method) ": " (:status resp) " " url) {:status (:status resp) :body (:body resp)})))
    (cond (= :head (keyword (str/lower-case (name method)))) (:headers resp)
          (str/includes? ct "json") (value/from :json (:body resp))
          :else (:body resp))))

;; ------------------------------------------------------------ open, http-get, env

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
