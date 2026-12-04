(ns cljsh.history
  "The lines you ran, oldest first, for Up and Down prefix search
  (cljsh.edit), Ctrl+R, autosuggestions and the history built-in.

  Keeps JLine's flat file format (millis:line) for compatibility and fast
  startup, and when SQLite (statically linked in fastbb) is available via
  babashka.ffi, also maintains a rich SQLite+FTS5 database at <history>.db
  recording {cmd, cwd, exit, duration_ms, started_at} for structured
  `history` tables and cwd-boosted fuzzy/FTS5 Ctrl+R search."
  (:require [babashka.ffi :as ffi]
            [clojure.string :as str]
            [cljsh.state :as st]))

(def max-lines "Lines kept, as JLine's HISTORY_SIZE was." 10000)

(defn file [] (st/history-file))
(defn db-file [] (str (file) ".db"))

;; ------------------------------------------------------------ JLine flat file

(defn- unescape
  "JLine writes a newline as \\n and a backslash as \\\\."
  [^String s]
  (let [sb (StringBuilder.) n (count s)]
    (loop [i 0]
      (if (>= i n)
        (str sb)
        (let [c (.charAt s i)]
          (if (and (= c \\) (< (inc i) n))
            (let [d (.charAt s (inc i))]
              (.append sb (case d \n \newline \r \return d))
              (recur (+ i 2)))
            (do (.append sb c) (recur (inc i)))))))))

(defn- escape [^String s]
  (-> s (str/replace "\\" "\\\\") (str/replace "\n" "\\n") (str/replace "\r" "\\r")))

(defn entry
  "A history file line for line, run at millis."
  [millis line]
  (str millis ":" (escape line)))

(defn parse
  "The lines of a JLine history file's text: each is millis:line."
  [text]
  (vec (for [l (str/split-lines text)
             :let [[_ line] (re-matches #"(?s)\d+:(.*)" l)]
             :when line]
         (unescape line))))

;; ------------------------------------------------------------ SQLite + FTS5 (optional via FFI)

(def ^:private SQLITE_OK 0)
(def ^:private SQLITE_ROW 100)
(def ^:private SQLITE_TRANSIENT (ffi/segment -1))

(defonce ^:private sqlite-fns
  (delay
    (try
      {:open     (ffi/cfn "sqlite3_open" [:string :pointer] :int)
       :close    (ffi/cfn "sqlite3_close" [:pointer] :int)
       :exec     (ffi/cfn "sqlite3_exec" [:pointer :string :pointer :pointer :pointer] :int)
       :prepare  (ffi/cfn "sqlite3_prepare_v2" [:pointer :string :int :pointer :pointer] :int)
       :step     (ffi/cfn "sqlite3_step" [:pointer] :int)
       :finalize (ffi/cfn "sqlite3_finalize" [:pointer] :int)
       :bind-txt (ffi/cfn "sqlite3_bind_text" [:pointer :int :string :int :pointer] :int)
       :bind-i64 (ffi/cfn "sqlite3_bind_int64" [:pointer :int :long] :int)
       :col-txt  (ffi/cfn "sqlite3_column_text" [:pointer :int] :string)
       :col-i64  (ffi/cfn "sqlite3_column_int64" [:pointer :int] :long)}
      (catch Throwable _ nil))))

(defonce ^:private db-conn (atom nil))

(defn- sql-exec! [db ^String sql]
  (when-let [s @sqlite-fns]
    (let [nullp (ffi/segment 0)]
      ((:exec s) db sql nullp nullp nullp))))

(defn- close-db! []
  (when-let [s @sqlite-fns]
    (when-let [cur @db-conn]
      (reset! db-conn nil)
      (try ((:close s) (:db cur)) (catch Throwable _ nil)))))

(defn- ensure-db!
  "Opens (and initializes schema/FTS5 in) <history>.db if SQLite is available.
  Returns the sqlite3* handle or nil."
  []
  (when-let [s @sqlite-fns]
    (let [path (db-file)
          cur @db-conn]
      (if (and cur (= path (:path cur)))
        (:db cur)
        (try
          (when cur (close-db!))
          (let [f (java.io.File. ^String path)]
            (some-> (.getParentFile f) (.mkdirs))
            (with-open [arena (ffi/confined-arena)]
              (let [out-ptr (ffi/alloc arena 8)
                    _ (ffi/write out-ptr :long 0 0)
                    rc ((:open s) path out-ptr)
                    db (ffi/read out-ptr :pointer 0)]
                (if (= SQLITE_OK rc)
                  (do
                    (sql-exec! db "PRAGMA busy_timeout=5000; PRAGMA journal_mode=WAL; PRAGMA synchronous=NORMAL;")
                    (sql-exec! db "CREATE TABLE IF NOT EXISTS history (
                                     id INTEGER PRIMARY KEY AUTOINCREMENT,
                                     cmd TEXT NOT NULL,
                                     cwd TEXT NOT NULL,
                                     exit_code INTEGER NOT NULL,
                                     duration_ms INTEGER NOT NULL,
                                     started_at INTEGER NOT NULL);")
                    (sql-exec! db "CREATE VIRTUAL TABLE IF NOT EXISTS history_fts
                                     USING fts5(cmd, content='history', content_rowid='id');")
                    (sql-exec! db "CREATE TRIGGER IF NOT EXISTS history_ai AFTER INSERT ON history BEGIN
                                     INSERT INTO history_fts(rowid, cmd) VALUES (new.id, new.cmd);
                                   END;")
                    (reset! db-conn {:path path :db db})
                    db)
                  (do
                    (when (not= 0 (ffi/address db))
                      (try ((:close s) db) (catch Throwable _ nil)))
                    nil)))))
          (catch Throwable _ nil))))))

(defn- db-insert! [cmd cwd exit-code duration-ms started-at]
  (when-let [s @sqlite-fns]
    (when-let [db (ensure-db!)]
      (try
        (with-open [arena (ffi/confined-arena)]
          (let [stmt-ptr (ffi/alloc arena 8)
                sql "INSERT INTO history (cmd, cwd, exit_code, duration_ms, started_at) VALUES (?, ?, ?, ?, ?);"
                rc ((:prepare s) db sql -1 stmt-ptr (ffi/segment 0))]
            (when (= SQLITE_OK rc)
              (let [stmt (ffi/read stmt-ptr :pointer 0)]
                (try
                  ((:bind-txt s) stmt 1 (str cmd) -1 SQLITE_TRANSIENT)
                  ((:bind-txt s) stmt 2 (str (or cwd "")) -1 SQLITE_TRANSIENT)
                  ((:bind-i64 s) stmt 3 (long (or exit-code 0)))
                  ((:bind-i64 s) stmt 4 (long (or duration-ms 0)))
                  ((:bind-i64 s) stmt 5 (long (or started-at (System/currentTimeMillis))))
                  ((:step s) stmt)
                  (finally ((:finalize s) stmt)))))))
        (catch Throwable _ nil)))))

(defn- db-query [sql bind-fn row-fn]
  (when-let [s @sqlite-fns]
    (when-let [db (ensure-db!)]
      (try
        (with-open [arena (ffi/confined-arena)]
          (let [stmt-ptr (ffi/alloc arena 8)
                rc ((:prepare s) db sql -1 stmt-ptr (ffi/segment 0))]
            (when (= SQLITE_OK rc)
              (let [stmt (ffi/read stmt-ptr :pointer 0)]
                (try
                  (when bind-fn (bind-fn s stmt))
                  (loop [acc []]
                    (if (= SQLITE_ROW ((:step s) stmt))
                      (recur (conj acc (row-fn s stmt)))
                      acc))
                  (finally ((:finalize s) stmt)))))))
        (catch Throwable _ nil)))))

;; ------------------------------------------------------------ public API

(defonce ^:private entries (atom nil))

(defn reset-cache! []
  (close-db!)
  (reset! entries nil))

(defn lines
  "Every line in the history, oldest first."
  []
  (or @entries
      (reset! entries (let [f (java.io.File. ^String (file))]
                        (if (.exists f)
                          (let [ls (parse (slurp f))]
                            (if (> (count ls) (+ max-lines (quot max-lines 5)))
                              ;; Trimmed now and then, not at each line.
                              (let [kept (subvec ls (- (count ls) max-lines))]
                                (spit f (str (str/join "\n" (map #(entry 0 %) kept)) "\n"))
                                kept)
                              ls))
                          [])))))

(defn keep?
  "Whether line goes into the history: not blank, not starting with a
  space, not the line before it again, not prevd or nextd (Ctrl+O and Tab
  at an empty prompt), as JLine's defaults and cljsh's HISTORY_IGNORE had it."
  [line prev]
  (and (not (str/blank? line)) (not (str/starts-with? line " "))
       (not= line prev) (not (#{"prevd" "nextd"} line))))

(defn add!
  "Records a line that ran, in memory and in the flat history file."
  [line]
  (let [hist (lines)]
    (when (keep? line (peek hist))
      (swap! entries conj line)
      (try (let [f (java.io.File. ^String (file))]
             (.mkdirs (.getParentFile f))
             (spit f (str (entry (System/currentTimeMillis) line) "\n") :append true))
           (catch Exception _ nil)))))

(defn record!
  "Records a completed command with full metadata {cwd exit duration-ms started-at}
  into both the flat history file and the SQLite+FTS5 database when available."
  ([line] (record! line {}))
  ([line {:keys [cwd exit duration-ms started-at]}]
   (let [hist (lines)
         ts (or started-at (System/currentTimeMillis))]
     (when (keep? line (peek hist))
       (add! line)
       (db-insert! line (or cwd @st/cwd) (or exit 0) (or duration-ms 0) ts)))))

(defn rich-entries
  "Structured history rows for the `history` built-in. Returns rich SQLite
  maps {:index :command :cwd :exit :duration-ms :started-at} when SQLite
  has recorded rows, falling back to {:index :command} from the flat file."
  []
  (let [db-rows (db-query
                 "SELECT id, cmd, cwd, exit_code, duration_ms, started_at FROM history ORDER BY id ASC LIMIT 10000;"
                 nil
                 (fn [s stmt]
                   {:index ((:col-i64 s) stmt 0)
                    :command ((:col-txt s) stmt 1)
                    :cwd ((:col-txt s) stmt 2)
                    :exit ((:col-i64 s) stmt 3)
                    :duration-ms ((:col-i64 s) stmt 4)
                    :started-at (java.time.Instant/ofEpochMilli ((:col-i64 s) stmt 5))}))]
    (if (seq db-rows)
      db-rows
      (map-indexed (fn [i l] {:index i :command l}) (lines)))))

(defn- fts-query [q]
  (let [toks (remove str/blank? (str/split (str/replace q #"[^\p{L}\p{N}_-]+" " ") #"\s+"))]
    (when (seq toks)
      (str/join " AND " (map #(str "\"" % "\"*") toks)))))

(defn search
  "Searches history for `pat`, boosting commands run in `cwd` and newer
  commands. Uses SQLite FTS5 + LIKE when available, else in-memory substring."
  ([pat] (search pat @st/cwd))
  ([pat cwd]
   (if (str/blank? pat)
     (vec (rseq (vec (lines))))
     (let [fq (fts-query pat)
           db-hits (or
                    (when fq
                      (seq
                       (db-query
                        "SELECT h.cmd FROM history_fts f
                         JOIN history h ON h.id = f.rowid
                         WHERE history_fts MATCH ?
                         ORDER BY (CASE WHEN h.cwd = ? THEN 0 ELSE 1 END), h.id DESC
                         LIMIT 200;"
                        (fn [s stmt]
                          ((:bind-txt s) stmt 1 fq -1 SQLITE_TRANSIENT)
                          ((:bind-txt s) stmt 2 (str (or cwd "")) -1 SQLITE_TRANSIENT))
                        (fn [s stmt] ((:col-txt s) stmt 0)))))
                    (db-query
                     "SELECT cmd FROM history
                      WHERE instr(lower(cmd), lower(?)) > 0
                      ORDER BY (CASE WHEN cwd = ? THEN 0 ELSE 1 END), id DESC
                      LIMIT 200;"
                     (fn [s stmt]
                       ((:bind-txt s) stmt 1 pat -1 SQLITE_TRANSIENT)
                       ((:bind-txt s) stmt 2 (str (or cwd "")) -1 SQLITE_TRANSIENT))
                     (fn [s stmt] ((:col-txt s) stmt 0))))
           mem-hits (let [lp (str/lower-case pat)]
                      (for [l (rseq (vec (lines)))
                            :when (str/includes? (str/lower-case l) lp)]
                        l))]
       (vec (distinct (concat db-hits mem-hits)))))))
