(ns cljsh.ipc
  "Content-negotiated zero-copy structured IPC between cljsh and fastbb/cljsh
  child processes using Linux memfd + fastbb.flat (FBBFLAT1).

  When cljsh pipes a structured value into a fastbb-capable child process, it
  passes a read-only memfd on fd 3 (CLJSH_DATA_FD=3) alongside the normal UTF-8
  stdin pipe, and an optional output pipe on fd 4 (CLJSH_OUT_FD=4) when feeding
  a downstream Clojure stage. Regular Unix programs ignore both fds and read/
  write UTF-8 text/JSONL transparently; fastbb scripts can call (read-input) /
  (write-output! v) to transfer Clojure data graphs with zero serialization."
  (:require [clojure.string :as str]))

(defonce ^:private flat-memfd
  (delay (when (find-ns 'fastbb.flat) (resolve 'fastbb.flat/memfd))))

(defonce ^:private flat-read-fd
  (delay (when (find-ns 'fastbb.flat) (resolve 'fastbb.flat/read-fd))))

(defonce ^:private flat-write-fd
  (delay (when (find-ns 'fastbb.flat) (resolve 'fastbb.flat/write-fd))))

(defn flat-available?
  "True when running under fastbb with fastbb.flat support."
  []
  (boolean @flat-memfd))

(defn flat-capable-cmd?
  "True when argv invokes a fastbb/cljsh process or CLJSH_FLAT_IPC=1 is set."
  [argv env]
  (or (= "1" (get env "CLJSH_FLAT_IPC"))
      (when-let [cmd (first argv)]
        (let [base (last (str/split (str cmd) #"/"))]
          (boolean (#{"fbb" "cljsh" "bb"} base))))))

(defn- sanitize-flat
  "Converts non-flat-native leaf values (like java.time.Instant) into plain
  values so fastbb.flat/memfd succeeds on table rows from ls/ps/history."
  [v]
  (cond
    (instance? java.time.Instant v) (str v)
    (map? v) (into {} (map (fn [[k val]] [k (sanitize-flat val)])) v)
    (vector? v) (mapv sanitize-flat v)
    (set? v) (into #{} (map sanitize-flat) v)
    (seq? v) (mapv sanitize-flat (take 100000 v))
    :else v))

(defn encode-memfd
  "Encodes value v into an anonymous Linux memfd using fastbb.flat/memfd.
  Returns the integer fd, or nil if v cannot be encoded as flat data."
  [v]
  (when-let [f @flat-memfd]
    (try
      (f (sanitize-flat v))
      (catch Throwable _ nil))))

(defn read-fd
  "Reads a fastbb.flat value from integer fd (zero-copy mmap for memfd/file,
  framed read for pipe). Returns nil on EOF or if fastbb.flat is unavailable."
  [fd]
  (when-let [f @flat-read-fd]
    (try
      (f (long fd))
      (catch Throwable _ nil))))

(defn write-fd!
  "Writes value v to integer fd using fastbb.flat/write-fd. Returns bytes written."
  [fd v]
  (when-let [f @flat-write-fd]
    (f (long fd) (sanitize-flat v))))

(defn read-input
  "In a child script spawned by cljsh, zero-copy maps the structured value
  passed via CLJSH_DATA_FD, or returns nil when not present."
  []
  (when-let [fd (some-> (System/getenv "CLJSH_DATA_FD") parse-long)]
    (read-fd fd)))

(defn write-output!
  "In a child script spawned by cljsh, writes a structured value to
  CLJSH_OUT_FD for zero-copy consumption by the next pipeline stage."
  [v]
  (when-let [fd (some-> (System/getenv "CLJSH_OUT_FD") parse-long)]
    (write-fd! fd v)))
