(ns cljsh.exec
  "Runs parsed command lines. Programs start through libc (cljsh.posix) in
  one process group per pipeline; program-to-program joints are kernel pipes;
  a Clojure stage reads a program as lazy lines and feeds one from a writer
  thread. A pipeline whose last stage is a program owns the terminal while it
  runs, so Ctrl+C and Ctrl+Z reach only it."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [clojure.edn :as edn]
            [cljsh.dirs :as dirs]
            [cljsh.ipc :as ipc]
            [clojure.string :as str]
            [cljsh.parse :as parse]
            [cljsh.posix :as px]
            [cljsh.state :as st]
            [cljsh.value :as value])
  (:import [java.io FileInputStream FileOutputStream]))

;; ------------------------------------------------------------ evaluation

(defn eval-form
  "Evaluates form in the user namespace."
  [form]
  (binding [*ns* (the-ns 'user)] (eval form)))

(defn take-input!
  "The input in cell, which is emptied. A stage takes its input from a cell,
  never a local, so nothing holds the head of a program's lines while the
  stage reads them: bb's interpreter keeps every local and argument alive
  until its fn returns, and a held head kept a million lines in memory and
  cost 40% more time in GC."
  [cell]
  (let [v @cell] (vreset! cell nil) v))

(defn- has-placeholder?
  "True when form references the _ placeholder symbol (outside nested fn/let bindings)."
  [form]
  (cond
    (= '_ form) true
    (and (seq? form) ('#{quote fn fn* clojure.core/fn} (first form))) false
    (coll? form) (boolean (some has-placeholder? form))
    :else false))

(defn stage-fn
  "The function of a cell (take-input!) that a parenthesised stage applies to
  its input: a fn literal is called with it; a form containing `_` binds `_`
  to the input (as-> semantics); any other form gets it threaded last (->>)."
  [form]
  (cond
    (and (seq? form) ('#{fn* fn clojure.core/fn} (first form)))
    (let [f (eval-form form)] (fn [cell] (f (take-input! cell))))
    (has-placeholder? form)
    (eval-form (list 'fn '[cljsh-cell]
                     (list 'let '[_ (cljsh.exec/take-input! cljsh-cell)]
                           form)))
    :else
    (eval-form (list 'fn '[cljsh-cell] (let [in '(cljsh.exec/take-input! cljsh-cell)]
                                        (if (seq? form) (concat form [in]) (list form in)))))))

(defn- apply-to-cell
  "A stage fn of a cell for f with args before the input (none when the
  cell is empty, as for a first stage)."
  [f args]
  (fn [cell]
    (if (some? @cell)
      (if (seq args) (apply f (concat args [(take-input! cell)])) (f (take-input! cell)))
      (apply f args))))

;; ------------------------------------------------------------ word expansion

(defn- glob-quote [s] (str/replace s #"([*?\[\]{}\\])" "\\\\$1"))

(defn- clj-words [v]
  (cond (nil? v) []
        (string? v) [v]
        (keyword? v) [(name v)]
        (map? v) [(value/value->string v)]
        (or (sequential? v) (seq? v) (set? v)) (mapv #(if (keyword? %) (name %) (str %)) v)
        :else [(str v)]))

(defn expand-glob
  "Matches pattern against the file system from the working directory.
  Returns the sorted matches, or throws when nothing matches, as fish does."
  [pattern]
  (let [abs? (str/starts-with? pattern "/")
        segs (str/split pattern #"/")
        [fixed globbed] (split-with #(not (re-find #"(?<!\\)[*?\[]" %)) segs)
        root-str (str/join "/" fixed)
        root (cond (and abs? (= root-str "")) "/"
                   (= root-str "") @st/cwd
                   abs? root-str
                   :else (st/resolve-path root-str))
        hits (when (fs/directory? root)
               (fs/glob root (str/join "/" globbed) {:hidden (str/starts-with? (last segs) ".")}))
        rel (fn [p] (let [r (str (fs/relativize root p))]
                      (if (= root-str "") (if abs? (str "/" r) r) (str root-str "/" r))))]
    (if (seq hits)
      (sort (map rel hits))
      (throw (ex-info (str "no matches for " pattern) {:pattern pattern})))))

(defn expand-word
  "Expands one word (a vector of parts) into a vector of strings."
  [parts]
  (if (and (= 1 (count parts)) (:clj (first parts)))
    (clj-words (eval-form (:clj (first parts))))
    (let [glob? (some :glob parts)
          text (apply str (for [p parts]
                            (cond (:lit p) (if glob? (glob-quote (:lit p)) (:lit p))
                                  (:q p) (if glob? (glob-quote (:q p)) (:q p))
                                  (:glob p) (:glob p)
                                  (:tilde p) (st/home)
                                  (:var p) (let [v (if (= "?" (:var p)) (str @st/last-exit) (get @st/env (:var p) ""))]
                                             (if glob? (glob-quote v) v))
                                  (:clj p) (let [ws (clj-words (eval-form (:clj p)))]
                                             (str/join " " ws)))))]
      (if glob? (vec (expand-glob text)) [text]))))

(defn expand-words [words] (into [] (mapcat expand-word) words))

;; ------------------------------------------------------------ command lookup

(defonce ^:private path-cache (atom {}))

(defn which
  "Absolute path of an executable named cmd on PATH, or nil."
  [cmd]
  (if (str/includes? cmd "/")
    (let [p (st/resolve-path cmd)] (when (and (fs/executable? p) (not (fs/directory? p))) p))
    (let [path (get @st/env "PATH" "")
          k [path cmd]]
      (if-let [hit (find @path-cache k)]
        (val hit)
        (let [r (some (fn [d] (let [f (str d "/" cmd)]
                                (when (and (fs/executable? f) (not (fs/directory? f))) f)))
                      (str/split path #":"))]
          (swap! path-cache assoc k r)
          r)))))

(defn clear-path-cache! [] (reset! path-cache {}))

(def shell-builtins
  "Commands that must run inside the shell itself."
  #{"cd" "exit" "jobs" "fg" "bg" "export" "unset" "pwd" "source" "alias" "history" "nrepl"
    "prevd" "nextd" "dirh" "z"})

(defn- read-arg
  "An argument for a Clojure function stage: a number, keyword or boolean
  as itself, anything else as a string."
  [s]
  (if (re-matches #"-?\d+(\.\d+)?|:[\w.*+!?/<>=-]+|true|false|nil" s)
    (edn/read-string s)
    s))

(defn- user-fn
  "The function name names in the user namespace. With not-core, only one
  that is not clojure.core's: cljsh's table functions and yours."
  ([name] (user-fn name false))
  ([name not-core]
   (let [v (try (ns-resolve (the-ns 'user) (symbol name)) (catch Exception _ nil))]
     (when (and v (fn? @v) (not (and not-core (= 'clojure.core (some-> v meta :ns ns-name))))) v))))

(defn resolve-command
  "What a command word runs: {:kind :shell|:command|:external|:clj-fn :name ...}.
  Order: ^name forces the program; shell built-ins; data commands; programs
  on PATH; a Clojure function in the user namespace. When values flow in
  (values-in?, the stage before is Clojure or a data command) a Clojure
  function other than clojure.core's comes before a program of the same
  name, so ps | top 5 :mem and ls | sum :size use cljsh's top and sum, not
  /bin/top and /bin/sum, while [{:a 1}] | cat still runs cat."
  ([name] (resolve-command name false))
  ([name values-in?]
   (cond
     (str/starts-with? name "^") (let [n (subs name 1)] {:kind :external :name n :path (which n)})
     (or (shell-builtins name) (dirs/dots name)) {:kind :shell :name name}
     (contains? @st/commands name) {:kind :command :name name :sym (get @st/commands name)}
     :else (let [v (when values-in? (user-fn name true))
                 p (when-not v (which name))
                 v (or v (when-not p (user-fn name)))]
             (cond v {:kind :clj-fn :name name :var v}
                   p {:kind :external :name name :path p}
                   :else {:kind :unknown :name name})))))

(defn command-fn [{:keys [sym]}]
  (if (symbol? sym)
    (or (requiring-resolve sym) (throw (ex-info (str "cannot load " sym) {})))
    sym))

;; ------------------------------------------------------------ jobs

(defn- next-job-id [] (inc (or (last (keys @st/jobs)) 0)))

(defn- give-tty! [pgid]
  (when-let [t @st/tty] (px/tcsetpgrp t pgid)))

(defn take-tty! []
  (when-let [t @st/tty] (px/tcsetpgrp t @st/shell-pgid)))

(defn wait-job!
  "Waits for the job's live processes in the foreground. Returns the job,
  :stopped when one stopped (Ctrl+Z), else :done with :exit of its last process."
  [job]
  (loop [job job]
    (let [live (remove (:codes job) (:pids job))]
      (if (empty? live)
        (assoc job :state :done :exit (get (:codes job) (last (:pids job)) 0))
        (let [r (px/waitpid (first live) px/WUNTRACED)]
          (case (:state r)
            :stopped (assoc job :state :stopped)
            (:exited :signaled) (recur (assoc-in job [:codes (first live)] (:code r)))
            :gone (recur (assoc-in job [:codes (first live)] 0))
            (recur job)))))))

(defn- job-line [job] (str "[" (:id job) "] " (name (:state job)) "  " (:cmd job)))

(defn interrupt!
  "Ctrl+C while a line runs: SIGINT to its process groups and an interrupt
  to the threads running its Clojure (a foreground line, or a Clojure job
  brought back with fg)."
  []
  (doseq [g @st/current-pgids] (px/kill (- g) px/SIGINT))
  (doseq [^Thread t @st/current-threads] (.interrupt t)))

;; A Clojure job: a pipeline that ends in Clojure, run with a trailing &, on
;; a thread of its own. It has no process group, so it can be interrupted
;; (fg, then Ctrl+C) but not stopped (verify/quint/jobs.qnt, thread jobs).

(defn- clj-job-done
  "The finished Clojure job's outcome: {:exit :value} or {:exit :error}."
  [job]
  (try {:exit 0 :value @(:future job)}
       (catch java.util.concurrent.ExecutionException e
         (let [c (.getCause e)]
           (if (instance? InterruptedException c) {:exit 130 :error c} {:exit (or (:exit (ex-data c)) 1) :error c})))
       (catch java.util.concurrent.CancellationException e {:exit 130 :error e})))

(defn- start-clj-job!
  "Runs f (the pipeline) on a thread as a background job; returns its id."
  [cmd f]
  (let [id (next-job-id)
        thread (promise)
        fut (future (deliver thread (Thread/currentThread)) (f))]
    (swap! st/jobs assoc id {:id id :kind :clj :cmd cmd :state :running :future fut :thread thread})
    (binding [*out* *err*] (println (str "[" id "] clj")))
    id))

(defn- clj-job-report!
  "The line reporting a finished Clojure job; its value goes in *1, an
  error in *e."
  [job]
  (let [{:keys [exit value error]} (clj-job-done job)
        u (the-ns 'user)]
    (if error
      (do (intern u '*e error)
          (str "[" (:id job) "] " (if (= exit 130) "interrupted" "failed") "  " (:cmd job)
               (when-not (= exit 130) (str ": " (ex-message error)))))
      (do (intern u '*1 value)
          (str "[" (:id job) "] done  " (:cmd job) "  → *1")))))

(defn foreground!
  "Runs job in the foreground until it ends or stops; updates the job table.
  Returns the exit code (148 when stopped, like bash's 128 + SIGTSTP)."
  [job]
  (give-tty! (:pgid job))
  (let [job (wait-job! job)]
    (take-tty!)
    ;; A job killed by a signal (Ctrl+C) leaves the cursor after ^C; start the
    ;; prompt on a fresh line, as fish does.
    (when (and (= :done (:state job)) (> (:exit job) 128) (not= (:exit job) (+ 128 px/SIGPIPE)))
      (binding [*out* *err*] (println)))
    (if (= :stopped (:state job))
      (let [id (or (:id job) (next-job-id))
            job (assoc job :id id)]
        (swap! st/jobs assoc id job)
        (binding [*out* *err*] (println) (println (job-line job)))
        148)
      (do (when (:id job) (swap! st/jobs dissoc (:id job)))
          (:exit job)))))

(defn reap-jobs!
  "Checks background jobs without blocking. Returns lines to report for
  jobs that ended or stopped."
  []
  (vec
   (for [[id job] @st/jobs
         :when (= :running (:state job))
         :when (or (not= :clj (:kind job)) (realized? (:future job)))
         :let [job (reduce (fn [job pid]
                             (if (contains? (:codes job) pid)
                               job
                               (let [r (px/waitpid pid (bit-or px/WNOHANG px/WUNTRACED))]
                                 (case (:state r)
                                   (:exited :signaled) (assoc-in job [:codes pid] (:code r))
                                   :gone (assoc-in job [:codes pid] 0)
                                   :stopped (assoc job :state :stopped)
                                   job))))
                           job (:pids job))
               job (if (every? (:codes job) (:pids job)) (assoc job :state :done) job)]
         :when (or (= :clj (:kind job)) (not= :running (:state job)))]
     (if (= :clj (:kind job))
       (do (swap! st/jobs dissoc id) (clj-job-report! job))
       (do (if (= :done (:state job)) (swap! st/jobs dissoc id) (swap! st/jobs assoc id job))
           (job-line job))))))

(defn- find-job [args]
  (let [id (some-> (first args) (str/replace #"^%" "") parse-long)]
    (or (if id (get @st/jobs id) (val (or (last @st/jobs) [nil nil])))
        (throw (ex-info (str "no such job" (when id (str " " id))) {})))))

(defn- wait-future
  "::pending while f runs; ::done once it ended, with a value or an error."
  [f ms]
  (try (if (= ::pending (deref f ms ::pending)) ::pending ::done)
       (catch java.util.concurrent.ExecutionException _ ::done)
       (catch java.util.concurrent.CancellationException _ ::done)))

(defn- fg-clj!
  "fg for a Clojure job: wait for its thread in the foreground, where Ctrl+C
  interrupts it. Returns {:exit :value}."
  [job]
  (let [^Thread t @(:thread job)]
    (swap! st/current-threads conj t)
    (try
      (loop [] (when (= ::pending (wait-future (:future job) 50)) (recur)))
      ;; Ctrl+C interrupts this thread too: let the job end, then report it.
      (catch InterruptedException _
        (.interrupt t)
        (loop [n 0]
          (when (and (< n 20) (= ::pending (try (wait-future (:future job) 50)
                                                (catch InterruptedException _ ::pending))))
            (recur (inc n))))
        ;; A flag left set would make the next wait throw at once.
        (Thread/interrupted))
      (finally (swap! st/current-threads disj t)
               (swap! st/jobs dissoc (:id job))))
    (let [{:keys [exit value error]} (clj-job-done job)]
      (when error
        (intern (the-ns 'user) '*e error)
        (binding [*out* *err*] (println (if (= exit 130) "interrupted" (str "error: " (ex-message error))))))
      {:exit exit :value value})))

(defn fg!
  "Brings a job to the foreground. Returns its exit code, or for a Clojure
  job {:exit :value}."
  [args]
  (let [job (find-job args)]
    (binding [*out* *err*] (println (:cmd job)))
    (if (= :clj (:kind job))
      (fg-clj! job)
      (do (give-tty! (:pgid job))
          (px/kill (- (:pgid job)) px/SIGCONT)
          (foreground! (assoc job :state :running))))))

(defn bg! [args]
  (let [job (assoc (find-job args) :state :running)]
    (when (= :clj (:kind job)) (throw (ex-info (str "bg: job " (:id job) " is Clojure, running already") {:exit 1})))
    (px/kill (- (:pgid job)) px/SIGCONT)
    (swap! st/jobs assoc (:id job) job)
    (binding [*out* *err*] (println (job-line job)))
    0))

;; ------------------------------------------------------------ pipelines

(defn- fd-stream [fd] (let [s (FileInputStream. (str "/proc/self/fd/" fd))] (px/close fd) s))
(defn- fd-out [fd] (let [s (FileOutputStream. (str "/proc/self/fd/" fd))] (px/close fd) s))

(defn- redirect-opens [redirs]
  (vec (for [{:keys [fd op target]} redirs :when (not= op :dup)]
         (let [[path & more] (expand-word target)]
           (when more (throw (ex-info "redirection target expands to several words" {:words (cons path more)})))
           [fd (st/resolve-path path)
            (case op :< px/O_RDONLY :> (bit-or px/O_WRONLY px/O_CREAT px/O_TRUNC) :>> (bit-or px/O_WRONLY px/O_CREAT px/O_APPEND))
            0644]))))

(defn- redirect-dups [redirs]
  (vec (for [{:keys [fd op target]} redirs :when (= op :dup)] [target fd])))

(defn- writer-thread [v fd]
  (let [out (fd-out fd)]
    (doto (Thread. #(value/write-value! v out)) (.setDaemon true) (.start))))

(defn- close-src!
  "Closes any unconsumed file descriptors in src."
  [src]
  (when (= :fd (:kind src))
    (when-let [fd (:fd src)] (try (px/close fd) (catch Exception _ nil)))
    (when-let [ffd (:flat-fd src)] (try (px/close ffd) (catch Exception _ nil)))))

(defn- source-value
  "The input value of a Clojure stage given the previous stage's output.
  Races :flat-fd (CLJSH_OUT_FD) and :fd (stdout) concurrently so a child
  writing >64 KB to stdout never deadlocks waiting for :flat-fd EOF."
  [src to-close]
  (case (:kind src)
    nil nil
    :value (:value src)
    :fd (let [fd (:fd src)]
          (if-let [ffd (:flat-fd src)]
            (let [s (java.io.PushbackInputStream. (fd-stream fd) 1)
                  winner (promise)
                  out-fut (future
                            (try
                              (let [b (.read s)]
                                (when (>= b 0) (deliver winner [:stdout b]))
                                b)
                              (catch Throwable _ -1)))
                  flat-fut (future
                             (try
                               (let [v (ipc/read-fd ffd)]
                                 (when (some? v) (deliver winner [:flat v]))
                                 v)
                               (catch Throwable _ nil)
                               (finally (px/close ffd))))
                  _ (future
                      (let [v @flat-fut
                            b @out-fut]
                        (cond
                          (some? v) (deliver winner [:flat v])
                          (>= b 0)  (deliver winner [:stdout b])
                          :else     (deliver winner [:eof nil]))))
                  [kind payload] @winner]
              (case kind
                :flat (do (try (.close s) (catch Exception _ nil)) payload)
                :stdout (do (.unread s (int payload))
                            (swap! to-close conj s)
                            (value/reader-lines (value/stream-reader s) nil))
                :eof (do (try (.close s) (catch Exception _ nil)) ())))
            (let [s (fd-stream fd)]
              (swap! to-close conj s)
              (value/reader-lines (value/stream-reader s) nil))))))

(declare run-shell-builtin)

(defn- compile-q-clause
  "Rewrites a `?` predicate clause like (> :size 10kb) or (= :type :file) into
  an expression over row symbol `row-sym`. Keywords in value position of
  comparison ops stay keywords if the first arg was already a keyword column;
  quoted strings stay literal strings."
  [row-sym form]
  (let [unit-sym? (fn [x] (and (symbol? x) (nil? (namespace x))
                               (not (re-matches #"\d+(?:\.\d+)?M" (name x)))
                               (re-matches #"(?i)\d+(?:\.\d+)?(b|kb|mb|gb|tb|kib|mib|gib|tib|ms|s|m|h|d|w)" (name x))))]
    (cond
      (keyword? form) (list 'cljsh.std/get-path row-sym form)
      (unit-sym? form) (let [s (name form)
                             std-arg (requiring-resolve 'cljsh.std/arg)
                             dur-ms ((requiring-resolve 'cljsh.std/parse-duration-ms) s)]
                         (if dur-ms
                           (list 'cljsh.std/ago s)
                           (std-arg s)))
      (seq? form)
      (let [[op & args] form]
        (cond
          (= 'quote op) form
          (= 'cljsh.std/unit-literal op)
          (let [s (first args)
                std-arg (requiring-resolve 'cljsh.std/arg)
                dur-ms ((requiring-resolve 'cljsh.std/parse-duration-ms) s)]
            (if dur-ms (list 'cljsh.std/ago s) (std-arg s)))
          ;; In (= :type :file) or (not= :type :dir), the first keyword is a column
          ;; lookup and the second keyword is a literal keyword value!
          (and ('#{= not=} op) (= 2 (count args)) (keyword? (first args)) (keyword? (second args)))
          (list op (list 'cljsh.std/get-path row-sym (first args)) (second args))
          ;; In (> :size 10kb) etc., handle nil column values safely and parse units.
          (and ('#{> >= < <=} op) (= 2 (count args)))
          (let [x-sym (gensym "x__")
                lhs (compile-q-clause row-sym (first args))
                rhs (compile-q-clause row-sym (second args))]
            (list 'let [x-sym lhs]
                  (list 'and (list 'some? x-sym) (list (case op > 'pos? >= '(comp not neg?) < 'neg? <= '(comp not pos?))
                                                       (list 'compare x-sym rhs)))))
          :else
          (cons op (map #(compile-q-clause row-sym %) args))))
      :else form)))

(defn- build-q-stage
  "Builds a fusible filter stage for `ls | ? (> :size 10kb) (= :type :file)`."
  [word-parts redirs]
  (let [row-sym (gensym "row__")
        clauses (for [w (rest word-parts)]
                  (cond
                    (and (= 1 (count w)) (:clj (first w))) (compile-q-clause row-sym (:clj (first w)))
                    :else (let [txt (str/join "" (expand-word w))
                                v (read-arg txt)]
                            (compile-q-clause row-sym v))))
        pred-form (list 'fn [row-sym] (if (seq clauses) (cons 'and clauses) true))
        pred (eval-form pred-form)
        xf (filter pred)]
    {:run :clj :redirs redirs :xf xf
     :f (fn [cell] (filter pred (take-input! cell)))}))

(def ^:private fusible-ns '#{cljsh.std cljsh.api clojure.core})

(defn- std-resolve-fusion [v name args]
  (when (and v (fusible-ns (some-> v meta :ns ns-name)))
    (when-let [sxf (try (requiring-resolve 'cljsh.std/stage-xf) (catch Exception _ nil))]
      (let [xf (sxf name args)
            sink (when-not xf
                   (when-let [ss (try (requiring-resolve 'cljsh.std/stage-sink) (catch Exception _ nil))]
                     (ss name args)))]
        (cond xf {:xf xf}
              sink {:sink sink}
              :else nil)))))

(defn- classify-stage
  "Expands a :cmd stage and decides how it runs. prev is the plan of the
  stage before, or nil."
  [prev stage]
  (if (= :clj (:op stage))
    {:run :clj :f (stage-fn (:form stage)) :form (:form stage) :redirs (vec (:redirs stage))}
    ;; `?` predicate shorthand: keep raw Clojure clauses unevaluated so keywords
    ;; and size/duration literals compile into a row predicate transducer.
    (if (and (seq (:words stage)) (#{[{:lit "?"}] [{:glob "?"}]} (first (:words stage))) (empty? (:assigns stage)))
      (build-q-stage (:words stage) (vec (:redirs stage)))
      (let [argv (expand-words (:words stage))
            assigns (into {} (for [[k w] (:assigns stage)] [k (str/join " " (expand-word w))]))
            alias (get @st/aliases (first argv))
            [argv extra-redirs] (if alias
                                  (let [a (-> (parse/parse alias) :items first :pipeline :stages first)]
                                    [(into (expand-words (:words a)) (rest argv)) (:redirs a)])
                                  [argv nil])
            redirs (into (vec extra-redirs) (:redirs stage))]
        (if (empty? argv)
          (do (swap! st/env merge assigns) {:run :noop})
          (if-let [k (when (re-matches #":[\w.*+!?<>=-]+" (first argv)) (keyword (subs (first argv) 1)))]
            ;; ls | :name or ls | :a.b: a keyword is a stage too, nushell's get:
            ;; the field of a map, or the column of a seq of maps.
            (let [getter ((requiring-resolve 'cljsh.std/key-getter) k)]
              {:run :clj :redirs redirs
               :f (fn [cell] (let [in (take-input! cell)]
                               (if (and (sequential? in) (map? (first in))) (map getter in) (getter in))))})
           (let [r (resolve-command (first argv) (or (contains? #{:clj :shell} (:run prev))
                                                     (boolean (:flat-out prev))))]
             (case (:kind r)
               :external (let [av (into [(or (:path r) (:name r))] (rest argv))]
                           {:run :ext :argv av :env assigns :redirs redirs
                            :flat-out (and (ipc/flat-available?) (ipc/flat-capable-cmd? av (merge @st/env assigns)))})
               :shell {:run :shell :argv argv :redirs redirs}
               :command (let [f (command-fn r)]
                          {:run :clj :redirs redirs :f (apply-to-cell f (rest argv))})
               :clj-fn (let [f @(:var r)
                             args (mapv read-arg (rest argv))
                             fuse (when (empty? redirs) (std-resolve-fusion (:var r) (:name r) args))]
                         (merge {:run :clj :redirs redirs :f (apply-to-cell f args)} fuse))
               :unknown (throw (ex-info (str (first argv) ": command not found") {:cmd (first argv) :exit 127}))))))))))

(defn- file-lines [path]
  (value/reader-lines (value/stream-reader (FileInputStream. ^String (st/resolve-path path))) nil))

(declare run-plan)

(defn run-pipeline
  "Runs one pipeline. mode :interactive lets a trailing program write to the
  terminal; :capture collects stdout of a trailing program as a string.
  Returns {:exit n} for a trailing program, {:value v :exit 0 :cleanup f}
  for a trailing Clojure stage (call cleanup after using v)."
  [{:keys [stages]} {:keys [mode bg? cmd plan]}]
  (let [plan (or plan (reduce (fn [plan s] (conj plan (classify-stage (peek plan) s))) [] stages))]
    (if (and bg? (not= :ext (:run (peek plan))))
      ;; (form) &: a Clojure job on a thread of its own.
      (do (start-clj-job! cmd (fn []
                                (let [{:keys [value cleanup]} (run-pipeline nil {:mode :capture :cmd cmd :plan plan})]
                                  (try (if (seq? value) (doall value) value)
                                       (finally (when cleanup (cleanup)))))))
          {:exit 0})
      (run-plan plan mode bg? cmd))))

(defn- run-plan [plan mode bg? cmd]
  (let [n (count plan)
        pgid (atom nil)
        job (atom {:pids [] :codes {} :cmd cmd :state :running})
        to-close (atom [])
        last-ext? (= :ext (:run (peek plan)))
        fg-tty (when (and last-ext? (not bg?) (= mode :interactive)) @st/tty)]
    (loop [i 0 src nil]
      (if (= i n)
        ;; done launching
        (cond
          (= :ext (:run (peek plan)))
          (let [jobv (assoc @job :pgid @pgid)]
            (cond
              bg? (let [id (next-job-id)]
                    (swap! st/jobs assoc id (assoc jobv :id id))
                    (binding [*out* *err*] (println (str "[" id "] " (:pgid jobv))))
                    {:exit 0})
              (= mode :capture) (let [out (slurp (fd-stream (:fd src)))]
                                  {:exit (:exit (wait-job! jobv)) :out out})
              fg-tty {:exit (foreground! jobv)}
              :else {:exit (:exit (wait-job! jobv))}))
          :else
          {:exit (or (:exit src) 0) :value (:value src)
           ;; Programs feeding Clojure: stop the ones still running (the value
           ;; did not need the rest), then report any that failed on their own.
           :cleanup (fn []
                      (doseq [^java.io.Closeable s @to-close] (try (.close s) (catch Exception _ nil)))
                      ;; A program that just closed its output may not have exited
                      ;; yet: give it 10 ms so its exit code is not lost to our kill.
                      (loop [n 0]
                        (doseq [pid (:pids @job)
                                :when (not (contains? (:codes @job) pid))
                                :let [r (px/waitpid pid px/WNOHANG)]
                                :when (#{:exited :signaled} (:state r))]
                          (swap! job assoc-in [:codes pid] (:code r)))
                        (when (and (< n 10) (not-every? (:codes @job) (:pids @job)))
                          (Thread/sleep 1)
                          (recur (inc n))))
                      (let [killed (set (for [pid (:pids @job) :when (not (contains? (:codes @job) pid))]
                                          (do (px/kill pid px/SIGTERM) pid)))]
                        (when (seq (:pids @job))
                          (let [j (wait-job! @job)
                                [bad c] (first (for [pid (:pids j) :let [c (get (:codes j) pid)]
                                                     :when (and (not (killed pid)) (not (#{0 (+ 128 px/SIGPIPE)} c)))]
                                                 [(get-in @job [:names pid] cmd) c]))]
                            (when bad
                              (throw (ex-info (str bad ": exited with " c) {:cmd bad :exit c})))))))})
        (let [stg (nth plan i)
              last? (= i (dec n))]
          (case (:run stg)
            :noop (recur (inc i) src)
            :shell (let [v (run-shell-builtin (:argv stg) (source-value src to-close))]
                     (if (and (map? v) (contains? v ::exit))
                       (recur (inc i) {:kind :value :value nil :exit (::exit v)})
                       (recur (inc i) {:kind :value :value v})))
            :clj (let [in-file (first (filter #(= 0 (first %)) (redirect-opens (:redirs stg))))
                       ;; Pipeline transducer fusion: when consecutive :clj stages
                       ;; carry :xf transducers (and optional terminal :sink) with
                       ;; no redirections and non-nil upstream input, compose them
                       ;; into a single pass without intermediate lazy seqs!
                       fuse-xfs (when (and (some? src) (not in-file) (empty? (:redirs stg)) (:xf stg))
                                  (loop [j i xfs []]
                                    (if (< j n)
                                      (let [s (nth plan j)]
                                        (if (and (= :clj (:run s)) (empty? (:redirs s)) (:xf s))
                                          (recur (inc j) (conj xfs (:xf s)))
                                          [j xfs]))
                                      [j xfs])))
                       [next-j xfs] (or fuse-xfs [i nil])
                       sink-stg (when (and xfs (< next-j n))
                                  (let [s (nth plan next-j)]
                                    (when (and (= :clj (:run s)) (empty? (:redirs s)) (:sink s)) s)))
                       can-fuse? (and xfs (or sink-stg (> (count xfs) 1)))]
                   (if can-fuse?
                     (let [in (source-value src to-close)
                           comp-xf (apply comp xfs)]
                       (if (map? in)
                         ;; Single map input (e.g. (sys) | select :host): fall back to normal stage fn.
                         (let [cell (volatile! in)
                               v ((:f stg) cell)]
                           (recur (inc i) {:kind :value :value v}))
                         (if sink-stg
                           (recur (inc next-j) {:kind :value :value ((:sink sink-stg) comp-xf in)})
                           (recur next-j {:kind :value :value (sequence comp-xf in)}))))
                     (let [;; The input goes into a cell, never a local (take-input!).
                           cell (volatile! nil)
                           _ (do (vreset! cell (if in-file
                                                 (do (close-src! src) (file-lines (second in-file)))
                                                 (source-value src to-close))) nil)
                           v (if (and (nil? src) (contains? stg :form) (not in-file))
                               (eval-form (:form stg))
                               ((:f stg) cell))
                           outr (first (filter #(#{1} (first %)) (redirect-opens (:redirs stg))))]
                       (if outr
                         (do (value/write-value! v (FileOutputStream. ^String (second outr) (not= 0 (bit-and (nth outr 2) px/O_APPEND))))
                             (recur (inc i) {:kind :value :value nil}))
                         (recur (inc i) {:kind :value :value v})))))
            :ext (let [flat-ok? (and (ipc/flat-available?)
                                     (ipc/flat-capable-cmd? (:argv stg) (merge @st/env (:env stg))))
                       user-fds (into #{} (map :fd) (:redirs stg))
                       _ (when (and (= :fd (:kind src)) (:flat-fd src))
                           (try (px/close (:flat-fd src)) (catch Exception _ nil)))
                       [in-fd writer] (case (:kind src)
                                        :fd [(:fd src) nil]
                                        :value (let [[r w] (px/pipe)] [r [(:value src) w]])
                                        [nil nil])
                       data-memfd (when (and flat-ok? (not (user-fds 3)) (= :value (:kind src)) (some? (:value src)))
                                    (ipc/encode-memfd (:value src)))
                       capture? (or (not last?) (= mode :capture))
                       [out-r out-w] (when capture? (px/pipe))
                       next-clj? (and (not last?) (= :clj (:run (nth plan (inc i)))))
                       [flat-r flat-w] (when (and flat-ok? next-clj? (not (user-fds 4))) (px/pipe))
                       opens (redirect-opens (:redirs stg))
                       ipc-env (cond-> (or (:env stg) {})
                                 data-memfd (assoc "CLJSH_DATA_FD" "3")
                                 flat-w (assoc "CLJSH_OUT_FD" "4"))
                       close-from (cond flat-w 5 data-memfd 4 :else 3)
                       ;; Prevent dup2(data-memfd, 3) from clobbering flat-w when flat-w == 3.
                       flat-w-tmp (when (and data-memfd (= flat-w 3)) (px/dup-above flat-w 5))
                       flat-w-src (or flat-w-tmp flat-w)
                       pid (try
                             (px/spawn! (:argv stg)
                                        {:env (st/env-vector ipc-env)
                                         :pgid (or @pgid 0)
                                         :tty (when (and fg-tty (nil? @pgid)) fg-tty)
                                         :cwd @st/cwd
                                         :close-from close-from
                                         :dup2 (cond-> []
                                                 in-fd (conj [in-fd 0])
                                                 out-w (conj [out-w 1])
                                                 data-memfd (conj [data-memfd 3])
                                                 flat-w-src (conj [flat-w-src 4])
                                                 true (into (redirect-dups (:redirs stg))))
                                         :open opens})
                             (catch clojure.lang.ExceptionInfo e
                               (doseq [fd (remove nil? [in-fd out-r out-w data-memfd flat-r flat-w flat-w-tmp (second writer)])] (px/close fd))
                               (throw (ex-info (ex-message e) (assoc (ex-data e) :exit 127)))))]
                   (when (nil? @pgid) (reset! pgid pid) (swap! st/current-pgids conj pid))
                   (swap! job #(-> % (update :pids conj pid) (assoc-in [:names pid] (str (fs/file-name (first (:argv stg)))))))
                   (when in-fd (px/close in-fd))
                   (when out-w (px/close out-w))
                   (when data-memfd (px/close data-memfd))
                   (when flat-w (px/close flat-w))
                   (when flat-w-tmp (px/close flat-w-tmp))
                   (when writer (writer-thread (first writer) (second writer)))
                   (recur (inc i) (when capture? (cond-> {:kind :fd :fd out-r} flat-r (assoc :flat-fd flat-r)))))))))))

(defn run-line
  "Runs a parsed command line. emit is called with each value a pipeline
  produces (the printer); returns the last exit code."
  [ast {:keys [mode emit src] :or {mode :interactive}}]
  (loop [[item & more] (:items ast) prev-exit 0 skip nil]
    (if (nil? item)
      prev-exit
      (let [{:keys [pipeline then]} item
            run? (case skip :and (zero? prev-exit) :or (not (zero? prev-exit)) true)
            exit (if-not run?
                   prev-exit
                   (let [{:keys [exit value cleanup]} (run-pipeline pipeline {:mode mode :bg? (= then :bg) :cmd src})]
                     (try
                       (when (and emit (some? value)) (emit value))
                       exit
                       (finally (when cleanup (cleanup))))))]
        (reset! st/last-exit exit)
        (recur more exit (when (#{:and :or} then) then))))))

(defn capture
  "Runs command line string s and returns its stdout as a string (or the
  printed value of a trailing Clojure stage). Throws on a non-zero exit."
  [s]
  (let [ast (parse/parse s)
        pipes (map :pipeline (:items ast))
        results (doall (map #(run-pipeline % {:mode :capture :cmd s}) pipes))
        r (last results)]
    (when (and r (not (zero? (:exit r))))
      (throw (ex-info (str s ": exited with " (:exit r)) {:cmd s :exit (:exit r)})))
    (try (or (:out r) (value/value->string (:value r)))
         (finally (when-let [c (:cleanup r)] (c))))))

;; ------------------------------------------------------------ shell built-ins

(defonce ^:private exit-warned (atom false))

(defn may-exit?
  "Whether an interactive shell may exit now. With jobs left it warns once,
  as fish does, and the next exit or Ctrl+D ends them (hangup-jobs!)."
  []
  (doseq [l (reap-jobs!)] (binding [*out* *err*] (println l)))
  (if (or (nil? @st/tty) (empty? @st/jobs) @exit-warned)
    true
    (do (reset! exit-warned true)
        (binding [*out* *err*]
          (println (str "cljsh: " (count @st/jobs) " job" (when (> (count @st/jobs) 1) "s")
                        " still running or stopped; exit again to end them")))
        false)))

(defn hangup-jobs!
  "Sends SIGHUP, then SIGCONT so a stopped job sees it, to every job's
  process group, as a terminal hangup would."
  []
  (doseq [[_ j] @st/jobs :let [g (:pgid j)] :when (pos-int? g)]
    (px/kill (- g) 1)
    (px/kill (- g) px/SIGCONT))
  (reset! st/jobs (sorted-map)))

(defn hangup-all!
  "The pane closed or SIGTERM came (verify/quint/jobs.qnt, hangup): hang up
  every job and the line that is running, so none outlives the shell."
  []
  (hangup-jobs!)
  (doseq [g @st/current-pgids :when (pos-int? g)]
    (px/kill (- g) 1)
    (px/kill (- g) px/SIGCONT)))

(defn- set-cwd!
  "Makes target the shell's folder; nil."
  [target]
  (swap! st/env assoc "OLDPWD" @st/cwd "PWD" target)
  (reset! st/cwd target)
  (px/chdir target)
  nil)

(defn cd!
  "cd: to target (a path as typed), remembered in the folder history and,
  when zoxide is installed, in zoxide's database for z."
  [cmd target]
  (let [target (st/resolve-path target)]
    (when-not (fs/directory? target) (throw (ex-info (str cmd ": no such directory: " target) {:exit 1})))
    (when (not= target @st/cwd)
      (swap! st/dirs #(dissoc (dirs/visit (assoc % :cwd @st/cwd) target) :cwd))
      (when (which "zoxide")
        (future (try (p/sh {:dir target} "zoxide" "add" "--" target) (catch Exception _ nil)))))
    (set-cwd! target)))

(defn- walk-dirs!
  "prevd and nextd: one folder back or forward in the folder history."
  [cmd f]
  (if-let [d (f (assoc @st/dirs :cwd @st/cwd))]
    (do (reset! st/dirs (dissoc d :cwd)) (set-cwd! (:cwd d)))
    (throw (ex-info (str cmd ": no folder " (if (= cmd "prevd") "back" "forward")) {:exit 1}))))

(defn run-shell-builtin [[cmd & args] _in]
  (case cmd
    "cd" (cd! "cd" (case (first args) nil (st/home) "-" (get @st/env "OLDPWD" @st/cwd) (first args)))
    "prevd" (walk-dirs! cmd dirs/prev)
    "nextd" (walk-dirs! cmd dirs/next)
    "dirh" (let [{:keys [back fwd]} @st/dirs]
             (concat (for [d back] {:dir d :where :back}) [{:dir @st/cwd :where :here}]
                     (for [d (rseq (vec fwd))] {:dir d :where :forward})))
    "z" (if (empty? args)
          (cd! "z" (st/home))
          (let [_ (when-not (which "zoxide") (throw (ex-info "z: needs zoxide on PATH" {:exit 127})))
                r (apply p/sh {:dir @st/cwd} "zoxide" "query" "--exclude" @st/cwd "--" args)]
            (if (and (zero? (:exit r)) (seq (str/trim (:out r))))
              (cd! "z" (str/trim (:out r)))
              (throw (ex-info (str "z: no match for " (str/join " " args)) {:exit 1})))))
    "pwd" @st/cwd
    "exit" (if (may-exit?)
             (throw (ex-info "exit" {:cljsh/exit (or (some-> (first args) parse-long) @st/last-exit)}))
             {::exit 1})
    "jobs" (do (doseq [l (reap-jobs!)] (binding [*out* *err*] (println l)))
               (seq (for [[_ j] @st/jobs] {:job (:id j) :state (:state j) :kind (:kind j :process) :pgid (:pgid j) :command (:cmd j)})))
    "fg" (let [r (fg! args)]
           (cond (not (map? r)) {::exit r}
                 (zero? (:exit r)) (:value r)
                 :else {::exit (:exit r)}))
    "bg" (do (bg! args) nil)
    "export" (do (doseq [a args :let [[k v] (str/split a #"=" 2)]]
                   (swap! st/env assoc k (or v (get @st/env k ""))))
                 (when (some #(= "PATH" (first (str/split % #"="))) args) (clear-path-cache!))
                 nil)
    "unset" (do (swap! st/env #(apply dissoc % args)) nil)
    "alias" (if (empty? args)
              (seq (for [[k v] (sort @st/aliases)] {:alias k :expands-to v}))
              (let [[k v] (str/split (str/join " " args) #"=" 2)] (swap! st/aliases assoc k v) nil))
    "source" (do (load-file (st/resolve-path (first args))) nil)
    "history" ((requiring-resolve 'cljsh.repl/history-table))
    "nrepl" ((requiring-resolve 'cljsh.repl/start-nrepl!) (some-> (first args) parse-long))
    ;; .. and ...: up one folder per dot after the first.
    (cd! cmd (dirs/dots cmd))))
