(ns jobs-mbt
  "Model-based test of job control: random traces of verify/quint/jobs.qnt
  (module jobs) replayed on the real cljsh.exec (run-line, foreground!, fg!,
  bg!, reap-jobs!) with real sleep processes. It must run on a terminal of
  its own, so ./check.sh starts it in bench/pty.py; it acts as the terminal
  too, sending Ctrl+C and Ctrl+Z as the kernel would, SIGINT and SIGTSTP to
  the terminal's foreground group. After each step it compares what the
  shell can see: who owns the terminal (tcgetpgrp), the job table after a
  prompt, the exit code of a foreground job, and the jobs reported finished.
  Writes {:traces :steps :divergences} to $JOBS_MBT_OUT.

  bb -cp src:test test/jobs_mbt.clj (on a terminal)"
  (:require [clojure.string :as str]
            [cljsh.exec :as exec]
            [cljsh.parse :as parse]
            [cljsh.posix :as px]
            [cljsh.quint-traces :as q]
            [cljsh.state :as st]))

(def budget {:seeds [1 2] :traces 15 :max-steps 24 :hangup-traces 8})

(defn setup!
  "The shell's own setup (cljsh.main/interactive!): lead a process group,
  own the terminal, ignore the stop signals. SIGINT is ignored too: at a
  prompt JLine handles it, and the shell must survive it."
  []
  (doseq [s [px/SIGTSTP px/SIGTTOU px/SIGTTIN px/SIGQUIT px/SIGINT]] (px/ignore-signal! s))
  (px/setpgid 0 0)
  (reset! st/shell-pgid (px/getpgrp))
  (px/tcsetpgrp 0 @st/shell-pgid)
  (reset! st/tty 0))

(defn owner [] (px/tcgetpgrp 0))

(defn proc-state
  "The kernel's state letter for pid (R, S, T, Z), or gone."
  [pid]
  ;; nio: slurp and readers fail on /proc files in bb (Invalid argument).
  (try (let [s (String. (java.nio.file.Files/readAllBytes (java.nio.file.Paths/get (str "/proc/" pid "/stat") (into-array String []))))]
         (subs s (+ 2 (str/last-index-of s ")")) (+ 3 (str/last-index-of s ")"))))
       (catch Exception _ "gone")))

(defn wait-until [pred ms]
  (loop [n 0] (cond (pred) true (> n ms) false :else (do (Thread/sleep 2) (recur (+ n 2))))))

(defn real-id
  "The real job id of a model job's group, or :clj for the Clojure job."
  [pgid]
  (some (fn [[id j]] (when (if (= :clj pgid) (= :clj (:kind j)) (= pgid (:pgid j))) id)) @st/jobs))

;; The model's Clojure job (Threads in jobs.qnt) waits on this gate: a
;; foreground Clojure line, or the same form with a trailing &.
(def clj-form "(deref user/cljsh-gate)")
(def threads #{3})                                ; Threads in module jobs
(defn- new-gate! [] (intern (create-ns 'user) 'cljsh-gate (promise)))
(defn- open-gate! [] (some-> (resolve 'user/cljsh-gate) deref (deliver :ok)))

(defn table-view
  "Each model job's place in the real table: :running, :stopped or :absent."
  [pg]
  (into (sorted-map) (for [[j g] pg] [j (if-let [id (real-id g)] (get-in @st/jobs [id :state]) :absent)])))

(defn model-table [s]
  (into (sorted-map) (for [[j started?] (:job s) :when (not= started? :Unused)]
                       [j (if (get (:inTable s) j) (if (= :Stopped (get (:job s) j)) :stopped :running) :absent)])))

(defn- fg-wait [r]
  ;; The foreground job's group, once the shell has handed it the terminal.
  (wait-until #(not= (owner) @st/shell-pgid) 2000)
  (owner))

(defn- clj-job [] (some (fn [[_ j]] (when (= :clj (:kind j)) j)) @st/jobs))

(defn step!
  "Performs the model's action on the real shell; returns the new driver state."
  [{:keys [pg fut] :as d} {:keys [action picks]} s]
  (let [j (:j picks)
        g (get pg j)
        thread? (contains? threads j)]
    (cond
      (and thread? (= action "launchFg"))
      ;; A Clojure line in the foreground, on a worker thread as cljsh.repl
      ;; runs it: Ctrl+C interrupts the thread (130).
      (do (new-gate!)
          (let [f (future (swap! st/current-threads conj (Thread/currentThread))
                          (try ((requiring-resolve 'cljsh.run/eval-line) clj-form (fn [_]))
                               (catch Throwable e
                                 (if (some #(instance? InterruptedException %) (take-while some? (iterate ex-cause e)))
                                   130
                                   (throw e)))
                               (finally (reset! st/current-threads #{}))))]
            (wait-until #(seq @st/current-threads) 1000)
            (assoc d :fut f :pg (assoc pg j :clj))))
      (and thread? (= action "launchBg"))
      (do (new-gate!)
          (binding [*err* (java.io.StringWriter.)]
            (exec/run-line (parse/parse (str clj-form " &")) {:mode :interactive :src (str clj-form " &")}))
          (assoc d :pg (assoc pg j :clj)))
      (and thread? (= action "jobEnds"))
      (do (open-gate!)
          (if-let [jb (clj-job)]
            (wait-until #(realized? (:future jb)) 1000)
            (when fut (wait-until #(realized? fut) 1000)))
          d)
      (= action "ctrlCThread")
      (do (exec/interrupt!)
          (if-let [jb (clj-job)]
            (wait-until #(realized? (:future jb)) 1000)
            (when fut (wait-until #(realized? fut) 1000)))
          d)
      (and thread? (= action "fgCmd"))
      (let [jb (clj-job)
            f (future (binding [*err* (java.io.StringWriter.)] (exec/fg! [(str (:id jb))])))]
        (when-not (realized? (:future jb))
          (wait-until #(seq @st/current-threads) 1000))
        (assoc d :fut f))
      :else
     (case action
      "launchFg" (let [f (future (exec/run-line (parse/parse "sleep 300") {:mode :interactive :src "sleep 300"}))
                       g (fg-wait f)]
                   ;; The child takes the terminal as it starts (posix_spawn), a
                   ;; moment before the shell records its group: wait for both.
                   (wait-until #(contains? @st/current-pgids g) 1000)
                   (assoc d :fut f :pg (assoc pg j g)))
       "launchBg" (let [before (set (map :pgid (vals @st/jobs)))]
                    (binding [*err* (java.io.StringWriter.)]
                      (exec/run-line (parse/parse "sleep 300 &") {:mode :interactive :src "sleep 300 &"}))
                    ;; As cljsh.repl does after each line.
                    (reset! st/current-pgids #{})
                    (assoc d :pg (assoc pg j (first (remove #(or (nil? %) (contains? before %)) (map :pgid (vals @st/jobs)))))))
       "ctrlC" (do (px/kill (- (owner)) px/SIGINT) d)
       ;; The terminal's own group gets the signal, as the kernel sends it: here the shell's.
       "promptKey" (do (px/kill (- (owner)) (:sig picks)) d)
       "ctrlZ" (do (when (not= (owner) @st/shell-pgid)
                     (let [o (owner)] (px/kill (- o) px/SIGTSTP) (wait-until #(= "T" (proc-state o)) 1000)))
                   d)
       "jobEnds" (do (px/kill (- g) px/SIGTERM) (wait-until #(#{"Z" "gone"} (proc-state g)) 1000) d)
       "stopBg" (do (px/kill (- g) px/SIGSTOP) (wait-until #(= "T" (proc-state g)) 1000) d)
       "fgReturns" (let [code (deref fut 5000 :timeout)
                         _ (reset! st/current-pgids #{})]
                     (assoc d :fut nil :exit (if (map? code) (:exit code) code)))
       "reap" (let [ids (into {} (for [[id jb] @st/jobs] [id (if (= :clj (:kind jb)) :clj (:pgid jb))]))
                    lines (exec/reap-jobs!)
                    done (for [l lines :let [[_ id state] (re-find #"^\[(\d+)\] (\w+)" l)] :when (= state "done")]
                           (get ids (parse-long id)))]
                (update d :done into done))
       "fgCmd" (let [id (real-id g)
                     f (future (binding [*err* (java.io.StringWriter.)] (exec/fg! [(str id)])))]
                 ;; fg! hands over the terminal, then sends SIGCONT: wait for both,
                 ;; or a Ctrl+Z sent between them is undone by the SIGCONT.
                 (when-not (or (not (number? g)) (#{"Z" "gone"} (proc-state g)))
                   (wait-until #(and (= g (owner)) (not= "T" (proc-state g))) 2000))
                 (assoc d :fut f))
       "bgCmd" (do (binding [*err* (java.io.StringWriter.)] (exec/bg! [(str (real-id g))])) d)
       ;; What the exit hook in cljsh.main runs on SIGHUP or SIGTERM.
       "hangup" (do (exec/hangup-all!)
                    (doseq [[_ g] pg :when (number? g)] (wait-until #(#{"Z" "gone"} (proc-state g)) 2000))
                    d)
       "ended" d))))

(defn check
  "What differs between model state s and the real shell after action, or nil."
  [d s action]
  (let [o (owner)
        want-owner (if (zero? (:tty s)) @st/shell-pgid (get (:pg d) (:tty s)))
        synced? (#{"launchFg" "launchBg" "fgReturns" "reap" "bgCmd" "fgCmd"} action)
        fg-alive? (or (zero? (:tty s)) (not (#{"Z" "gone"} (proc-state want-owner))))
        problems (cond-> []
                   (and synced? fg-alive? (not= o want-owner)) (conj [:owner {:quint want-owner :real o}])
                   (and (= action "fgReturns") (not= (:exit d) (:lastExit s))) (conj [:exit {:quint (:lastExit s) :real (:exit d)}])
                   (and (:drawn s) (= action "reap") (not= (model-table s) (table-view (:pg d))))
                   (conj [:table {:quint (model-table s) :real (table-view (:pg d))}])
                   (and (= action "reap")
                        (not= (into (sorted-map) (for [[j n] (:reports s) :when (pos? n)] [j n]))
                              (into (sorted-map) (for [[j g] (:pg d) :let [n (+ (count (filter #{g} (:done d))) (get (:fg-done d) j 0))] :when (pos? n)] [j n]))))
                   (conj [:reports {:quint (:reports s) :real (frequencies (:done d)) :fg (:fg-done d)}])
                   (= action "hangup")
                   (into (for [[j g] (:pg d) :when (and (number? g) (= :Done (get (:job s) j)) (not (#{"Z" "gone"} (proc-state g))))]
                           [:outlived {:job j :state (proc-state g)}])))]
    (when (seq problems) problems)))

(defn cleanup! [d]
  (doseq [[_ g] (:pg d) :when (number? g)] (px/kill (- g) px/SIGKILL) (px/kill (- g) px/SIGCONT))
  (doseq [[_ g] (:pg d) :when (number? g)] (px/waitpid g 0))
  (open-gate!)
  (when-let [jb (clj-job)] (deref (:future jb) 2000 nil))
  (reset! st/current-threads #{})
  (when-let [f (:fut d)] (deref f 2000 nil))
  (px/tcsetpgrp 0 @st/shell-pgid)
  (reset! st/jobs (sorted-map)))

(defn replay-trace [trace]
  (loop [d {:pg {} :done [] :fg-done {}} [s & more] (rest trace) i 1]
    (if-not s
      (do (cleanup! d) nil)
      (let [prev-phase (:fgJob s)
            d (step! d s s)
            ;; a foreground job that finished counts as reported by its exit code
            d (if (and (= (:action s) "fgReturns") (not= 148 (:exit d)))
                (let [j (some (fn [[j g]] (when (and (= :Gone (get (:job s) j)) (not (contains? (:fg-done d) j))
                                                    (not (some #{g} (:done d)))) j))
                              (:pg d))]
                  (cond-> d j (update :fg-done assoc j 1)))
                d)
            p (check d s (:action s))]
        (if p
          (do (cleanup! d) {:step i :action (:action s) :picks (:picks s) :problems p
                            :path (vec (for [t (take i (rest trace))] (str (:action t) (some->> (:j (:picks t)) (str " ")))))})
          (recur d more (inc i)))))))

(defn -main []
  (println "JOBS-MBT START")
  (setup!)
  ;; As cljsh.repl preloads it: a Clojure line runs through cljsh.run.
  (require 'cljsh.run)
  (let [out (or (System/getenv "JOBS_MBT_OUT") "/dev/stdout")
        results (vec (for [seed (:seeds budget)
                           [main n] [["jobs" (:traces budget)] ["jobsHangup" (:hangup-traces budget)]]]
                       (let [ts (q/traces "verify/quint/jobs.qnt" main n :seed seed :max-steps (:max-steps budget))]
                         {:seed seed :traces (count ts) :steps (reduce + (map (comp dec count) ts))
                          :actions (into (sorted-map) (frequencies (keep :action (mapcat rest ts))))
                          :divergences (vec (keep-indexed (fn [i t] (some-> (replay-trace t) (assoc :trace i))) ts))})))]
    (spit out (pr-str {:traces (reduce + (map :traces results)) :steps (reduce + (map :steps results))
                       :actions (apply merge-with + (map :actions results))
                       :divergences (vec (mapcat :divergences results))}))
    (println "JOBS-MBT DONE")
    (shutdown-agents)
    (System/exit 0)))

(-main)
