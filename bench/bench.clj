#!/usr/bin/env bb
;; Benchmarks cljsh against fish and nu, and checks bench/budgets.edn.
;; bb bench/bench.clj [--quick] [--no-check]
;; Prompt and echo times come from bench/pty.py, which runs each shell in a
;; pseudo-terminal and answers terminal queries as Ghostty does.
(require '[babashka.process :as p]
         '[babashka.fs :as fs]
         '[cheshire.core :as json]
         '[clojure.edn :as edn]
         '[clojure.string :as str])

(def root (str (fs/parent (fs/parent (fs/absolutize *file*)))))
(def quick? (some #{"--quick"} *command-line-args*))
(def check? (not (some #{"--no-check"} *command-line-args*)))
(def cljsh (str "bb -cp " root "/src -m cljsh.main"))

(defn find-nu []
  (or (System/getenv "CLJSH_BENCH_NU")
      (some-> (p/sh "sh" "-c" "command -v nu") :out str/trim not-empty)
      (let [cache (str root "/bench/.nu-path")]
        (or (when (fs/exists? cache) (let [p (str/trim (slurp cache))] (when (fs/exists? p) p)))
            (let [r (p/sh "guix" "shell" "nushell" "--" "sh" "-c" "command -v nu")]
              (when (zero? (:exit r))
                (let [p (str/trim (:out r))] (spit cache p) p)))))))

(def nu (find-nu))

(defn hyperfine
  "Median ms of each command, by name."
  [cmds & {:keys [runs] :or {runs (if quick? 5 15)}}]
  (let [f (str (fs/create-temp-file {:suffix ".json"}))
        args (concat ["hyperfine" "-N" "-w" "2" "-r" (str runs) "--export-json" f]
                     (mapcat (fn [[n c]] ["-n" (name n) c]) cmds))
        r (apply p/sh args)]
    (when-not (zero? (:exit r)) (throw (ex-info "hyperfine failed" {:err (:err r)})))
    ;; hyperfine 2 exports every measurement; older versions a :median.
    (into {} (for [x (:results (json/parse-string (slurp f) true))]
               [(keyword (or (:name x) (:command x)))
                (* 1000 (or (:median x)
                            (let [vs (sort (map #(get-in % [:time_wall_clock :value]) (:measurements x)))]
                              (nth vs (quot (count vs) 2)))))]))))

(defn pty [mode marker cmd]
  (let [r (apply p/sh "python3" "-I" (str root "/bench/pty.py") mode marker "--" cmd)]
    (if (zero? (:exit r)) (json/parse-string (last (str/split-lines (:out r))) true)
        (throw (ex-info (str "pty " mode " failed") {:err (:err r)})))))

(defn median [xs] (let [s (vec (sort xs))] (s (quot (count s) 2))))

(defn prompt-ms
  "Median and 25th percentile of the time to the first prompt (mode
  \"prompt\": cljsh's instant prompt) or to the editor's own prompt (mode
  \"ready\"). Other work on the laptop (Workers, builds) lands on the
  efficiency cores and stretches the median by 10 to 20 ms."
  [mode marker cmd]
  (let [k (keyword (str mode "_ms"))
        xs (vec (sort (for [_ (range (if quick? 7 15))] (k (pty mode marker cmd)))))]
    {:median (xs (quot (count xs) 2)) :p25 (xs (quot (count xs) 4))}))

(def marker "\\u00a0  ")
(def store "/gnu/store")

(defn run []
  (let [cl (str/split cljsh #" ")
        start (hyperfine (cond-> {:cljsh (str cljsh " -c 'echo hi'") :fish "fish -c 'echo hi'"}
                           nu (assoc :nu (str nu " -c 'echo hi'"))))
        ls (hyperfine (cond-> {:cljsh (str cljsh " -c 'ls " store " | (filter #(> (:size %) 10240)) | (sort-by :size) | reverse | (count)'")
                               :fish (str "fish -c 'ls -l " store " | awk \"\\$5 > 10240\" | sort -k5 -n -r | count'")}
                        nu (assoc :nu (str nu " -c 'ls " store " | where size > 10kb | sort-by size | reverse | length'")))
                      :runs (if quick? 3 7))
        ps (hyperfine (cond-> {:cljsh (str cljsh " -c 'ps | (filter #(> (:mem %) 50000000)) | (sort-by :mem) | (count)'")
                               :fish "fish -c 'ps -eo rss= | awk \"\\$1 > 48828\" | sort -n | count'"}
                        nu (assoc :nu (str nu " -c 'ps | where mem > 50mb | sort-by mem | length'"))))
        pipe (hyperfine (cond-> {:cljsh (str cljsh " -c 'seq 1 3000000 | grep 7 | wc -l'")
                                 :fish "fish -c 'seq 1 3000000 | grep 7 | wc -l'"}
                          nu (assoc :nu (str nu " -c '^seq 1 3000000 | ^grep 7 | ^wc -l'"))))
        lines (hyperfine (cond-> {:cljsh (str cljsh " -c 'seq 1 1000000 | (count)'")
                                  :fish "fish -c 'seq 1 1000000 | count'"}
                           nu (assoc :nu (str nu " -c '^seq 1 1000000 | lines | length'"))
                           ;; The floor: bb alone counting the lines, the same GC.
                           true (assoc :bb "sh -c 'seq 1 1000000 | bb -e \"(count (line-seq (java.io.BufferedReader. *in*)))\"'")))
        wh (hyperfine (cond-> {:cljsh (str cljsh " -c 'ls " store " | where :size gt 10kb | sort-desc :size | length'")}
                        nu (assoc :nu (str nu " -c 'ls " store " | where size > 10kb | sort-by size -r | length'")))
                      :runs (if quick? 3 7))
        ;; The tree du walks: :bench-du-dir in local.edn, else this repo.
        tree (or (:bench-du-dir (try (edn/read-string (slurp (str root "/local.edn"))) (catch Exception _ nil))) root)
        du (hyperfine (cond-> {:cljsh (str cljsh " -c 'du " tree " | (map :size) | (reduce +)'")
                               :fish (str "fish -c 'du -sb " tree "'")}
                        nu (assoc :nu (str nu " -c 'du " tree " | get apparent'")))
                      :runs (if quick? 3 7))
        gst (hyperfine (cond-> {:cljsh (str cljsh " -c 'cd " root "; git-status | (count)'")
                                :fish (str "fish -c 'cd " root "; git status --porcelain | count; true'")}
                         nu (assoc :nu (str nu " -c 'cd " root "; git status --porcelain | lines | length'"))))
        ;; Interleaved, so cljsh and fish see the same load.
        [pc pf rc] (let [xs (vec (for [_ (range (if quick? 7 15))]
                                   [(:prompt_ms (pty "prompt" marker cl))
                                    (:prompt_ms (pty "prompt" marker ["fish"]))
                                    (:ready_ms (pty "ready" marker cl))]))
                         q (fn [i] (let [s (vec (sort (map #(nth % i) xs)))]
                                     {:median (s (quot (count s) 2)) :p25 (s (quot (count s) 4))}))]
                     [(q 0) (q 1) (q 2)])
        prompt {:cljsh (:median pc) :fish (:median pf)}
        prompt-p25 {:cljsh (:p25 pc) :fish (:p25 pf)}
        ;; fish draws its prompt with its editor ready, so its ready is its prompt.
        ready {:cljsh (:median rc) :fish (:median pf)}
        ready-p25 {:cljsh (:p25 rc) :fish (:p25 pf)}
        echo {:cljsh (:echo_ms_median (pty "echo" marker cl)) :fish (:echo_ms_median (pty "echo" marker ["fish"]))}
        reads (let [r (p/sh "bb" "-cp" (str root "/src") "-e" "(require 'cljsh.builtins) (doall (take 5 (cljsh.builtins/ps))) (print @cljsh.builtins/proc-reads)")]
                (parse-long (str/trim (:out r))))]
    {:date (str (java.time.LocalDate/now)) :nu (some-> nu fs/parent fs/parent str)
     :start-c start :ls-pipeline ls :ps-pipeline ps :program-pipe pipe :lines-into-clojure lines :du du :git-status gst :where-pipeline wh
     :prompt prompt :prompt-p25 prompt-p25 :ready ready :ready-p25 ready-p25 :echo echo :ps-take-5-reads reads}))

(defn fmt [x] (if (number? x) (format "%.1f" (double x)) (str x)))

(defn report [res]
  (println (format "%-22s %10s %10s %10s" "benchmark (median ms)" "cljsh" "fish" "nu"))
  (doseq [k [:prompt :prompt-p25 :ready :ready-p25 :echo :start-c :ls-pipeline :ps-pipeline :program-pipe :lines-into-clojure :du :git-status :where-pipeline]]
    (let [m (get res k)]
      (println (format "%-22s %10s %10s %10s" (name k) (fmt (:cljsh m)) (fmt (:fish m)) (fmt (get m :nu "-"))))))
  (println "lines-into-clojure, bare bb" (fmt (get-in res [:lines-into-clojure :bb])))
  (println "ps-take-5-reads" (:ps-take-5-reads res)))

(def fastbb? (some? (find-ns 'fastbb.impl)))

(defn budgets [res]
  (let [b (edn/read-string (slurp (str root "/bench/budgets.edn")))
        load (max 1.0 (/ (double (or (get-in res [:prompt-p25 :fish]) 0)) (:fish-prompt-p25-idle b)))
        checks [[:prompt-ms (get-in res [:prompt :cljsh]) (* load (:prompt-ms b))]
                [:ready-ms (get-in res [:ready-p25 :cljsh]) (* load (:ready-ms b))]
                [:echo-ms (get-in res [:echo :cljsh]) (:echo-ms b)]
                [:start-c-ms (get-in res [:start-c :cljsh]) (* load (:start-c-ms b))]
                [:ls-pipeline (get-in res [:ls-pipeline :cljsh]) (or (get-in res [:ls-pipeline :nu]) Double/MAX_VALUE)]
                [:ps-take-5-reads (:ps-take-5-reads res) (:ps-take-5-reads b)]]]
    (for [[k v limit] checks
          :let [ok (<= v limit) gap (when (and fastbb? (not ok)) (get-in b [:fastbb-gaps k]))]]
      (cond-> {:budget k :value v :limit limit :ok ok} gap (assoc :gap gap)))))

(let [res (run)
      bs (budgets res)]
  (report res)
  (println (format "load x%.2f (fish prompt p25 %.1f ms, %d when idle)"
                   (max 1.0 (/ (double (get-in res [:prompt-p25 :fish])) (:fish-prompt-p25-idle (edn/read-string (slurp (str root "/bench/budgets.edn"))))))
                   (double (get-in res [:prompt-p25 :fish])) (:fish-prompt-p25-idle (edn/read-string (slurp (str root "/bench/budgets.edn"))))))
  (spit (str root "/bench/results.edn") (with-out-str (clojure.pprint/pprint (assoc res :budgets bs))))
  (doseq [{:keys [budget value limit ok gap]} bs]
    (println (cond ok "ok  " gap "gap " :else "FAIL") (name budget) (fmt value) "<=" (fmt limit) (if gap (str "(fastbb: " gap ")") "")))
  (when (and check? (not-every? #(or (:ok %) (:gap %)) bs)) (System/exit 1)))
