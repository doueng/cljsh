(ns cljsh.upgrades-test
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.string :as str]
            [babashka.fs :as fs]
            [cljsh.complete :as complete]
            [cljsh.exec :as exec]
            [cljsh.explore :as explore]
            [cljsh.highlight :as highlight]
            [cljsh.history :as history]
            [cljsh.ipc :as ipc]
            [cljsh.parse :as parse]
            [cljsh.preview :as preview]
            [cljsh.run :as run]
            [cljsh.state :as st]
            [cljsh.std :as std])
  (:import [java.time Instant]))

(defn- ensure-user-api! []
  (when-not (fs/directory? @st/cwd)
    (reset! st/cwd (System/getProperty "user.dir")))
  (binding [*ns* (create-ns 'user)]
    (refer-clojure)
    (require '[cljsh.api :refer :all])))

(defn- run-val [cmd]
  (ensure-user-api!)
  (let [res (exec/run-pipeline (get-in (parse/parse cmd) [:items 0 :pipeline])
                               {:mode :capture :cmd cmd})]
    (try (if (seq? (:value res)) (vec (:value res)) (:value res))
         (finally (when-let [c (:cleanup res)] (c))))))

(deftest where-context-sensitive-operators
  (testing "where parses >, >=, <, <= as comparison ops instead of redirections"
    (let [ast (parse/parse "ls | where :size > 10kb")]
      (is (= 2 (count (get-in ast [:items 0 :pipeline :stages]))))
      (is (empty? (get-in ast [:items 0 :pipeline :stages 1 :redirs]))))
    (let [ast (parse/parse "ls | where :size >= 10kb")]
      (is (= [[{:lit "where"}] [{:lit ":size"}] [{:lit ">="}] [{:lit "10kb"}]]
             (get-in ast [:items 0 :pipeline :stages 1 :words]))))
    (let [ast (parse/parse "ls | where :size < 1mb > out.txt")]
      (is (= 1 (count (get-in ast [:items 0 :pipeline :stages 1 :redirs]))))
      (is (= :> (get-in ast [:items 0 :pipeline :stages 1 :redirs 0 :op])))))
  (testing "end-to-end execution of where :size >= and <"
    (is (= [{:n "b" :size 2000} {:n "c" :size 3000}]
           (run-val "[{:n \"a\" :size 500} {:n \"b\" :size 2000} {:n \"c\" :size 3000}] | where :size >= 2kb")))
    (is (= [{:n "a" :size 500}]
           (run-val "[{:n \"a\" :size 500} {:n \"b\" :size 2000}] | where :size < 1kb")))))

(deftest placeholder-and-predicate-shorthand
  (testing "_ placeholder uses as-> semantics, absent _ uses ->>"
    (is (= "hello world!" (run-val "(str \"world\") | (str \"hello \" _ \"!\")")))
    (is (= [2 4 6] (run-val "[1 2 3] | (mapv #(* 2 %) _)")))
    (is (= [2 4 6] (run-val "[1 2 3] | (map #(* 2 %))"))))
  (testing "? predicate shorthand with keywords, units, and multiple clauses"
    (is (= [{:name "big.clj" :type :file :size 20000}]
           (run-val "[{:name \"small.clj\" :type :file :size 500} {:name \"dir\" :type :dir :size 30000} {:name \"big.clj\" :type :file :size 20000}] | ? (> :size 10kb) (= :type :file)")))))

(deftest dotted-paths-durations-top-and-fusion
  (testing "dotted nested keyword paths"
    (let [rows [{:id 1 :meta {:size 100 :tag :a}}
                {:id 2 :meta {:size 500 :tag :b}}
                {:id 3 :meta {:size 300 :tag :a}}]]
      (is (= [500] (map :meta.size (std/select :meta.size (std/where :meta.size > 400 rows)))))
      (is (= 900 (std/sum :meta.size rows)))
      (is (= [2 3] (map :id (std/top 2 :meta.size rows))))
      (is (= [100 500 300] (run-val "[{:meta {:size 100}} {:meta {:size 500}} {:meta {:size 300}}] | :meta.size")))))
  (testing "duration literals and ago"
    (let [now (Instant/now)
          recent (.minusSeconds now 10)
          old (.minusSeconds now 7200)
          rows [{:name "new" :modified recent} {:name "old" :modified old}]]
      (is (= 300000 (std/parse-duration-ms "5m")))
      (is (instance? Instant (std/ago "10m")))
      (is (= ["new"] (map :name (std/where :modified > "5m" rows))))))
  (testing "O(N log k) top and single-pass stats"
    (let [rows (for [i (range 1000)] {:i i :v (mod (* i 7919) 10000)})]
      (is (= (take 5 (std/sort-desc :v rows)) (std/top 5 :v rows)))
      (let [s (std/stats :v [{:v 10} {:v 20} {:v 30}])]
        (is (= {:count 3 :sum 60 :mean 20.0 :min 10 :median 20 :max 30} s)))))
  (testing "pipeline transducer fusion produces exact same results"
    (is (= 500
           (run-val "[{:n \"a\" :size 100} {:n \"b\" :size 200} {:n \"c\" :size 300}] | where :size > 150 | rename :size :bytes | sum :bytes")))
    (is (= 2
           (run-val "[{:n \"a\" :size 100} {:n \"b\" :size 200} {:n \"c\" :size 300}] | where :size > 150 | length")))
    (is (= [{:n "c" :size 300}]
           (run-val "[{:n \"a\" :size 100} {:n \"b\" :size 200} {:n \"c\" :size 300}] | where :size > 150 | top 1 :size")))
    (is (= [{:value :file :count 2} {:value :dir :count 1}]
           (run-val "[{:t :file} {:t :dir} {:t :file}] | compact :t | count-by :t")))))

(deftest algebraic-schema-propagator-and-escaped-quotes
  (testing "escaped quotes inside strings don't confuse top-level-pipes"
    (is (= [16] (complete/top-level-pipes "echo \"a \\\" | b\" | wc" 20))))
  (testing "schema propagation through select, reject, rename, insert, count-by, open"
    (is (= [:name :size] (complete/input-keys "ls | select :name :size | where :" 33)))
    (is (= [:file :size] (complete/input-keys "ls | select :name :size | rename :name :file | where :" 54)))
    (is (= [:file :size :kb] (complete/input-keys "ls | select :name :size | rename :name :file | insert :kb #(quot (:size %) 1024) | where :" 90)))
    (is (= [:size] (complete/input-keys "ls | select :name :size | reject :name | where :" 48)))
    (is (= [:value :count] (complete/input-keys "ls | count-by :type | sort-desc :" 33)))
    (let [d (str (fs/create-temp-dir))]
      (try
        (spit (str d "/sample.csv") "host,cpu_pct,mem_mb\na,12,512\n")
        (spit (str d "/sample.json") "[{\"user\":\"alice\",\"score\":99}]")
        (let [s1 (str "open " d "/sample.csv | where :")
              s2 (str "open " d "/sample.json | where :")]
          (is (= [:host :cpu_pct :mem_mb] (complete/input-keys s1 (count s1))))
          (is (= [:user :score] (complete/input-keys s2 (count s2)))))
        (finally (fs/delete-tree d))))))

(deftest syntax-highlighter-and-schema-hint
  (let [sp (highlight/spans "ls | where :size > 10kb" 0)]
    (is (seq sp))
    (is (some (fn [[s e _]] (and (= s 0) (= e 2))) sp)))
  (let [bad (highlight/spans "definitely_not_a_cmd_xyz" 0)]
    (is (some (fn [[_ _ sgr]] (= "\u001b[31;4m" sgr)) bad)))
  (let [hint (highlight/schema-hint "ls | select :name :size | where :" 33)]
    (is (and hint (str/includes? hint ":name") (str/includes? hint ":size")))))

(deftest tui-explorer-state-machine
  (let [data [{:name "alpha" :size 100 :meta {:owner "alice"}}
              {:name "beta" :size 500 :meta {:owner "bob"}}
              {:name "gamma" :size 250 :meta {:owner "carol"}}]
        s0 (explore/init-state data "*1")
        ;; Move down to row 1 (beta), right to col 1 (:size)
        s1 (-> s0 (explore/step-key "j" 10) (explore/step-key "l" 10))]
    (is (= "(-> *1 (nth 1) :size)" (explore/access-path s1)))
    ;; Sort desc on :size -> row 0 is beta (orig-idx 1)
    (let [s2 (explore/step-key s1 "s" 10)]
      (is (= "(-> *1 (nth 1) :size)" (explore/access-path s2))))
    ;; Drill into :meta on row 1 (col 2)
    (let [s3 (-> s0 (explore/step-key "j" 10) (explore/step-key "l" 10) (explore/step-key "l" 10)
                 (explore/step-key :enter 10))
          yanked (:done (explore/step-key s3 "y" 10))]
      (is (= [:yank "(-> *1 (nth 1) :meta :owner)"] yanked))
      ;; Go back up twice
      (is (= 1 (count (:stack (-> s3 (explore/step-key "u" 10) (explore/step-key :backspace 10)))))))
    ;; Filter "/"
    (let [s4 (-> s0 (explore/step-key "/" 10) (explore/step-key "g" 10) (explore/step-key "a" 10)
                 (explore/step-key :enter 10))]
      (is (= "(-> *1 (nth 2) :name)" (explore/access-path s4))))
    ;; Render produces ANSI frame
    (is (str/includes? (explore/render-frame s0 80 20) "alpha"))))

(deftest sqlite-history-and-output-ring
  (let [d (str (fs/create-temp-dir))
        old-env @st/env]
    (try
      (swap! st/env assoc "XDG_DATA_HOME" d)
      (history/reset-cache!)
      (history/record! "ls -la /tmp" {:cwd "/tmp" :exit 0 :duration-ms 12})
      (history/record! "ps | top 5 :mem" {:cwd "/var/tmp" :exit 0 :duration-ms 25})
      (is (some #{"ls -la /tmp"} (history/search "ls" "/tmp")))
      (let [rows (history/rich-entries)]
        (is (>= (count rows) 2))
        (is (some #(= "ps | top 5 :mem" (:command %)) rows)))
      (finally
        (reset! st/env old-env)
        (history/reset-cache!)
        (fs/delete-tree d))))
  ;; Output ring buffer *1..*10
  (let [u (the-ns 'user)]
    (doseq [s '[*1 *2 *3 *4 *5 *6 *7 *8 *9 *10]] (intern u s nil))
    (doseq [i (range 1 12)] (run/print-value i false))
    (is (= 11 @(ns-resolve u '*1)))
    (is (= 2 @(ns-resolve u '*10)))))

(deftest live-preview-safety-and-output
  (ensure-user-api!)
  (is (preview/safe-pipeline? (parse/parse "ls | where :size > 0 | select :name :size")))
  (is (not (preview/safe-pipeline? (parse/parse "rm -rf /tmp/x"))))
  (is (not (preview/safe-pipeline? (parse/parse "ls | cat > /tmp/x"))))
  (is (not (preview/safe-pipeline? (parse/parse "ls $(echo evil)"))))
  (is (not (preview/safe-pipeline? (parse/parse "ls | where #(do true)"))))
  (is (not (preview/safe-pipeline? (parse/parse "open /dev/zero"))))
  (let [lines (preview/preview-lines "ls | select :name :type" 80 500)]
    (is (seq lines))
    (is (str/includes? (first lines) "preview"))))

(deftest review-regression-fixes
  (testing "? preserves quoted strings and handles nested comparisons"
    (is (= [{:name "5m"}]
           (run-val "[{:name \"5m\"} {:name \"other\"}] | ? (= :name \"5m\")")))
    (is (= [{:a 5 :b 2}]
           (run-val "[{:a 5 :b 2} {:a 1 :b 2}] | ? (> :a (if (> :b 1) 3 0))"))))
  (testing "unit literal rewrite preserves BigDecimal M literals"
    (is (= 10M (run-val "(+ 10M 0)"))))
  (testing "highlighter does not treat Clojure quote ' as a string delimiter"
    (let [sp (highlight/spans "(list 'a (inc 1))" -1)]
      (is (some (fn [[s e sgr]] (and (= s 9) (= e 10) (= sgr "\u001b[35m"))) sp)))
    (let [sp (highlight/spans "(list 'a (inc 1))" 15)]
      (is (some (fn [[s e sgr]] (and (= s 9) (= e 10) (= sgr "\u001b[1;7m"))) sp))))
  (testing "explore access-path handles string map keys"
    (let [s0 (explore/init-state [{"foo bar" 42}] "*1")]
      (is (= "(-> *1 (nth 0) (get \"foo bar\"))" (explore/access-path s0))))
    (let [s0 (explore/init-state {"foo" 1} "*1")]
      (is (= "(get-in *1 [\"foo\"])" (explore/access-path s0))))))

(deftest zero-copy-flat-ipc
  (when (ipc/flat-available?)
    (let [payload [{:id 1 :name "alpha" :tags [:a :b]} {:id 2 :name "beta" :tags [:c]}]
          fd (ipc/encode-memfd payload)]
      (is (integer? fd))
      (is (= payload (ipc/read-fd fd))))
    ;; End-to-end zero-copy IPC across a child fastbb process via CLJSH_DATA_FD & CLJSH_OUT_FD
    (let [fbb (or (System/getenv "FASTBB_BIN")
                  (let [bb-path (some-> (fs/which "bb") str)]
                    (when (and bb-path (find-ns 'fastbb.flat)) bb-path)))]
      (when (and fbb (fs/exists? fbb))
        (let [cmd (str "[{:x 10} {:x 20} {:x 30}] | " fbb
                       " -e '(let [in (fastbb.flat/read-fd (parse-long (System/getenv \"CLJSH_DATA_FD\")))] (fastbb.flat/write-fd (parse-long (System/getenv \"CLJSH_OUT_FD\")) (mapv #(update % :x inc) in)) nil)'"
                       " | sum :x")]
          (is (= 63 (run-val cmd))))
        ;; Large stdout (>64 KB) from a flat-capable child that ignores CLJSH_OUT_FD must not deadlock
        (let [big-cmd (str fbb " -e '(dotimes [i 3000] (println (str \"line-\" i \"-\" (apply str (repeat 30 \"x\")))))' | count")]
          (is (= 3000 (run-val big-cmd))))))))
