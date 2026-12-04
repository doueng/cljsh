(ns cljsh.upgrades-property-test
  "Property-based tests covering transducer fusion equivalence, live preview
  safety, unit-literal and ? rewriting, syntax highlighter totality and
  delimiter matching, TUI explorer state machine / access-path round-trips,
  and SQLite history search."
  (:require [babashka.fs :as fs]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [cljsh.exec :as exec]
            [cljsh.explore :as explore]
            [cljsh.highlight :as highlight]
            [cljsh.history :as history]
            [cljsh.ipc :as ipc]
            [cljsh.parse :as parse]
            [cljsh.preview :as preview]
            [cljsh.state :as st]
            [cljsh.std :as std]))

(def budget {:seeds [1 2 3] :trials 40})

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

;; ---------------------------------------------------------------- 1. Transducer fusion equivalence

(def ^:private gen-row
  (gen/let [n (gen/elements ["alpha" "beta" "gamma" "delta" "eps"])
            size (gen/choose 0 5000)
            tag (gen/elements [:file :dir :link nil])
            score (gen/one-of [(gen/choose -100 100) (gen/return nil)])]
    {:name n :size size :tag tag :score score}))

(def ^:private gen-table
  (gen/vector gen-row 0 18))

(def ^:private gen-xform-stage
  (gen/one-of
   [(gen/let [op (gen/elements [">" ">=" "<" "<=" "=" "!="])
              v (gen/choose 0 4000)]
      {:cmd (str "where :size " op " " v)
       :fn (fn [rows] (vec (std/where :size (case op ">" > ">=" >= "<" < "<=" <= "=" = "!=" not=) v rows)))})
    (gen/let [v (gen/choose 0 4000)]
      {:cmd (str "? (> :size " v ")")
       :fn (fn [rows] (vec (filter #(> (:size %) v) rows)))})
    (gen/let [ks (gen/not-empty (gen/vector (gen/elements [:name :size :tag :score]) 1 4))]
      (let [ks (vec (distinct ks))]
        {:cmd (str "select " (str/join " " (map pr-str ks)))
         :fn (fn [rows] (vec (apply std/select (conj ks rows))))}))
    (gen/let [k (gen/elements [:tag :score])]
      {:cmd (str "reject " (pr-str k))
       :fn (fn [rows] (vec (std/reject k rows)))})
    (gen/return {:cmd "compact :tag"
                 :fn (fn [rows] (vec (std/compact :tag rows)))})
    (gen/return {:cmd "uniq-by :name"
                 :fn (fn [rows] (vec (std/uniq-by :name rows)))})
    (gen/return {:cmd "default :score 0"
                 :fn (fn [rows] (vec (std/default :score 0 rows)))})
    (gen/let [sub (gen/elements ["a" "e" "be" "zzz"])]
      {:cmd (str "find-text " sub)
       :fn (fn [rows] (vec (std/find-text sub rows)))})
    (gen/let [n (gen/choose 0 10)]
      {:cmd (str "take " n)
       :fn (fn [rows] (vec (take n rows)))})
    (gen/let [n (gen/choose 0 6)]
      {:cmd (str "drop " n)
       :fn (fn [rows] (vec (drop n rows)))})]))

(def ^:private gen-sink-stage
  (gen/one-of
   [(gen/return nil)
    (gen/return {:cmd "length" :fn count})
    (gen/return {:cmd "sum :size" :fn #(std/sum :size %)})
    (gen/return {:cmd "count-by :tag" :fn #(vec (std/count-by :tag %))})
    (gen/let [n (gen/choose 1 5)]
      {:cmd (str "top " n " :size")
       :fn #(vec (std/top n :size %))})]))

(deftest transducer-fusion-matches-reference
  (ensure-user-api!)
  (doseq [seed (:seeds budget)]
    (let [r (tc/quick-check
             (:trials budget)
             (prop/for-all [rows gen-table
                            stages (gen/vector gen-xform-stage 1 4)
                            sink gen-sink-stage]
               (let [cmd (str (pr-str rows) " | "
                              (str/join " | " (map :cmd (cond-> stages sink (conj sink)))))
                     got (run-val cmd)
                     want (let [mid (reduce (fn [acc s] ((:fn s) acc)) rows stages)]
                            (if sink ((:fn sink) mid) mid))]
                 (= want got)))
             :seed seed :max-size 25)]
      (is (:pass? r) (pr-str (select-keys r [:seed :shrunk])))))
  ;; Shadowing a cljsh.std var in user ns must prevent fusion from calling std's version
  (let [u (the-ns 'user)
        old (ns-resolve u 'length)]
    (try
      (intern u 'length (fn [rows] (+ 1000 (count rows))))
      (let [cmd "[{:size 10} {:size 20}] | where :size > 0 | length"
            res (exec/run-pipeline (get-in (parse/parse cmd) [:items 0 :pipeline])
                                   {:mode :capture :cmd cmd})]
        (is (= 1002 (:value res))))
      (finally
        (ns-unmap u 'length)
        (when old (binding [*ns* u] (refer 'cljsh.api :only '[length])))))))

;; ---------------------------------------------------------------- 2. Live preview safety

(def ^:private gen-unsafe-cmd
  (gen/one-of
   ;; Command substitutions in any stage
   [(gen/let [s (gen/elements ["ls" "ps" "df"])
              sub (gen/elements ["echo hi" "id" "pwd"])]
      (str s " $(" sub ")"))
    ;; Inline Clojure expressions anywhere
    (gen/let [s (gen/elements ["ls" "ps"])
              expr (gen/elements ["(+ 1 2)" "(println :x)" "#(do true)"])]
      (str s " | where " expr))
    ;; Redirections
    (gen/let [op (gen/elements [">" ">>" "2>" "&>"])]
      (str "ls " op " /tmp/cljsh-preview-never"))
    ;; Env assignment prefix
    (gen/return "FOO=bar ls")
    ;; Mutating alias command
    (gen/let [k (gen/elements ["x" "ls" "foo"])]
      (str "alias " k "=echo"))
    ;; Non-allowlisted commands or arbitrary code stages
    (gen/let [cmd (gen/elements ["rm -rf /tmp/x" "touch /tmp/x" "sh -c true"
                                 "ls | ? (> :size 0)"
                                 "ls | insert :k (constantly 1)"
                                 "ls | update-col :size inc"
                                 "ls | where :size evil-fn 5"
                                 "open /dev/zero"
                                 "open /dev/null"
                                 "ls && echo hi"
                                 "ls ; echo hi"])]
      cmd)]))

(deftest preview-never-accepts-unsafe-pipelines
  (ensure-user-api!)
  (doseq [seed (:seeds budget)]
    (let [r (tc/quick-check
             (:trials budget)
             (prop/for-all [line gen-unsafe-cmd]
               (not (preview/safe-pipeline? (parse/parse line))))
             :seed seed)]
      (is (:pass? r) (pr-str (select-keys r [:seed :shrunk])))))
  ;; Aliasing a safe source name must disqualify it from preview
  (let [old @st/aliases]
    (try
      (swap! st/aliases assoc "ls" "echo hijacked")
      (is (not (preview/safe-pipeline? (parse/parse "ls | select :name"))))
      (finally
        (reset! st/aliases old)))))

;; ---------------------------------------------------------------- 3. Unit-literal & ? rewriting

(def ^:private gen-unit-str
  (gen/let [n (gen/choose 1 999)
            u (gen/elements ["b" "kb" "mb" "gb" "kib" "mib" "ms" "s" "m" "h" "d" "w" "KB" "MiB" "M"])]
    (str n u)))

(deftest unit-literals-preserve-strings-comments-and-bigdecimals
  (ensure-user-api!)
  (doseq [seed (:seeds budget)]
    (let [r (tc/quick-check
             (:trials budget)
             (prop/for-all [u gen-unit-str
                            m-int (gen/choose 0 9999)]
               (let [rows [{:name u :n m-int} {:name "other" :n -1}]
                     ;; Quoted unit-like string inside ? must stay a string
                     got-q (run-val (str (pr-str rows) " | ? (= :name " (pr-str u) ")"))
                     ;; BigDecimal M literal must stay BigDecimal
                     got-m (run-val (str "(+ " m-int "M 0)"))
                     ;; Comment containing unit-like text must not break Clojure expr
                     got-c (run-val (str "(+ 1 ; " u "\n 2)"))]
                 (and (= [{:name u :n m-int}] got-q)
                      (instance? java.math.BigDecimal got-m)
                      (= (bigdec m-int) got-m)
                      (= 3 got-c))))
             :seed seed :max-size 20)]
      (is (:pass? r) (pr-str (select-keys r [:seed :shrunk]))))))

;; ---------------------------------------------------------------- 4. Highlighter totality & quotes

(def ^:private gen-balanced-clj
  (gen/recursive-gen
   (fn [inner]
     (gen/one-of
      [(gen/fmap #(str "(" (str/join " " %) ")") (gen/vector inner 1 4))
       (gen/fmap #(str "[" (str/join " " %) "]") (gen/vector inner 0 3))
       (gen/fmap #(str "'" %) inner)]))
   (gen/elements ["a" "inc" "1" "10kb" ":k" "\"a ' ( b\"" "'sym" "'foo/bar"])))

(def ^:private gen-any-line
  (gen/one-of
   [gen-balanced-clj
    (gen/fmap #(str/join " | " %)
              (gen/vector (gen/elements ["ls" "where :size > 10kb" "select :name"
                                         "echo \"hi \\\" there\"" "echo 'a ( b'"
                                         "echo $HOME" "unknown_cmd_xyz"])
                          1 4))
    gen/string-ascii]))

(deftest highlighter-spans-in-bounds-and-respects-clojure-quotes
  (doseq [seed (:seeds budget)]
    (let [r1 (tc/quick-check
              (:trials budget)
              (prop/for-all [line gen-any-line
                             cur (gen/choose -1 120)]
                (let [n (count line)
                      sp (highlight/spans line (min cur n))]
                  (and (vector? sp)
                       (every? (fn [[s e sgr]]
                                 (and (integer? s) (integer? e) (string? sgr)
                                      (<= 0 s) (< s e) (<= e n)))
                               sp))))
              :seed seed :max-size 20)]
      (is (:pass? r1) (pr-str (select-keys r1 [:seed :shrunk]))))
    (let [r2 (tc/quick-check
              (:trials budget)
              (prop/for-all [form (gen/fmap #(str "(list 'x " % ")") gen-balanced-clj)]
                (let [sp (highlight/spans form -1)]
                  ;; Balanced Clojure forms containing 'quote must never flag unmatched delims
                  (not (some (fn [[_ _ sgr]] (= "\u001b[31;4m" sgr)) sp))))
              :seed seed :max-size 12)]
      (is (:pass? r2) (pr-str (select-keys r2 [:seed :shrunk]))))))

;; ---------------------------------------------------------------- 5. Explorer state machine & access-path round-trip

(def ^:private gen-map-key
  (gen/elements [:name :size :meta "foo bar" "k-1" 0 nil 'sym-key]))

(def ^:private gen-explore-val
  (gen/one-of
   ;; Table (vec of maps with keyword and/or string keys)
   [(gen/vector
     (gen/let [nm (gen/elements ["alpha" "beta" "gamma"])
               sz (gen/choose 1 500)
               extra (gen/elements ["x" "y"])]
       {:name nm :size sz "extra col" extra :nested {:a sz :b nm}})
     1 8)
    ;; Map with mixed keys (keywords, strings, ints)
    (gen/map gen-map-key (gen/one-of [gen/small-integer (gen/elements ["v1" "v2"]) (gen/return {:inner 42})])
             {:min-elements 1 :max-elements 6})
    ;; Plain vector
    (gen/vector (gen/one-of [gen/small-integer (gen/elements ["a" "b"])]) 1 8)
    ;; Scalar
    (gen/elements [42 "hello" :kw true])]))

(def ^:private gen-explore-key
  (gen/elements ["j" "k" "h" "l" "g" "G" "s" :enter "u" :backspace]))

(defn- expected-focused-val [st]
  (let [frames (:stack st)
        cur (peek frames)
        view (:view cur)
        visible (#'explore/apply-view cur)
        sel (when (< (:row cur) (count visible)) (nth visible (:row cur)))
        col-k (when (< (:col cur) (count (:cols view))) (nth (:cols view) (:col cur)))]
    (if (nil? sel)
      (:raw view)
      (case (:kind view)
        :table (get (:row sel) col-k)
        :map (:value (:row sel))
        :seq (:value (:row sel))
        :scalar (:raw view)))))

(deftest explorer-state-machine-and-access-path-roundtrip
  (doseq [seed (:seeds budget)]
    (let [r (tc/quick-check
             (:trials budget)
             (prop/for-all [v gen-explore-val
                            ks (gen/vector gen-explore-key 0 25)]
               (let [st (reduce (fn [s k] (explore/step-key s k 5))
                                (explore/init-state v "*1")
                                ks)
                     frame-str (explore/render-frame st 80 20)
                     path-str (explore/access-path st)
                     evaluated (binding [*ns* (create-ns 'cljsh.explore-eval-tmp)]
                                 (refer-clojure)
                                 (intern *ns* '*1 v)
                                 (eval (read-string path-str)))
                     want (expected-focused-val st)]
                 (and (string? frame-str)
                      (pos? (count frame-str))
                      (= want evaluated))))
             :seed seed :max-size 15)]
      (is (:pass? r) (pr-str (select-keys r [:seed :shrunk]))))))

;; ---------------------------------------------------------------- 6. SQLite history search property

(def ^:private gen-history-token
  (gen/elements ["alpha" "beta" "gamma" "foo_bar" "hello-world" "path/to/file"
                 "quote's" "dbl\"q" "star*" "NEAR" "OR" "NOT" "(paren)"]))

(def ^:private gen-history-cmd
  (gen/fmap #(str/join " " %) (gen/vector gen-history-token 1 4)))

(deftest sqlite-history-search-handles-metachars-and-ranks-cwd
  (let [d (str (fs/create-temp-dir {:prefix "cljsh-hist-prop"}))
        old-env @st/env]
    (try
      (swap! st/env assoc "XDG_DATA_HOME" d)
      (history/reset-cache!)
      (doseq [seed [1 2]]
        (let [r (tc/quick-check
                 15
                 (prop/for-all [cmds (gen/vector gen-history-cmd 1 6)
                                cwd (gen/elements ["/tmp/a" "/tmp/b"])]
                   (doseq [c cmds]
                     (history/record! c {:cwd cwd :exit 0 :duration-ms 5}))
                   (let [target (last cmds)
                         ;; Substring query from the middle of target
                         sub (subs target 0 (min (count target) 5))
                         res (history/search sub cwd)]
                     (and (seq res)
                          (some #{target} res))))
                 :seed seed)]
          (is (:pass? r) (pr-str (select-keys r [:seed :shrunk])))))
      (finally
        (reset! st/env old-env)
        (history/reset-cache!)
        (fs/delete-tree d)))))

;; ---------------------------------------------------------------- 7. Flat IPC vs stdout race property

(deftest flat-ipc-vs-stdout-race-free
  (when (ipc/flat-available?)
    (let [fbb (or (System/getenv "FASTBB_BIN")
                  (let [bb-path (some-> (fs/which "bb") str)]
                    (when (and bb-path (find-ns 'fastbb.flat)) bb-path)))]
      (when (and fbb (fs/exists? fbb))
        (dotimes [i 12]
          (let [mode (mod i 3)]
            (case mode
              ;; Fast flat writer with empty stdout: must always receive flat payload
              0 (let [cmd (str "[{:x " i "} {:x " (+ i 10) "}] | " fbb
                               " -e '(let [in (fastbb.flat/read-fd (parse-long (System/getenv \"CLJSH_DATA_FD\")))] (fastbb.flat/write-fd (parse-long (System/getenv \"CLJSH_OUT_FD\")) (mapv #(update % :x inc) in)) nil)'"
                               " | sum :x")]
                  (is (= (+ (* 2 i) 12) (run-val cmd))))
              ;; Silent flat-capable child (empty stdout & empty flat-fd): returns nil/0 cleanly
              1 (let [cmd (str fbb " -e 'nil' | count")]
                  (is (= 0 (run-val cmd))))
              ;; Stdout writer (>64 KB) ignoring CLJSH_OUT_FD: never deadlocks
              2 (let [cmd (str fbb " -e '(dotimes [k 2500] (println (str \"row-\" k \"-\" (apply str (repeat 32 \"a\")))))' | count")]
                  (is (= 2500 (run-val cmd)))))))))))
