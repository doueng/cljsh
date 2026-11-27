(ns cljsh.exec-test
  "Runs real pipelines: programs through libc, Clojure stages, redirection
  and exit codes."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [babashka.fs :as fs]
            [cljsh.exec :as ex]
            [cljsh.parse :as p]
            [cljsh.state :as st]))

(defn- with-user-ns [f]
  (binding [*ns* (create-ns 'user)]
    (refer-clojure)
    (require '[cljsh.api :refer :all]))
  (let [dir (str (fs/create-temp-dir {:prefix "cljsh-test-"}))]
    (reset! st/cwd dir)
    (try (f) (finally (fs/delete-tree dir)))))

(use-fixtures :once with-user-ns)

(defn run
  "Runs line; returns [exit [values...]] with lazy values realized."
  [line]
  (let [out (atom [])]
    [(ex/run-line (p/parse line) {:mode :capture-values :emit #(swap! out conj (if (seq? %) (doall %) %)) :src line}) @out]))

(deftest program-to-program
  (is (= "HI\n" (ex/capture "echo hi | tr a-z A-Z"))))

(deftest program-to-clojure
  (is (= [0 [["a" "b"]]] (run "printf 'a\\nb\\n' | (vec)")))
  (is (= [0 [2]] (run "printf 'a\\nb\\n' | (count)"))))

(deftest clojure-to-program
  (is (= "3\n" (ex/capture "(range 3) | wc -l | tr -d ' '")))
  (is (= "{\"a\":1}\n" (ex/capture "[{:a 1}] | cat"))))

(deftest clojure-words
  (is (= "3 x\n" (ex/capture "echo (+ 1 2) x")))
  (is (= "a b c\n" (ex/capture "echo (map name [:a :b :c])"))))

(deftest command-fallback-to-clojure
  (is (= [0 [[3 2 1]]] (run "(list 1 2 3) | reverse | vec")))
  (is (= [0 [[0 1]]] (run "(range 10) | take 2 | vec"))))

(deftest exit-codes
  (is (= 3 (first (run "sh -c 'exit 3'"))))
  (is (= 0 (first (run "false || true"))))
  (is (= 1 (first (run "true && false"))))
  (is (= "yes\n" (ex/capture "false && echo no || echo yes")))
  (testing "a failing program read by Clojure throws"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"exited with 4" (run "sh -c 'echo x; exit 4' | (vec)"))))
  (testing "an early stop by Clojure is not a failure"
    (is (= [0 [["y" "y"]]] (run "yes | (take 2) | (vec)")))))

(deftest redirection
  (ex/capture "echo one > a.txt")
  (ex/capture "echo two >> a.txt")
  (is (= "one\ntwo\n" (slurp (str @st/cwd "/a.txt"))))
  (is (= [0 [["one" "two"]]] (run "cat < a.txt | (vec)")))
  (run "(range 2) > b.txt")
  (is (= "0\n1\n" (slurp (str @st/cwd "/b.txt"))))
  (is (= "err\n" (ex/capture "sh -c 'echo err >&2' 2>&1"))))

(deftest globs-and-vars
  (spit (str @st/cwd "/x1.clj") "")
  (spit (str @st/cwd "/x2.clj") "")
  (is (= "x1.clj x2.clj\n" (ex/capture "echo *.clj")))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"no matches" (ex/capture "echo *.nothing")))
  (swap! st/env assoc "CLJSH_T" "v")
  (is (= "v 'v' $CLJSH_T\n" (ex/capture "echo $CLJSH_T \"'$CLJSH_T'\" '$CLJSH_T' | sed s/x/x/")))
  (is (= "1\n" (ex/capture "CLJSH_A=1 sh -c 'echo $CLJSH_A'"))))

(deftest cd-and-pwd
  (fs/create-dirs (str @st/cwd "/sub"))
  (let [before @st/cwd]
    (run "cd sub")
    (is (= (str before "/sub") @st/cwd))
    (is (= (str before "/sub\n") (ex/capture "pwd")))
    (run "cd ..")
    (is (= before @st/cwd))))

(deftest command-not-found
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"command not found" (run "cljsh-no-such-command"))))

(deftest aliases
  (swap! st/aliases assoc "say" "echo said")
  (is (= "said hi\n" (ex/capture "say hi"))))

(deftest values-in-prefer-functions
  ;; top, sum, uniq and column are programs too: with values flowing in,
  ;; cljsh's function runs; with bytes flowing in, or first, the program.
  (when (and (ex/which "sum") (ex/which "uniq"))
    (is (= [0 [[3 2]]] (run "(list {:n 1} {:n 3} {:n 2}) | top 2 :n | column :n | (vec)")))
    (is (= [0 [6]] (run "(list {:n 1} {:n 3} {:n 2}) | sum :n")))
    (is (= "a\nb\n" (ex/capture "printf 'a\\na\\nb\\n' | uniq")))
    (is (= :external (:kind (ex/resolve-command "sum"))))
    (is (= :clj-fn (:kind (ex/resolve-command "sum" true))))
    (is (= :external (:kind (ex/resolve-command "^sum" true))))))

(deftest lines-passes-lines
  (is (= [0 [2]] (run "printf 'a\\nb\\n' | lines | (count)"))))

(deftest keyword-stage-gets
  (is (= [0 [[1 2]]] (run "(list {:n 1} {:n 2}) | :n | (vec)")))
  (is (= [0 [2]] (run "(list {:n 1} {:n 2}) | second | :n")))
  (is (= [0 [3]] (run "{:a 3} | :a"))))
