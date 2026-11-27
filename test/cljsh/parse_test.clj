(ns cljsh.parse-test
  (:require [clojure.test :refer [deftest is are]]
            [cljsh.parse :as p]))

(deftest classify
  (are [line k] (= k (p/classify line))
    "git status" :shell
    "(+ 1 2)" :clj
    "  [1 2]" :clj
    "{:a 1}" :clj
    ":kw" :clj
    "#(inc %)" :clj
    "'sym" :clj
    "" :blank
    "   " :blank
    "ls -la" :shell
    "(range 3) | wc -l" :shell
    "(ls) > files.txt" :shell
    "(+ 1 2) (+ 3 4)" :clj
    "(+ 1 2) ; note" :clj
    "(str \"|\")" :clj))

(defn- words [line] (for [i (:items (p/parse line)) st (get-in i [:pipeline :stages])] (:words st)))

(deftest quoting
  (is (= [[[{:lit "echo"}] [{:q "a b"}] [{:q "x "} {:var "HOME"}] [{:lit "a"} {:q " "} {:lit "b"}]]]
         (words "echo 'a b' \"x $HOME\" a\\ b"))))

(deftest pipes-and-clojure-stages
  (let [st (get-in (p/parse "ls | (filter :x) | #(take 2 %) | wc -l") [:items 0 :pipeline :stages])]
    (is (= [:cmd :clj :clj :cmd] (map :op st)))
    (is (= '(filter :x) (:form (second st))))))

(deftest connectors
  (is (= [:and :or :seq :bg nil]
         (map :then (:items (p/parse "a && b || c; d & e"))))))

(deftest redirections
  (is (= [{:fd 1 :op :> :target [{:lit "out"}]} {:fd 2 :op :dup :target 1} {:fd 0 :op :< :target [{:lit "in"}]}]
         (get-in (p/parse "cmd > out 2>&1 < in") [:items 0 :pipeline :stages 0 :redirs])))
  (is (= [{:fd 2 :op :>> :target [{:lit "log"}]}]
         (get-in (p/parse "cmd 2>> log") [:items 0 :pipeline :stages 0 :redirs])))
  (is (= :clj (get-in (p/parse "(range 3) > f") [:items 0 :pipeline :stages 0 :op]))))

(deftest assignments
  (is (= [["FOO" [{:lit "1"}]]] (get-in (p/parse "FOO=1 make") [:items 0 :pipeline :stages 0 :assigns]))))

(deftest comments
  (is (= [[{:lit "echo"}] [{:lit "a"}]] (first (words "echo a # note")))))

(deftest incomplete
  (are [line] (p/incomplete? line)
    "(+ 1" "echo 'abc" "ls |" "a &&" "echo (str \"x\"" "echo \"abc" "[1 2")
  (are [line] (not (p/incomplete? line))
    "(+ 1 2)" "echo 'a'" "ls | wc" "" "(str \")\")" "(str \\()" "echo ok # ("))

(deftest errors
  (is (thrown? clojure.lang.ExceptionInfo (p/parse "| wc")))
  (is (thrown? clojure.lang.ExceptionInfo (p/parse "echo >"))))
