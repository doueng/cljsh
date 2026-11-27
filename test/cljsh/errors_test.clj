(ns cljsh.errors-test
  (:require [clojure.test :refer [deftest is]]
            [cljsh.errors :as e]))

(deftest distance-and-suggestions
  (is (= 1 (e/distance "gti" "git" 2)) "a swap is one edit")
  (is (= 3 (e/distance "abc" "xyzabc" 2)) "more than the limit is limit+1")
  (is (= ["filter"] (take 1 (e/suggest "fliter" ["map" "filter" "reduce"]))))
  (is (empty? (e/suggest "zzzz" ["map" "filter"]))))

(deftest errors-point-at-the-word
  (let [lines (e/render (ex-info "gti: command not found" {:cmd "gti" :exit 127}) "ls | gti status" false)]
    (is (= "error: gti: command not found" (first lines)))
    (is (= "  ls | gti status" (second lines)))
    (is (= "       ^^^" (nth lines 2))))
  (let [lines (e/render (ex-info "boom" {} (ex-info "inner cause" {})) nil false)]
    (is (= ["error: boom" "  caused by ExceptionInfo: inner cause"] lines))))

(deftest data-the-message-says-is-not-repeated
  (is (= ["error: ls: no such file or directory: /x"]
         (vec (e/render (ex-info "ls: no such file or directory: /x" {:path "/x"}) nil false))))
  (is (= ["error: bad {:n 2}"]
         (vec (e/render (ex-info "bad" {:n 2 :path "bad"}) nil false)))))
