(ns cljsh.table-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.string :as str]
            [cljsh.table :as table]
            [cljsh.width :as w]))

(deftest display-width-counts-columns
  (is (= 3 (w/display-width "abc")))
  (is (= 4 (w/display-width "日本")))
  (is (= 3 (w/display-width "😀x")))
  ;; e and a combining acute accent: one column.
  (is (= 3 (w/display-width "été")))
  (is (= "日" (w/cut "日本語" 3)))
  (is (= "abc" (w/cut "abcdef" 3))))

(deftest wide-cells-line-up
  (let [lines (str/split-lines (table/render [{:name "日本語" :n 1} {:name "abc" :n 22} {:name "😀x" :n 3} {:name "été" :n 4}]
                                             {:width 80}))]
    ;; Every row ends its number in the same column.
    (is (apply = (map w/display-width (drop 2 lines))))
    (is (= 1 (count (set (map w/display-width (drop 2 lines))))))))

(deftest wide-cells-are-cut-to-fit
  (let [lines (str/split-lines (table/render [{:a "日本語ファイル日本語ファイル" :b "x"}] {:width 14}))]
    (is (every? #(<= (w/display-width %) 14) lines))
    (is (str/includes? (nth lines 2) "…"))))
