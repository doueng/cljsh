(ns cljsh.help-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.string :as str]
            [cljsh.help :as h]))

(deftest describe-says-what-a-value-is
  (is (= "lazy seq of 2 maps {:name string, :size integer|nil}"
         (h/describe (map identity [{:name "a" :size 1} {:name "b" :size nil}]))))
  (is (= "vector of 1 map {:a keyword}" (h/describe [{:a :x}])))
  (is (= "lazy seq of 1000+ integers" (h/describe (range))))
  (is (= "map {:a integer, :b string}" (h/describe {:a 1 :b "x"})))
  (is (= "empty vector" (h/describe [])))
  (is (= "string" (h/describe "x"))))

(deftest help-finds-docs
  (is (str/includes? (h/help) "help commands"))
  (is (str/includes? (h/help "where") "Rows that match"))
  (is (str/includes? (h/help "ls") "lazy seq of maps"))
  (is (str/starts-with? (h/help "cd") "cd [DIR]"))
  (is (str/includes? (h/help "zzz-none") "nothing called"))
  (is (some #(= {:name "where" :kind :std} (select-keys % [:name :kind])) (h/commands))))
