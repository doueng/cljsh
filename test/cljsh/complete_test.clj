(ns cljsh.complete-test
  (:require [clojure.test :refer [deftest is]]
            [cljsh.complete :as c]))

(defn- vals-at [line word] (map :value (c/candidates line (count line) word)))

(deftest keys-of-the-value-flowing-in
  (is (= [":size"] (vals-at "ls | (filter #(> (:s" ":s")))
  (is (some #{":mem"} (vals-at "ps | (sort-by :mem) | (take 5) | (map :" ":")) "filter, sort and take keep the keys")
  (is (= [":used" ":use%"] (vals-at "(->> (df) (filter #(> (:u" ":u")))
  (is (= [":mount"] (vals-at "^df -k | parse df | (map :m" ":m")))
  (is (= [":description"] (vals-at "jj-log -r @ | (map :d" ":d")) "a | inside an argument is not a stage")
  (is (empty? (filter #(= ":size" %) (vals-at "ls | (map :name) | (filter :s" ":s"))) "map changes the shape"))

(deftest arguments-that-know-their-values
  (is (= ["jj-diff"] (vals-at "parse j" "j")))
  (is (= ["post" "put" "patch"] (vals-at "http p" "p")))
  (is (= ["edn"] (vals-at "to e" "e")))
  (is (every? #(.endsWith ^String % "/") (vals-at "cd " "")) "cd offers folders only"))
