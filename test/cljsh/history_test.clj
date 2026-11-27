(ns cljsh.history-test
  (:require [clojure.test :refer [deftest is]]
            [cljsh.edit :as e]
            [cljsh.history :as h]))

(deftest parses-jline-history-files
  (is (= ["ls" "(->> (ls)\n  (map :name))" "echo a\\b"]
         (h/parse "1795735226241:ls\n1795735226710:(->> (ls)\\n  (map :name))\n1795735226711:echo a\\\\b\n"))))

(deftest prefix-search-goes-both-ways
  (let [hist ["echo alpha-1" "echo beta-2" "echo alpha-3"]]
    (is (= [2 "echo alpha-3"] (e/search hist "echo a" "echo a" 3 :up)))
    (is (= [0 "echo alpha-1"] (e/search hist "echo a" "echo alpha-3" 2 :up)))
    (is (nil? (e/search hist "echo a" "echo alpha-1" 0 :up)))
    (is (= [2 "echo alpha-3"] (e/search hist "echo a" "echo alpha-1" 0 :down)))
    (is (nil? (e/search hist "zzz" "zzz" 3 :up)))))
