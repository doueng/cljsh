(ns cljsh.std-test
  (:require [clojure.test :refer [deftest is]]
            [cljsh.std :as s]))

(def files [{:name "a" :type :file :size 500} {:name "b" :type :dir :size 4096}
            {:name "c" :type :file :size 20000} {:name "d" :type :file :size nil}])

(deftest where-forms
  (is (= ["c"] (map :name (s/where :size "gt" "10kb" files))) "words, sizes in kb")
  (is (= ["b" "c"] (map :name (s/where :size > "4kb" files))) "a Clojure fn; nil does not match")
  (is (= ["b"] (map :name (s/where :type "eq" "dir" files))) "a word matches a keyword column")
  (is (= ["b"] (map :name (s/where {:type :dir} files))))
  (is (= ["a" "b" "c"] (map :name (s/where :size files))))
  (is (= ["c"] (map :name (s/where :name "like" "^c" files))))
  (is (thrown? clojure.lang.ExceptionInfo (doall (s/where :size "bigger" 1 files)))))

(deftest shaping
  (is (= [{:name "a"}] (take 1 (s/select :name files))))
  (is (= {:name "a"} (s/reject :type :size (first files))))
  (is (= ["c" "b"] (map :name (s/top 2 :size (butlast files)))))
  (is (= [:name :type :size] (s/columns files)))
  (is (= [{:value :file :count 3} {:value :dir :count 1}] (s/count-by :type files)))
  (is (= 24596 (s/sum :size files)))
  (is (= {:count 3 :sum 24596 :min 500 :median 4096 :max 20000} (dissoc (s/stats :size files) :mean)))
  (is (= ["a" "b"] (map :name (s/uniq-by :type files))))
  (is (= [{:file "a"}] (map #(select-keys % [:file]) (take 1 (s/rename :name :file files)))))
  (is (= [{:key :a :value 1}] (s/transpose {:a 1})))
  (is (= {:a 1} (s/transpose [{:key :a :value 1}])))
  (is (= ["c"] (map :name (s/find-text "20000" files))))
  (is (= 0 (:size (last (s/default :size 0 files))))))

(deftest lazy-on-endless-input
  (is (= 3 (count (take 3 (s/where :n "ge" 10 (map #(hash-map :n %) (range)))))))
  (is (= 2 (count (take 2 (s/uniq-by :n (map #(hash-map :n (mod % 5)) (range))))))))
