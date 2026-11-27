(ns cljsh.dirs-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [cljsh.dirs :as d]))

(deftest walk-back-and-forth
  (let [s (-> {:cwd "/a" :back [] :fwd []} (d/visit "/b") (d/visit "/c"))]
    (is (= "/b" (:cwd (d/prev s))))
    (is (= "/a" (:cwd (d/prev (d/prev s)))))
    (is (nil? (d/prev (d/prev (d/prev s)))))
    (is (= s (d/next (d/prev s))))
    (is (nil? (d/next s)))
    (is (= [] (:fwd (d/visit (d/prev s) "/x"))) "cd clears the forward list")))

(deftest dots-climb
  (is (= ".." (d/dots "..")))
  (is (= "../.." (d/dots "...")))
  (is (nil? (d/dots ".")))
  (is (nil? (d/dots "..x"))))

;; prev then next comes back to the same state; next then prev too.
(def round-trip
  (prop/for-all [path (gen/vector (gen/elements ["/a" "/b" "/c" "/d"]) 0 12)
                 backs (gen/choose 0 6)]
    (let [s (reduce d/visit {:cwd "/" :back [] :fwd []} path)
          s (nth (iterate #(or (d/prev %) %) s) backs)]
      (and (or (nil? (d/prev s)) (= s (d/next (d/prev s))))
           (or (nil? (d/next s)) (= s (d/prev (d/next s))))
           (<= (count (:back s)) 25)))))

(deftest prev-next-round-trip
  (doseq [seed [1 2 3]]
    (is (:pass? (tc/quick-check 200 round-trip :seed seed)))))
