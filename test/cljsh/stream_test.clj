(ns cljsh.stream-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.string :as str]
            [cljsh.stream :as stream]))

(defn- slow [n ms]
  ;; Not chunked, as a program's lines are not.
  (letfn [(step [i] (lazy-seq (when (< i n) (Thread/sleep ms) (cons (str "line-" i) (step (inc i))))))]
    (step 0)))

(deftest slow-seqs-stream
  (let [out (atom [])
        r (binding [stream/*wait-ms* 50]
            (stream/print-seq! (slow 4 40) {:max-rows 20} #(swap! out conj %)))]
    (is (= :streamed r))
    (is (= ["line-0" "line-1" "line-2" "line-3"] (mapcat str/split-lines @out)))
    (is (< 1 (count @out)) "printed in more than one piece")))

(deftest fast-seqs-print-one-screen
  (let [out (atom [])
        r (stream/print-seq! (map str (range)) {:max-rows 5} #(swap! out conj %))]
    (is (= :screen r))
    (is (= ["0" "1" "2" "3" "4" "… more (showing 5)"] (str/split-lines (first @out))))))

(deftest streamed-maps-keep-one-header
  (let [out (atom [])
        rows (map (fn [s] {:n (count s) :line s}) (slow 3 40))]
    (binding [stream/*wait-ms* 30]
      (stream/print-seq! rows {:max-rows 20} #(swap! out conj %)))
    (let [lines (mapcat str/split-lines @out)]
      (is (= 1 (count (filter #(re-find #"line\s*$|n\s+line" %) (take 2 lines)))))
      (is (= 5 (count lines)) (pr-str lines)))))

(deftest errors-reach-the-caller
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"boom"
                        (stream/print-seq! (lazy-seq (throw (ex-info "boom" {}))) {:max-rows 5} identity))))
