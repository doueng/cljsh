(ns cljsh.parse-property-test
  "Properties of the pure parts (test.check style: check judges one generated case
  and observe names what it exercised; the generators live in
  cljsh.gens.cmdline). Fixed seeds and a trial budget keep runs repeatable."
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check :as tc]
            [clojure.test.check.properties :as prop]
            [clojure.string :as str]
            [cljsh.gens.cmdline :as g]
            [cljsh.parse :as parse]
            [cljsh.table :as table]
            [cljsh.value :as value]))

(def budget {:seeds [1 2 3] :trials 200})

(defn- word-text [parts]
  (apply str (for [p parts] (or (:lit p) (:q p) (:glob p) (when (:var p) (str "$" (:var p)))))))

(defn check
  "A generated command line parses back to the words and connectors it was
  rendered from."
  [case]
  (let [src (g/render case)
        ast (parse/parse src)
        got (vec (for [{:keys [pipeline then]} (:items ast)]
                   {:stages (vec (for [st (:stages pipeline)] (mapv word-text (:words st))))
                    :then then}))]
    (= (g/expected case) got)))

(defn observe [case]
  {:pipes (count (:items case))
   :stages (reduce + (map (comp count :stages) (:items case)))
   :part-kinds (set (for [i (:items case) st (:stages i) w st [k] w] k))})

(defn- run-prop [p]
  (doseq [seed (:seeds budget)]
    (let [r (tc/quick-check (:trials budget) p :seed seed :max-size 60)]
      (is (:pass? r) (pr-str (select-keys r [:seed :shrunk]))))))

(deftest render-parse-round-trip
  (run-prop (prop/for-all [c g/gen-case] (check c))))

(deftest tokenizer-is-total
  ;; Any text either parses or fails with ex-info; incomplete? never throws.
  (run-prop (prop/for-all [s g/gen-text]
              (and (boolean? (parse/incomplete? s))
                   (try (parse/parse s) true
                        (catch clojure.lang.ExceptionInfo _ true)
                        (catch Exception e (println "non-ex-info:" (pr-str s) e) false))))))

(deftest lines-round-trip
  (run-prop (prop/for-all [ls g/gen-lines]
              ;; through the same reader a Clojure stage uses on a program's output
              (= ls (vec (value/reader-lines (java.io.BufferedReader. (java.io.StringReader. (value/value->string ls))) (fn [])))))))

(deftest jsonl-round-trip
  (run-prop (prop/for-all [rows g/gen-rows]
              (= rows (vec (value/from :jsonl (str/split-lines (value/value->string rows))))))))

(deftest table-shape
  ;; A table has a header, a rule, one line per row (at most max-rows) and a
  ;; marker when rows were cut; no line is wider than the width.
  (run-prop (prop/for-all [rows (clojure.test.check.generators/not-empty g/gen-rows)
                           max-rows (clojure.test.check.generators/choose 1 40)]
              (let [s (table/render rows {:width 200 :max-rows max-rows})
                    ls (str/split-lines s)
                    shown (min max-rows (count rows))]
                (if (every? empty? (take max-rows rows))
                  true
                  (and (= (count ls) (+ 2 shown (if (> (count rows) max-rows) 1 0)))
                       (every? #(<= (count %) 200) ls)))))))
