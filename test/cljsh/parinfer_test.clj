(ns cljsh.parinfer-test
  "Enter on a blank line closes forms from their indentation: examples, and
  a property over generated forms laid out by clojure.pprint."
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.pprint :as pp]
            [clojure.string :as str]
            [cljsh.parinfer :as pi]))

(deftest closes-by-indentation
  (is (= "(->> (ls)\n  (filter :dir?)\n  (map :name))" (pi/close "(->> (ls)\n  (filter :dir?)\n  (map :name)")))
  (is (= "(defn f [x]\n  (let [y 1]\n    (+ x y)))" (pi/close "(defn f [x]\n  (let [y 1]\n    (+ x y")))
  ;; A line back at column 0 ends the form above it.
  (is (= "(def a 1)\n(def b 2)" (pi/close "(def a 1\n(def b 2")))
  ;; Closers go before a comment; typed closers stay.
  (is (= "(map inc ; hi\n  [1 2])" (pi/close "(map inc ; hi\n  [1 2")))
  (is (= "(a (b) [c])" (pi/close "(a (b) [c]")))
  ;; Strings and char literals do not count.
  (is (= "(str \"(\" \\( 1)" (pi/close "(str \"(\" \\( 1")))
  (is (nil? (pi/close "(str \"abc"))))

(deftest indents-under-the-open-form
  (is (= 2 (pi/indent "(->> (ls)")))
  (is (= 6 (pi/indent "(let [a 1\n      b")))
  (is (= 0 (pi/indent "(done)"))))

;; Forms of symbols, keywords and numbers in lists, vectors and maps.
(def form-gen
  (gen/recursive-gen
   (fn [inner] (gen/one-of [(gen/list inner) (gen/vector inner)
                            (gen/fmap #(into {} %) (gen/vector (gen/tuple gen/keyword inner) 0 3))]))
   (gen/one-of [gen/symbol gen/keyword gen/small-integer])))

(defn- strip-trailing-closers
  "Each line without the closers that end it, as a person typing with
  parinfer would leave them."
  [s]
  (str/join "\n" (map #(str/replace % #"[\)\]\}]+$" "") (str/split-lines s))))

(defn check [form]
  (binding [pp/*print-right-margin* 30]
    (let [text (str/trimr (with-out-str (pp/pprint form)))]
      ;; Only forms: pprint lays a top-level atom on one line with no closers.
      (or (not (coll? form))
          (= text (pi/close (strip-trailing-closers text)))))))

(deftest pprinted-forms-close-back
  (doseq [seed [1 2 3]]
    (let [r (tc/quick-check 200 (prop/for-all [f form-gen] (check f)) :seed seed :max-size 30)]
      (is (:pass? r) (pr-str (select-keys r [:seed :shrunk]))))))
