(ns cljsh.reader-mbt-test
  "Model-based test: traces of verify/quint/reader.qnt (module reader)
  replayed on the real Enter: cljsh.edit/enter, then, as JLine's parser does
  for an accepted line, cljsh.parse/incomplete? continuing it. Lines that ran
  and the buffer are compared without the indentation Enter adds."
  (:require [clojure.test :refer [deftest is]]
            [clojure.string :as str]
            [cljsh.edit :as e]
            [cljsh.parse :as parse]
            [cljsh.quint-traces :as q]))

(def spec "verify/quint/reader.qnt")
(def budget {:seeds [1 2 3] :traces 40 :max-steps 20})

(defn- text [cs] (apply str (map #(if (= % "NL") "\n" %) cs)))
(defn- squash [s] (str/replace s " " ""))

(defn real-enter
  "{:buf :ran} after Enter on the real code."
  [{:keys [buf ran]}]
  (let [d (e/enter buf (count buf))]
    (cond
      (and (= d :accept) (parse/incomplete? buf)) {:buf (str buf "\n") :ran ran}
      (= d :accept) {:buf "" :ran (cond-> ran (not (str/blank? buf)) (conj [(parse/classify buf) buf]))}
      (= :insert (first d)) {:buf (str buf (second d)) :ran ran}
      :else {:buf "" :ran (conj ran [(parse/classify (second d)) (second d)])})))

(defn- mode-kw [m] ({:Clj :clj :Shell :shell :Blank :blank} m))

(defn view [{:keys [buf ran]}] {:buf (squash buf) :ran (mapv (fn [[m s]] [m (squash s)]) ran)})
(defn model-view [s] {:buf (text (:buf s)) :ran (mapv (fn [[m cs]] [(mode-kw m) (text cs)]) (:ran s))})

(defn replay-trace [trace]
  (loop [st {:buf "" :ran []} [s & more] (rest trace) i 1]
    (when s
      (let [nx (case (:action s)
                 "typeChar" (update st :buf str (:c (:picks s)))
                 "enter" (real-enter st))]
        (if (= (model-view s) (view nx))
          (recur nx more (inc i))
          {:step i :action (:action s) :picks (:picks s) :quint (model-view s) :real (view nx) :before (view st)})))))

(deftest enter-follows-the-model
  (if-not (q/quint?)
    (println "reader-mbt: quint not on PATH, skipped")
    (doseq [seed (:seeds budget)]
      (let [ts (q/traces spec "reader" (:traces budget) :seed seed :max-steps (:max-steps budget))
            ds (keep replay-trace ts)]
        (is (seq ts))
        (is (empty? ds) (pr-str (first ds)))
        (println (format "reader-mbt seed %d: %d traces, %d steps, %d lines ran" seed (count ts)
                         (reduce + (map (comp dec count) ts)) (reduce + (map (comp count :ran last) ts))))))))
