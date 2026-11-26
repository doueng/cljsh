(ns cljsh.run
  "Running and printing one line, shared by the interactive shell and
  cljsh -c. Kept apart from cljsh.repl so -c does not load JLine glue."
  (:require [cljsh.exec :as exec]
            [cljsh.parse :as parse]
            [cljsh.state :as st])
  (:import [org.jline.terminal Terminal]))

(def ^:private classify parse/classify)
(def ^:private parse-line parse/parse)
(def ^:private eval-form exec/eval-form)
(def ^:private run-line exec/run-line)

(defn- term-size [^Terminal t]
  (let [w (.getWidth t) h (.getHeight t)]
    [(if (pos? w) w 120) (if (pos? h) h 40)]))

(defn print-value
  "Prints v as a table or pprint, at most one screen of rows."
  [v ^Terminal t]
  (let [[w h] (if t (term-size t) [120 1000])
        s ((requiring-resolve 'cljsh.table/render) v {:width w :max-rows (if t (max 20 (- h 4)) 1000) :color (boolean t)})]
    (when s (println s) (flush))
    (let [u (the-ns 'user)]
      (intern u '*3 @(ns-resolve u '*2))
      (intern u '*2 @(ns-resolve u '*1))
      (intern u '*1 v))))

(defn print-error [^Throwable e]
  (intern (the-ns 'user) '*e e)
  (binding [*out* *err*]
    (let [d (ex-data e)
          msg (if (instance? InterruptedException e) "interrupted" (or (ex-message e) (str (class e))))]
      (println (str "\u001b[31merror:\u001b[0m " msg
                    (when (and d (not (:exit d)) (seq (dissoc d :type :sci/error :file :line :column)))
                      (str " " (pr-str (dissoc d :type :sci/error :file :line :column)))))))
    (flush)))

(defn eval-line
  "Runs one line: Clojure lines are read and evaluated, others parsed and
  run. Values are printed with print. Returns the exit code."
  [line print]
  (case (classify line)
    :blank @st/last-exit
    :clj (let [forms (binding [*read-eval* false]
                       (let [r (java.io.PushbackReader. (java.io.StringReader. line))]
                         (loop [acc []]
                           (let [f (read {:eof ::eof} r)]
                             (if (= ::eof f) acc (recur (conj acc f)))))))]
           (doseq [f forms]
             (let [v (eval-form f)] (print v)))
           (reset! st/last-exit 0)
           0)
    :shell (run-line (parse-line line) {:mode :interactive :emit print :src line})))

