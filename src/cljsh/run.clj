(ns cljsh.run
  "Running and printing one line, shared by the interactive shell and
  cljsh -c. Kept apart from cljsh.repl so -c does not load JLine glue."
  (:require [cljsh.exec :as exec]
            [cljsh.parse :as parse]
            [cljsh.state :as st])
  (:import [org.jline.terminal Terminal]))

(defn- term-size [^Terminal t]
  (let [w (.getWidth t) h (.getHeight t)]
    [(if (pos? w) w 120) (if (pos? h) h 40)]))

(defn print-value
  "Prints v as a table or pprint, at most one screen of rows."
  [v ^Terminal t]
  (let [[w h] (if t (term-size t) [120 1000])
        opts {:width w :max-rows (if t (max 20 (- h 4)) 1000) :color (boolean t)}
        out (fn [s] (println s) (flush))]
    ;; A lazy seq may come slowly (a program's lines): cljsh.stream prints
    ;; it as it comes. Anything else is drawn at once.
    (if (and (seq? v) (instance? clojure.lang.IPending v))
      ((requiring-resolve 'cljsh.stream/print-seq!) v opts out)
      (some-> ((requiring-resolve 'cljsh.table/render) v opts) out))
    (let [u (the-ns 'user)]
      (intern u '*3 @(ns-resolve u '*2))
      (intern u '*2 @(ns-resolve u '*1))
      (intern u '*1 v))))

(defn print-error
  "Prints e, thrown by line (the text typed, when known): cljsh.errors."
  ([e] (print-error e nil))
  ([^Throwable e line]
   (intern (the-ns 'user) '*e e)
   (binding [*out* *err*]
     (doseq [l ((requiring-resolve 'cljsh.errors/render) e line (some? @st/tty))] (println l))
     (flush))))

(defn eval-line
  "Runs one line: Clojure lines are read and evaluated, others parsed and
  run. Values are printed with print. Returns the exit code."
  [line print]
  (case (parse/classify line)
    :blank @st/last-exit
    :clj (let [forms (binding [*read-eval* false]
                       ;; Line numbers on the forms, so an error can point at its place.
                       (let [r (clojure.lang.LineNumberingPushbackReader. (java.io.StringReader. line))]
                         (loop [acc []]
                           (let [f (read {:eof ::eof} r)]
                             (if (= ::eof f) acc (recur (conj acc f)))))))]
           (doseq [f forms]
             (let [v (exec/eval-form f)] (print v)))
           (reset! st/last-exit 0)
           0)
    :shell (exec/run-line (parse/parse line) {:mode :interactive :emit print :src line})))

