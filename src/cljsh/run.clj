(ns cljsh.run
  "Running and printing one line, shared by the interactive shell and
  cljsh -c. Kept apart from cljsh.repl so -c does not load the editor."
  (:require [cljsh.exec :as exec]
            [cljsh.parse :as parse]
            [cljsh.state :as st]))

(defn- term-size []
  (let [[w h] ((requiring-resolve 'cljsh.term/size))]
    [(if (pos? w) w 120) (if (pos? h) h 40)]))

(defn print-value
  "Prints v as a table or pprint, at most one screen of rows; on the
  terminal (tty? true) as wide as it is, in colour."
  [v tty?]
  (let [t tty?
        [w h] (if t (term-size) [120 1000])
        opts {:width w :max-rows (if t (max 20 (- h 4)) 1000) :color (boolean t)}
        out (fn [s] (println s) (flush))]
    ;; A lazy seq may come slowly (a program's lines): cljsh.stream prints
    ;; it as it comes. Anything else is drawn at once.
    (if (and (seq? v) (instance? clojure.lang.IPending v))
      ((requiring-resolve 'cljsh.stream/print-seq!) v opts out)
      (some-> ((requiring-resolve 'cljsh.table/render) v opts) out))
    (let [u (the-ns 'user)
          slots '[*1 *2 *3 *4 *5 *6 *7 *8 *9 *10]]
      (doseq [[dst src] (partition 2 1 (reverse slots))]
        (intern u dst (some-> (ns-resolve u src) deref)))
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

