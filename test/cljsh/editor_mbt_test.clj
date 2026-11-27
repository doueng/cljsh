(ns cljsh.editor-mbt-test
  "Model-based test: random traces of verify/quint/editor.qnt (module
  editor) replayed on cljsh.edit, key by key, comparing the buffer, the
  cursor and the kill ring after every step. Needs quint on PATH."
  (:require [clojure.test :refer [deftest is]]
            [cljsh.edit :as e]
            [cljsh.quint-traces :as q]))

(def spec "verify/quint/editor.qnt")
(def ring-size 2)                                ; RingSize in module editor
(def history ["a b" "ab"])                     ; History in module editor
(def budget {:seeds [1 2 3] :traces 40 :max-steps 25})

(defn- text [cs] (apply str (map #(if (= % "NL") "\n" %) cs)))

(def actions
  {"beginningOfLine" :beginning-of-line "endOfLine" :end-of-line
   "backwardChar" :backward-char "forwardChar" :forward-char
   "backwardWord" :backward-word "forwardWord" :forward-word
   "backwardKillWord" :backward-kill-word "killWord" :kill-word
   "backwardKillLine" :backward-kill-line "killLine" :kill-line
   "yankAction" :yank "yankPop" :yank-pop "deleteChar" :delete-char
   "backwardDeleteChar" :backward-delete-char "insertNewline" :insert-newline
   "cancel" :cancel "upAction" :up "downAction" :down
   "bang" :bang "bangDollar" :bang-dollar})

(defn real-step
  "One model action on cljsh.edit: typeChar as JLine inserts a key, then sync."
  [st {:keys [action picks]}]
  (if (= action "typeChar")
    (let [c (text [(:c picks)]) {:keys [buf cur]} st]
      (e/sync st (str (subs buf 0 cur) c (subs buf cur)) (inc cur)))
    (e/step st (or (actions action) (throw (ex-info (str "no real action for " action) {})))
            {:history history :ring-size ring-size})))

(defn view [st] {:buf (:buf st) :cur (:cur st) :ring (vec (:kill st))})
(defn model-view [s] {:buf (text (:buf s)) :cur (:cur s) :ring (mapv text (:ring s))})

(defn replay-trace
  "nil when the real editor agrees with the trace at every step, else the first divergence."
  [trace]
  (loop [st (e/state "") [s & more] (rest trace) i 1]
    (when s
      (let [nx (real-step st s)]
        (if (and (= (model-view s) (view nx)) (e/ok? nx))
          (recur nx more (inc i))
          {:step i :action (:action s) :picks (:picks s) :quint (model-view s) :real (view nx)
           :before (view st)})))))

(defn- action-counts [ts]
  (into (sorted-map) (frequencies (keep :action (mapcat rest ts)))))

(deftest editor-follows-the-model
  (if-not (q/quint?)
    (println "editor-mbt: quint not on PATH, skipped")
    (doseq [seed (:seeds budget)]
      (let [ts (q/traces spec "editor" (:traces budget) :seed seed :max-steps (:max-steps budget))
            ds (keep replay-trace ts)]
        (is (seq ts))
        (is (empty? ds) (pr-str (first ds)))
        (println (format "editor-mbt seed %d: %d traces, %d steps, %s" seed (count ts)
                         (reduce + (map (comp dec count) ts)) (pr-str (action-counts ts))))))))
