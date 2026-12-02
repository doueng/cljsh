(ns cljsh.gens.editor
  "Generators for the line editor and keys (test.check style: generators live apart
  from the properties in cljsh.edit-property-test, which judge them).
  gen-session yields {:buf :cur :history :steps}, a starting line and a run of
  steps, each [:type text] (a key JLine inserts) or [:act action]. gen-chord
  yields a key chord map for cljsh.keys."
  (:require [clojure.test.check.generators :as gen]
            [cljsh.edit :as e]
            [cljsh.keys :as k]))

(def gen-text
  (gen/fmap #(apply str %) (gen/vector (gen/frequency [[6 (gen/elements (seq "abc"))] [3 (gen/return \space)]
                                                       [1 (gen/return \/)] [1 (gen/return \newline)] [1 (gen/return \()]])
                                       0 12)))

(def gen-step
  (gen/frequency [[3 (gen/fmap (fn [t] [:type t]) (gen/not-empty gen-text))]
                  [10 (gen/fmap (fn [a] [:act a]) (gen/elements (sort (keys e/actions))))]]))

(def gen-session
  (gen/let [buf gen-text
            cur (gen/choose 0 (count buf))
            history (gen/vector gen-text 0 5)
            steps (gen/vector gen-step 1 30)]
    {:buf buf :cur cur :history history :steps steps}))

(def gen-chord
  (gen/let [key (gen/frequency [[5 (gen/fmap str (gen/elements (seq "abcdefghijklmnopqrstuvwxyz.,/-=;")))]
                                [3 (gen/elements (sort k/named-keys))]])
            ctrl gen/boolean alt gen/boolean shift gen/boolean]
    (cond-> {:key key} ctrl (assoc :ctrl true) alt (assoc :alt true) shift (assoc :shift true))))
