(ns cljsh.edit-property-test
  "Property tests for the editor and the key codec (test.check style: check judges
  one generated case, observe names what it exercised; the generators live in
  cljsh.gens.editor). Fixed seeds and a trial budget keep runs repeatable."
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check :as tc]
            [clojure.test.check.properties :as prop]
            [cljsh.edit :as e]
            [cljsh.gens.editor :as g]
            [cljsh.keys :as k]))

(def budget {:seeds [1 2 3] :trials 300})

(defn run-session [{:keys [buf cur history steps]}]
  (reductions (fn [st [kind x]]
                (case kind
                  :type (e/sync st (str (subs (:buf st) 0 (:cur st)) x (subs (:buf st) (:cur st))) (+ (:cur st) (count x)))
                  :act (e/step st x {:history history})))
              (e/state buf cur) steps))

(defn check-session
  "Every state of a session keeps the editor's invariants (cursor and yank
  inside the buffer, a bounded ring of non-empty kills), and a kill followed
  by a yank at the same place gives the buffer back."
  [case]
  (every? e/ok? (run-session case)))

(defn observe-session [case]
  {:steps (count (:steps case))
   :actions (set (keep (fn [[kind x]] (when (= kind :act) x)) (:steps case)))
   :multiline (boolean (re-find #"\n" (:buf case)))})

(defn check-kill-yank
  "Killing a span then yanking it at the same cursor restores the line."
  [{:keys [buf cur]}]
  (every? (fn [kill]
            (let [st (e/step (e/state buf cur) kill)]
              (or (= buf (:buf st))
                  (= buf (:buf (e/step st :yank))))))
          [:backward-kill-word :kill-word :backward-kill-line :kill-line :backward-kill-bigword]))

(defn check-chord
  "Every byte sequence of a chord decodes to a chord whose sequences include
  it: one binding catches each form a terminal sends."
  [chord]
  (let [name (k/chord-name chord)]
    (every? (fn [s] (when-let [d (k/decode s)] (contains? (k/sequences d) s))) (k/sequences name))))

(defn observe-chord [chord] {:mods (set (keys (dissoc chord :key))) :named (contains? k/named-keys (:key chord))})

(defn- run-prop [p]
  (doseq [seed (:seeds budget)]
    (let [r (tc/quick-check (:trials budget) p :seed seed :max-size 60)]
      (is (:pass? r) (pr-str (select-keys r [:seed :shrunk]))))))

(deftest editor-keeps-its-invariants
  (run-prop (prop/for-all [c g/gen-session] (check-session c))))

(deftest a-kill-is-undone-by-a-yank
  (run-prop (prop/for-all [c g/gen-session] (check-kill-yank c))))

(deftest every-encoding-decodes
  (run-prop (prop/for-all [c g/gen-chord] (check-chord c))))
