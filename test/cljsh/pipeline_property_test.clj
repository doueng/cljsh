(ns cljsh.pipeline-property-test
  "Real two-stage pipelines through cljsh -c, the property behind
  verify/quint/pipeline.qnt: a consumer that stops early ends the pipeline,
  whatever the producer (an endless program gets SIGPIPE or SIGTERM, an
  endless value's writer thread stops), the line's exit code is the
  consumer's, the consumer sees exactly the lines it asked for, and no
  producer is left running. Generators in cljsh.gens.pipeline."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [clojure.test.check :as tc]
            [clojure.test.check.properties :as prop]
            [cljsh.gens.pipeline :as g]))

(def budget {:seeds [1 2 3] :trials 20 :timeout-ms 10000})

(defn render [{:keys [producer consumer]} marker]
  (str (case (first producer)
         :yes (str "yes " marker)
         :seq (str "seq " (second producer))
         :range "(range)"
         :range-n (str "(range " (second producer) ")"))
       " | "
       (case (first consumer)
         :head (str "head -n " (second consumer))
         :take (str "(take " (second consumer) ")"))))

(defn expected [{:keys [producer consumer]} marker]
  (let [k (second consumer)
        items (case (first producer)
                :yes (repeat marker)
                :seq (map str (range 1 (inc (second producer))))
                :range (map str (range))
                :range-n (map str (range (second producer))))]
    (vec (take k items))))

(def root
  "The project root, taken as the namespace loads: other tests cd the shell
  into temporary directories they then delete."
  (str (fs/absolutize ".")))

(defn run [line]
  (let [proc (p/process {:out :string :err :string :in :inherit :dir root} "bb" "-cp" "src" "-m" "cljsh.main" "-c" line)
        r (deref proc (:timeout-ms budget) ::timeout)]
    (if (= r ::timeout)
      (do (p/destroy-tree proc) {:timeout true})
      {:exit (:exit r) :out (:out r) :err (:err r)})))

(defn leftovers [marker]
  (let [r (p/sh "pgrep" "-f" marker)] (remove str/blank? (str/split-lines (:out r)))))

(defn check
  "The line ends in time with exit 0, prints exactly the expected lines and
  leaves no producer behind."
  [case]
  (let [marker (str "cljshpbt" (rand-int 1000000000))
        r (run (render case marker))
        want (expected case marker)
        got (if (= "(empty)" (str/trim (str (:out r)))) [] (str/split-lines (str (:out r))))]
    (or (and (not (:timeout r))
             (= 0 (:exit r))
             (= want (vec (remove str/blank? got)))
             (empty? (leftovers marker)))
        (do (when (System/getenv "PBT_DEBUG")
              (binding [*out* *err*] (prn :case case :r r :want want :left (leftovers marker))))
            false))))

(defn observe [{:keys [producer consumer]}]
  {:pair [(first producer) (first consumer)]
   :early (and (#{:yes :range} (first producer)) true)})

(deftest early-end-ends-the-pipeline
  (doseq [seed (:seeds budget)]
    (let [r (tc/quick-check (:trials budget) (prop/for-all [c g/gen-case] (check c)) :seed seed :max-size 40)]
      (is (:pass? r) (pr-str (select-keys r [:seed :shrunk]))))))
