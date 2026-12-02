(ns cljsh.gens.pipeline
  "Generators for two-stage pipelines across cljsh's value-to-bytes boundary
  (test.check style; the properties are in cljsh.pipeline-property-test).
  gen-case yields {:producer [kind n] :consumer [kind k]}: producer :yes
  (endless program), :seq n (n lines from a program), :range (endless value),
  :range-n n (n values); consumer :head k (a program that stops after k
  lines) or :take k (Clojure). Clojure into Clojure crosses no boundary and
  is left out."
  (:require [clojure.test.check.generators :as gen]))

(def gen-producer
  (gen/one-of [(gen/return [:yes nil]) (gen/fmap (fn [n] [:seq n]) (gen/choose 0 40))
               (gen/return [:range nil]) (gen/fmap (fn [n] [:range-n n]) (gen/choose 0 40))]))

(def gen-consumer
  (gen/let [kind (gen/elements [:head :take]) k (gen/choose 0 30)] [kind k]))

(def gen-case
  (gen/such-that (fn [{:keys [producer consumer]}]
                   (not (and (#{:range :range-n} (first producer)) (= :take (first consumer)))))
                 (gen/let [p gen-producer c gen-consumer] {:producer p :consumer c})
                 100))
