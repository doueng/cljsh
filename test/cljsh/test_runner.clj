(ns cljsh.test-runner
  (:require [clojure.test :as t]))

(def test-nses '[cljsh.parse-test cljsh.exec-test cljsh.builtins-test cljsh.parse-property-test cljsh.prompt-test cljsh.table-test cljsh.guixenv-test cljsh.dirs-test cljsh.resume-test cljsh.history-test cljsh.parinfer-test cljsh.stream-test cljsh.complete-test cljsh.std-test cljsh.help-test cljsh.errors-test cljsh.keys-test cljsh.edit-test cljsh.edit-property-test cljsh.pipeline-property-test cljsh.aliases-test cljsh.upgrades-test cljsh.upgrades-property-test])

(defn -main [& args]
  (let [nses (if (seq args) (map symbol args) test-nses)]
    (apply require nses)
    (let [{:keys [fail error]} (apply t/run-tests nses)]
      (shutdown-agents)
      (System/exit (if (zero? (+ fail error)) 0 1)))))
