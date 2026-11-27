(ns cljsh.resume-test
  (:require [clojure.test :refer [deftest is]]
            [cljsh.resume :as resume]
            [cljsh.state :as st]))

(def tok "abcdefghijklmnopqrstuvwxyz012345")

(deftest sequence-matches-the-shared-encoder
  ;; The same bytes as desktop/lib/resume.clj in ~/guix for this report.
  (is (= "\u001b]7577;pid=42:time=1700000000:argv=Y2xqc2g=:cwd=L2hvbWUveA==:mac=e3e815cc45e61d6420036b5dd70e5a87e89ff0a6ffc79366f3e87f05f2a38434\u001b\\"
         (resume/sequence-for {:pid 42 :time 1700000000 :argv ["cljsh"] :cwd "/home/x"} tok)))
  (is (nil? (resume/sequence-for {:pid 42 :time 1 :argv ["cljsh"] :cwd "/a\nb"} tok)))
  (is (nil? (resume/sequence-for {:pid 42 :time 1 :argv ["cljsh"] :cwd "relative"} tok))))

(deftest reports-only-in-a-rex-pane-and-on-change
  (let [env @st/env cwd @st/cwd]
    (try
      (swap! st/env dissoc "OSC7577_TOKEN")
      (is (nil? (resume/report true)))
      (swap! st/env assoc "OSC7577_TOKEN" tok)
      (reset! st/cwd "/tmp/a")
      (is (some? (resume/report false)))
      (is (nil? (resume/report false)) "same folder, nothing ran")
      (is (some? (resume/report true)) "a line ran: report again")
      (reset! st/cwd "/tmp/b")
      (is (some? (resume/report false)) "new folder")
      (finally (reset! st/env env) (reset! st/cwd cwd)))))
