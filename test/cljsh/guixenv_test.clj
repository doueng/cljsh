(ns cljsh.guixenv-test
  (:require [clojure.test :refer [deftest is]]
            [babashka.fs :as fs]
            [cljsh.guixenv :as g]))

(deftest stripped-env-gets-the-session-vars
  (let [home (str (fs/create-temp-dir {:prefix "cljsh-home-"}))]
    (try
      (fs/create-dirs (str home "/.guix-home"))
      (spit (str home "/.guix-home/setup-environment")
            "export SSL_CERT_FILE=/certs.pem\nexport CLJSH_KEPT=new\nexport CLJSH_ADDED=yes\n")
      (let [env {"HOME" home "PATH" (System/getenv "PATH") "CLJSH_KEPT" "old"}
            a (atom env)]
        (is (g/stripped? env))
        (is (pos? (g/load! a)))
        (is (= "/certs.pem" (get @a "SSL_CERT_FILE")))
        (is (= "yes" (get @a "CLJSH_ADDED")))
        (is (= "old" (get @a "CLJSH_KEPT")) "what is set stays")
        (is (not (g/stripped? @a)))
        (is (nil? (g/load! a)) "a full env is left alone"))
      (finally (fs/delete-tree home)))))
