(ns cljsh.guixenv
  "A cljsh started from a stripped environment, such as a Rex pane whose
  server was autostarted, lacks the Guix session's variables: no
  SSL_CERT_FILE, so git and jj fail certificate checks. As a fish config on
  Guix commonly does, cljsh then loads what /etc/profile and Guix Home set, keeping
  what is already set."
  (:require [babashka.process :as p]
            [clojure.string :as str]))

(def ^:private skip #{"SHLVL" "_" "PWD" "OLDPWD"})

(defn stripped?
  "Whether env lacks the session's variables and Guix Home can give them."
  [env]
  (and (not (contains? env "SSL_CERT_FILE"))
       (.canRead (java.io.File. (str (get env "HOME") "/.guix-home/setup-environment")))))

(defn session-vars
  "The variables /etc/profile and Guix Home's setup-environment set that env
  lacks."
  [env]
  (let [home (get env "HOME")
        r (p/sh {:env (assoc env "HOME_ENVIRONMENT" (str home "/.guix-home")) :err :string}
                "bash" "-c" "[ -r /etc/profile ] && . /etc/profile; . \"$HOME_ENVIRONMENT/setup-environment\"; env -0")]
    (into {} (for [kv (str/split (:out r) #"\u0000")
                   :let [[k v] (str/split kv #"=" 2)]
                   :when (and v (re-matches #"[A-Za-z_][A-Za-z0-9_]*" k) (not (skip k)) (not (contains? env k)))]
               [k v]))))

(defn load!
  "Adds the session's variables to state env when it was stripped."
  [env-atom]
  (when (stripped? @env-atom)
    (let [vars (session-vars @env-atom)]
      (swap! env-atom #(merge vars %))
      (count vars))))
