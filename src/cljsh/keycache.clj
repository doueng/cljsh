(ns cljsh.keycache
  "The prepared keymap (cljsh.keymap/prepare) cached in
  $XDG_CACHE_HOME/cljsh/keymap.edn, keyed by the default and user keymap files
  and the key codec's source, so a start reads data instead of loading
  cljsh.keys and making every key's byte sequences (14 ms)."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [cljsh.state :as st]))

(defn- cache-file []
  (io/file (or (not-empty (get @st/env "XDG_CACHE_HOME")) (str (st/home) "/.cache")) "cljsh" "keymap.edn"))

(defn- user-file []
  (io/file (or (not-empty (get @st/env "XDG_CONFIG_HOME")) (str (st/home) "/.config")) "cljsh" "keymap.edn"))

(defn- stamp [r] (when r (let [f (io/file r)] [(str r) (.lastModified f) (.length f)])))

(defn cache-key []
  (let [u (user-file)]
    (hash [(stamp (io/resource "cljsh/keymap.edn")) (stamp (io/resource "cljsh/keys.clj"))
           (stamp (io/resource "cljsh/keymap.clj")) (when (.exists u) (slurp u))])))

(defn prepared
  "cljsh.keymap/prepare's result, from the cache when it is current."
  []
  (let [k (cache-key)
        f (cache-file)
        hit (when (.exists f) (try (let [c (edn/read-string (slurp f))] (when (= k (:key c)) (:prepared c)))
                                   (catch Exception _ nil)))]
    (or hit
        (let [p ((requiring-resolve 'cljsh.keymap/prepare))]
          (when (empty? (:problems p))
            (try (io/make-parents f) (spit f (pr-str {:key k :prepared p})) (catch Exception _ nil)))
          p))))
