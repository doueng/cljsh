(ns cljsh.keymap
  "The keymap: src/cljsh/keymap.edn, with ~/.config/cljsh/keymap.edn merged
  over it. A binding maps a key (cljsh.keys) to a cljsh action, a keyword,
  or to a JLine widget, a string."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [cljsh.keys :as keys]
            [cljsh.state :as st]))

(def glue-actions
  "Actions cljsh.repl does itself, outside cljsh.edit: they need the terminal."
  {:clear-screen "clear the screen and redraw the prompt"
   :edit-in-editor "edit the line in $VISUAL or $EDITOR"
   :nothing "do nothing (Alt+Space is the Rex prefix)"})

(defn user-file []
  (str (or (get @st/env "XDG_CONFIG_HOME") (str (st/home) "/.config")) "/cljsh/keymap.edn"))

(defn defaults [] (edn/read-string (slurp (io/resource "cljsh/keymap.edn"))))

(defn merge-keymaps
  "m2 over m1: the tables by key, a nil value removing the key."
  [m1 m2]
  (reduce-kv (fn [acc k v]
               (if (map? v)
                 (assoc acc k (reduce-kv (fn [t key a] (if (nil? a) (dissoc t key) (assoc t key a)))
                                         (get acc k {}) v))
                 (assoc acc k v)))
             m1 m2))

(defn check
  "The bindings of keymap km in table tbl, as [canonical-key action], with a
  problem string for each binding that cannot be used. known? says whether a
  keyword action exists."
  [km tbl known?]
  (reduce-kv (fn [acc k a]
               (let [ck (try (keys/canonical k) (catch Exception e (ex-message e)))]
                 (cond
                   (not (try (keys/sequences k) (catch Exception _ nil))) (update acc :problems conj (str "keymap: " ck))
                   (and (keyword? a) (not (known? a))) (update acc :problems conj (str "keymap: " k ": unknown action " a))
                   (not (or (keyword? a) (string? a))) (update acc :problems conj (str "keymap: " k ": " (pr-str a) " is not an action"))
                   :else (update acc :bindings conj [ck a]))))
             {:bindings [] :problems []}
             (get km tbl)))

(defn load-keymap
  "The defaults with the user's keymap file over them, and any problems reading it."
  []
  (let [f (io/file (user-file))]
    (if (.exists f)
      (try {:keymap (merge-keymaps (defaults) (edn/read-string (slurp f)))}
           (catch Exception e {:keymap (defaults) :problems [(str (user-file) ": " (ex-message e))]}))
      {:keymap (defaults)})))

(defn prepare
  "The keymap ready to bind: {:editing-mode, :insert and :normal as [[key
  action sequences] ...], :problems}. Pure work, so cljsh.main runs it on a
  thread of its own while the terminal is built."
  []
  (let [{:keys [keymap problems]} (load-keymap)
        any (constantly true)
        tables (into {} (for [tbl [:insert :normal]] [tbl (check keymap tbl any)]))]
    {:editing-mode (:editing-mode keymap)
     :insert (vec (for [[k a] (:bindings (:insert tables))] [k a (keys/sequences k)]))
     :normal (vec (for [[k a] (:bindings (:normal tables))] [k a (keys/sequences k)]))
     :problems (into (vec problems) (mapcat :problems (vals tables)))}))
