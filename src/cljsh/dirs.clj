(ns cljsh.dirs
  "The folder history, as fish keeps it: cd pushes the folder you leave onto
  the back list and clears the forward one; prevd (Ctrl+O at an empty prompt)
  and nextd (Tab there) walk them. Pure functions on {:cwd :back :fwd};
  cljsh.exec applies them. Also .. and ... (your fish dotdot abbreviation)
  and z, through zoxide."
  (:require [clojure.string :as str]))

(def ^:private keep-dirs 25)

(defn visit
  "d after changing to folder to."
  [{:keys [cwd back] :as d} to]
  (if (= to cwd)
    d
    (assoc d :cwd to :back (vec (take-last keep-dirs (conj (vec back) cwd))) :fwd [])))

(defn prev
  "d one folder back, or nil when there is none."
  [{:keys [cwd back fwd]}]
  (when (seq back)
    {:cwd (peek back) :back (pop back) :fwd (conj (vec fwd) cwd)}))

(defn next
  "d one folder forward, or nil when there is none."
  [{:keys [cwd back fwd]}]
  (when (seq fwd)
    {:cwd (peek fwd) :back (conj (vec back) cwd) :fwd (pop fwd)}))

(defn dots
  "The folder .. or ... or more dots climbs to: one level per dot after the
  first; nil when word is not only dots."
  [word]
  (when (re-matches #"\.\.+" word)
    (str/join "/" (repeat (dec (count word)) ".."))))
