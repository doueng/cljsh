(ns cljsh.history
  "The lines you ran, oldest first, for Up and Down prefix search
  (cljsh.edit), Ctrl+R, autosuggestions and the history built-in. The file
  keeps JLine's format, millis:line with newlines and backslashes escaped,
  so the history JLine wrote before still loads; each line run is appended."
  (:require [clojure.string :as str]
            [cljsh.state :as st]))

(def max-lines "Lines kept, as JLine's HISTORY_SIZE was." 10000)

(defn file [] (st/history-file))

(defn- unescape
  "JLine writes a newline as \\n and a backslash as \\\\."
  [^String s]
  (let [sb (StringBuilder.) n (count s)]
    (loop [i 0]
      (if (>= i n)
        (str sb)
        (let [c (.charAt s i)]
          (if (and (= c \\) (< (inc i) n))
            (let [d (.charAt s (inc i))]
              (.append sb (case d \n \newline \r \return d))
              (recur (+ i 2)))
            (do (.append sb c) (recur (inc i)))))))))

(defn- escape [^String s]
  (-> s (str/replace "\\" "\\\\") (str/replace "\n" "\\n") (str/replace "\r" "\\r")))

(defn entry
  "A history file line for line, run at millis."
  [millis line]
  (str millis ":" (escape line)))

(defn parse
  "The lines of a JLine history file's text: each is millis:line."
  [text]
  (vec (for [l (str/split-lines text)
             :let [[_ line] (re-matches #"(?s)\d+:(.*)" l)]
             :when line]
         (unescape line))))

(defonce ^:private entries (atom nil))

(defn lines
  "Every line in the history, oldest first."
  []
  (or @entries
      (reset! entries (let [f (java.io.File. ^String (file))]
                        (if (.exists f)
                          (let [ls (parse (slurp f))]
                            (if (> (count ls) (+ max-lines (quot max-lines 5)))
                              ;; Trimmed now and then, not at each line.
                              (let [kept (subvec ls (- (count ls) max-lines))]
                                (spit f (str (str/join "\n" (map #(entry 0 %) kept)) "\n"))
                                kept)
                              ls))
                          [])))))

(defn keep?
  "Whether line goes into the history: not blank, not starting with a
  space, not the line before it again, not prevd or nextd (Ctrl+O and Tab
  at an empty prompt), as JLine's defaults and cljsh's HISTORY_IGNORE had it."
  [line prev]
  (and (not (str/blank? line)) (not (str/starts-with? line " "))
       (not= line prev) (not (#{"prevd" "nextd"} line))))

(defn add!
  "Records a line that ran, in memory and in the file."
  [line]
  (let [hist (lines)]
    (when (keep? line (peek hist))
      (swap! entries conj line)
      (try (let [f (java.io.File. ^String (file))]
             (.mkdirs (.getParentFile f))
             (spit f (str (entry (System/currentTimeMillis) line) "\n") :append true))
           (catch Exception _ nil)))))
