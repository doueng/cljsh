(ns cljsh.history
  "The lines you ran, oldest first, for Up and Down prefix search and the
  history built-in. JLine keeps its own history for Ctrl+R and writes it to
  the file, but bb does not let code call JLine's History, so cljsh reads
  that file once, on first use, and then appends each line it runs."
  (:require [clojure.string :as str]
            [cljsh.state :as st]))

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
                        (if (.exists f) (parse (slurp f)) [])))))

(defn add!
  "Records a line that ran. Before the first read the file has it already."
  [line]
  (when (and @entries (not (str/blank? line)) (not= line (peek @entries)))
    (swap! entries conj line)))

(defn search
  "The next history line, from index idx going :up (older) or :down,
  that starts with prefix and is not skip: [index line], or nil."
  [hist prefix skip idx dir]
  (let [idxs (if (= dir :up) (range (dec idx) -1 -1) (range (inc idx) (count hist)))]
    (first (for [i idxs :let [e (nth hist i)]
                 :when (and (str/starts-with? e prefix) (not= e skip))]
             [i e]))))
