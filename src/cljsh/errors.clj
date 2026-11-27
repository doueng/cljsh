(ns cljsh.errors
  "How an error reads: one line of what went wrong, the line you typed with
  a caret under the part at fault when it is known, a did-you-mean for a
  mistyped command or symbol, and the root cause of a wrapped exception."
  (:require [clojure.string :as str]
            [cljsh.state :as st]))

(defn distance
  "Edit distance between a and b (insertions, deletions, substitutions,
  and swapping two neighbours), up to limit; limit+1 when more."
  [^String a ^String b limit]
  (let [n (count a) m (count b)]
    (if (> (Math/abs (- n m)) limit)
      (inc limit)
      (let [d (make-array Long/TYPE (inc n) (inc m))]
        (doseq [i (range (inc n))] (aset d i 0 (long i)))
        (doseq [j (range (inc m))] (aset d 0 j (long j)))
        (doseq [i (range 1 (inc n)) j (range 1 (inc m))]
          (let [cost (if (= (.charAt a (dec i)) (.charAt b (dec j))) 0 1)
                v (min (inc (aget d (dec i) j)) (inc (aget d i (dec j))) (+ cost (aget d (dec i) (dec j))))
                v (if (and (> i 1) (> j 1) (= (.charAt a (dec i)) (.charAt b (- j 2))) (= (.charAt a (- i 2)) (.charAt b (dec j))))
                    (min v (inc (aget d (- i 2) (- j 2))))
                    v)]
            (aset d i j (long v))))
        (min (aget d n m) (inc limit))))))

(defn suggest
  "The closest names to word, at most 3: within 1 edit for short words, 2
  for longer ones."
  [word names]
  (let [limit (if (<= (count word) 4) 1 2)]
    (->> (distinct names)
         (keep (fn [n] (let [k (distance word n limit)] (when (and (<= k limit) (not= n word)) [k n]))))
         (sort)
         (map second)
         (take 3))))

(defn- command-names []
  (concat (keys @st/commands) (keys @st/aliases)
          @(requiring-resolve 'cljsh.exec/shell-builtins)
          ((requiring-resolve 'cljsh.complete/executables))))

(defn- symbol-names []
  (let [u (the-ns 'user)]
    (concat (map str (keys (ns-map u)))
            (for [[a n] (ns-aliases u) s (keys (ns-publics n))] (str a "/" s)))))

(defn- word-at
  "Start of word in line as a whole word, or nil."
  [^String line ^String word]
  (when (and line word (seq word))
    (some (fn [m] (let [i (.start ^java.util.regex.Matcher m)] i))
          (let [mt (re-matcher (re-pattern (str "(?<![^\\s|(;&^])" (java.util.regex.Pattern/quote word) "(?![^\\s|);&])")) line)]
            (when (.find mt) [mt])))))

(defn- root-cause [^Throwable e]
  (loop [e e] (if-let [c (.getCause e)] (if (= c e) e (recur c)) e)))

(defn- caret-lines
  "The typed line and a caret under [start, start+len), when the line is
  one line; nil otherwise."
  [^String line start len style]
  (when (and line start (not (str/includes? line "\n")) (<= 0 start (count line)))
    [(str "  " line)
     (str "  " (apply str (repeat start \space)) (style "31" (apply str (repeat (max 1 len) \^))))]))

(defn render
  "The lines that show e, thrown by line (the text typed, or nil). color
  styles them for a terminal."
  [^Throwable e line color]
  (let [style (fn [code s] (if color (str "\u001b[" code "m" s "\u001b[0m") s))
        d (ex-data e)
        msg (if (instance? InterruptedException e) "interrupted" (or (ex-message e) (str (class e))))
        ;; A command line's word that is not a command.
        [_ missing] (re-find #"^(\S+): command not found$" msg)
        ;; SCI: an unknown symbol, with its place in the form.
        [_ unresolved] (re-find #"(?:Unable to resolve symbol|Could not resolve symbol): (\S+)" msg)
        col (when (and (= :sci/error (:type d)) (= 1 (:line d))) (some-> (:column d) dec))
        start (cond missing (word-at line missing)
                    unresolved (or (word-at line unresolved) col)
                    (:cmd d) (word-at line (str (:cmd d)))
                    :else col)
        len (count (or missing unresolved (some-> (:cmd d) str) ""))
        sugg (cond missing (suggest missing (concat (command-names) (symbol-names)))
                   unresolved (suggest unresolved (symbol-names)))
        cause (root-cause e)
        shown-data (when (and d (not (:exit d)))
                     (not-empty (into {} (remove (fn [[_ v]] (and (or (string? v) (number? v) (keyword? v))
                                                                        (str/includes? msg (if (keyword? v) (name v) (str v))))))
                                        (dissoc d :type :sci/error :file :line :column :phase :cmd :exit))))]
    (remove nil?
            (concat
             [(str (style "31" "error:") " " msg (when shown-data (str " " (pr-str shown-data))))]
             (caret-lines line start len style)
             [(when (seq sugg) (str "  " (style "2" (str "did you mean " (str/join ", " sugg) "?"))))
              (when (and (not= cause e) (ex-message cause) (not= (ex-message cause) msg))
                (str "  " (style "2" (str "caused by " (.getSimpleName (class cause)) ": " (ex-message cause)))))]))))
