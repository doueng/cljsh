(ns cljsh.complete
  "Tab completion and syntax colours. Completion offers commands in
  command position, keywords of the last value after :, Clojure symbols
  inside forms, and paths everywhere else."
  (:require [clojure.string :as str]
            [cljsh.exec :as exec]
            [cljsh.parse :as parse]
            [cljsh.state :as st])
  (:import [org.jline.reader Candidate ParsedLine]
           [org.jline.utils AttributedString AttributedStringBuilder AttributedStyle]))

;; ------------------------------------------------------------ candidates

(defonce ^:private exe-cache (atom nil))

(defn executables
  "Names of the programs on PATH (cached per PATH)."
  []
  (let [path (get @st/env "PATH" "")]
    (if (= path (first @exe-cache))
      (second @exe-cache)
      (let [names (into (sorted-set)
                        (mapcat (fn [d] (let [f (java.io.File. ^String d)]
                                          (when (.isDirectory f)
                                            (for [^java.io.File x (.listFiles f) :when (.canExecute x)] (.getName x))))))
                        (str/split path #":"))]
        (reset! exe-cache [path names])
        names))))

(defn command-names []
  (concat (keys @st/commands) exec/shell-builtins (keys @st/aliases) (executables)))

(defn- in-form?
  "True when position i of line is inside a Clojure form."
  [^String line i]
  (or (= :clj (parse/classify line))
      (let [s (subs line 0 (min i (count line)))]
        (not (parse/clj-balanced? (str/replace s #"^[^(\[{]*" ""))))))

(defn- command-position?
  "True when the word before i starts a pipeline stage."
  [^String line i]
  (let [before (str/trimr (subs line 0 (min i (count line))))
        before (str/replace before #"\S+$" "")]
    (or (str/blank? before) (re-find #"(\||&&|\|\||;)\s*$" before))))

(defn- value-keywords []
  (let [v (some-> (ns-resolve (the-ns 'user) '*1) deref)
        maps (cond (map? v) [v]
                   (or (seq? v) (sequential? v)) (filter map? (take 50 v))
                   :else [])]
    (distinct (mapcat keys maps))))

(defn- symbols []
  (let [u (the-ns 'user)]
    (concat (map str (keys (ns-map u)))
            (for [[a n] (ns-aliases u) s (keys (ns-publics n))] (str a "/" s))
            ["def" "if" "do" "let" "fn" "loop" "recur" "quote" "try" "catch" "finally" "throw"])))

(defn path-candidates
  "Completions of word as a path, relative to the working directory."
  [word]
  (let [expanded (cond (= word "~") (str (st/home) "/")
                       (str/starts-with? word "~/") (str (st/home) (subs word 1))
                       :else word)
        slash (str/last-index-of expanded "/")
        dir-part (if slash (subs expanded 0 (inc slash)) "")
        shown-dir (if slash (subs word 0 (inc (str/last-index-of word "/"))) "")
        prefix (if slash (subs expanded (inc slash)) expanded)
        dir (java.io.File. ^String (st/resolve-path (if (= "" dir-part) "." dir-part)))]
    (for [n (sort (or (seq (.list dir)) []))
          :when (str/starts-with? n prefix)
          :when (or (str/starts-with? prefix ".") (not (str/starts-with? n ".")))
          :let [d? (.isDirectory (java.io.File. dir ^String n))]]
      {:value (str shown-dir n (when d? "/")) :display (str n (when d? "/")) :complete (not d?)})))

(defn candidates
  "Completion maps {:value :display :group :complete} for the word at
  cursor in line."
  [line cursor word]
  (cond
    (str/starts-with? word ":")
    (for [k (value-keywords) :let [s (str k)] :when (str/starts-with? s word)] {:value s :group "keys"})
    (in-form? line cursor)
    (for [s (distinct (symbols)) :when (str/starts-with? s word)] {:value s :group "clojure"})
    (and (command-position? line cursor) (not (str/includes? word "/")))
    (for [c (distinct (command-names)) :when (str/starts-with? c word)] {:value c :group "commands"})
    :else (path-candidates word)))

(defn complete [_reader ^ParsedLine pl ^java.util.List out]
  (let [line (.line pl) cursor (.cursor pl) word (subs (.word pl) 0 (.wordCursor pl))]
    (doseq [{:keys [value display group complete]} (take 2000 (candidates line cursor word))]
      (.add out (Candidate. value (or display value) group nil nil nil (if (nil? complete) true complete))))))

;; ------------------------------------------------------------ highlighting

(def ^:private s-cmd (.foreground AttributedStyle/DEFAULT AttributedStyle/GREEN))
(def ^:private s-bad (.foreground AttributedStyle/DEFAULT AttributedStyle/RED))
(def ^:private s-str (.foreground AttributedStyle/DEFAULT AttributedStyle/YELLOW))
(def ^:private s-kw (.foreground AttributedStyle/DEFAULT AttributedStyle/CYAN))
(def ^:private s-num (.foreground AttributedStyle/DEFAULT AttributedStyle/MAGENTA))
(def ^:private s-op (.bold AttributedStyle/DEFAULT))
(def ^:private s-dim (.faint AttributedStyle/DEFAULT))
(def ^:private s-var (.foreground AttributedStyle/DEFAULT AttributedStyle/BLUE))

(defn- clj-spans
  "Style spans [start end style] for Clojure text s beginning at offset."
  [^String s offset]
  (let [n (count s)]
    (loop [i 0 acc []]
      (if (>= i n)
        acc
        (let [c (.charAt s i)]
          (cond
            (= c \") (let [e (loop [k (inc i)] (cond (>= k n) n (= \\ (.charAt s k)) (recur (+ k 2)) (= \" (.charAt s k)) (inc k) :else (recur (inc k))))
                           e (min e n)]
                       (recur e (conj acc [(+ offset i) (+ offset e) s-str])))
            (= c \;) (recur n (conj acc [(+ offset i) (+ offset n) s-dim]))
            (= c \:) (let [e (loop [k (inc i)] (if (and (< k n) (not (re-matches #"[\s()\[\]{}\",]" (str (.charAt s k))))) (recur (inc k)) k))]
                       (recur e (conj acc [(+ offset i) (+ offset e) s-kw])))
            (and (Character/isDigit c) (or (zero? i) (re-matches #"[\s(\[{]" (str (.charAt s (dec i))))))
            (let [e (loop [k i] (if (and (< k n) (re-matches #"[0-9.xXa-fA-FNM/]" (str (.charAt s k)))) (recur (inc k)) k))]
              (recur e (conj acc [(+ offset i) (+ offset e) s-num])))
            (#{\( \) \[ \] \{ \}} c) (recur (inc i) (conj acc [(+ offset i) (+ offset i 1) s-dim]))
            :else (recur (inc i) acc)))))))

(defn- known-command? [w]
  (or (contains? @st/commands w) (exec/shell-builtins w) (contains? @st/aliases w)
      (str/starts-with? w "^")
      (some? (exec/which w))
      (let [v (try (ns-resolve (the-ns 'user) (symbol w)) (catch Exception _ nil))] (and v (fn? @v)))))

(defn- shell-spans [^String line]
  (let [toks (try (parse/tokenize line) (catch Exception _ nil))]
    (loop [[t & ts] toks cmd-pos true acc []]
      (if (nil? t)
        acc
        (if (:op t)
          (recur ts (contains? #{:pipe :and :or :seq :bg} (:op t)) (conj acc [(:start t) (:end t) s-op]))
          (let [w (:word t)
                parts-spans (mapcat (fn [p] nil) w)
                txt (subs line (:start t) (:end t))
                clj (when (and (= 1 (count w)) (:clj (first w))) (clj-spans txt (:start t)))
                assign? (and cmd-pos (re-matches #"[A-Za-z_][A-Za-z0-9_]*=.*" txt))
                style (cond clj nil
                            assign? s-var
                            cmd-pos (if (known-command? txt) s-cmd s-bad)
                            (re-find #"^['\"]" txt) s-str
                            (str/starts-with? txt "$") s-var
                            :else nil)]
            (recur ts (and cmd-pos assign?)
                   (cond-> (into acc clj) style (conj [(:start t) (:end t) style])))))))))

(defn spans [^String line]
  (case (parse/classify line)
    :clj (clj-spans line 0)
    :shell (shell-spans line)
    []))

(defn highlight ^AttributedString [^String line]
  (let [sb (AttributedStringBuilder.)
        sp (sort-by first (spans line))]
    (loop [i 0 [[s e style] & more] sp]
      (cond
        (nil? s) (do (.append sb (subs line (min i (count line)))) (.toAttributedString sb))
        (< s i) (recur i more)
        :else (do (.append sb (subs line i s))
                  (.styled sb ^AttributedStyle style ^CharSequence (subs line s (min e (count line))))
                  (recur (min e (count line)) more))))))
