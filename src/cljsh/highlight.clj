(ns cljsh.highlight
  "Live syntax and semantic highlighting for cljsh's line editor.
  Produces [start end sgr] spans consumed by cljsh.screen/render:
  - Command validity: bold cyan for data commands, bold green for builtins/
    executables, bold magenta for Clojure fns, red underline for unknown
  - Pipes, redirects, &&/||/; in bold yellow
  - Keywords in cyan, strings in green, numbers/sizes/durations in magenta,
    $vars in yellow, comments in dim
  - Rainbow delimiters with matching-paren highlight at cursor."
  (:require [clojure.string :as str]
            [cljsh.complete :as complete]
            [cljsh.exec :as exec]
            [cljsh.parse :as parse]
            [cljsh.state :as st]))

(def ^:private sgr-cmd-data   "\u001b[1;36m")
(def ^:private sgr-cmd-ok     "\u001b[1;32m")
(def ^:private sgr-cmd-clj    "\u001b[1;35m")
(def ^:private sgr-cmd-bad    "\u001b[31;4m")
(def ^:private sgr-op         "\u001b[1;33m")
(def ^:private sgr-kw         "\u001b[36m")
(def ^:private sgr-str        "\u001b[32m")
(def ^:private sgr-num        "\u001b[35m")
(def ^:private sgr-var        "\u001b[33m")
(def ^:private sgr-comment    "\u001b[2m")
(def ^:private sgr-match      "\u001b[1;7m")
(def ^:private rainbow        ["\u001b[33m" "\u001b[35m" "\u001b[36m" "\u001b[34m"])

(def ^:private open->close {\( \) \[ \] \{ \}})
(def ^:private close->open {\) \( \] \[ \} \{})

(defn- command-style [word values-in?]
  (cond
    (= word "?") sgr-cmd-clj
    (str/starts-with? word ":") sgr-kw
    (contains? @st/aliases word) sgr-cmd-ok
    :else
    (case (:kind (exec/resolve-command word values-in?))
      :command sgr-cmd-data
      (:shell :external) sgr-cmd-ok
      :clj-fn sgr-cmd-clj
      sgr-cmd-bad)))

(defn- num-or-unit? [s]
  (boolean (re-matches #"(?i)-?\d+(?:\.\d+)?(b|kb|mb|gb|tb|kib|mib|gib|tib|ms|s|m|h|d|w)?" s)))

(defn- delim-spans
  "Computes rainbow delimiter spans and highlights the matching pair when
  cursor is on or just after a delimiter."
  [^String buf cur clj-line?]
  (let [n (count buf)]
    (loop [i 0 stack [] spans [] pairs [] q nil]
      (if (>= i n)
        (let [hit (first (filter (fn [[a b]]
                                   (or (= cur a) (= cur b)
                                       (= cur (inc a)) (= cur (inc b))))
                                 pairs))]
          (if hit
            (let [[a b] hit]
              (into [[a (inc a) sgr-match] [b (inc b) sgr-match]]
                    (remove (fn [[s _ _]] (or (= s a) (= s b))) spans)))
            spans))
        (let [c (.charAt buf i)]
          (cond
            q (cond
                (and (= q \") (= c \\)) (recur (+ i 2) stack spans pairs q)
                (= c q) (recur (inc i) stack spans pairs nil)
                :else (recur (inc i) stack spans pairs q))
            (and clj-line? (= c \;))
            (recur (or (str/index-of buf "\n" i) n) stack spans pairs nil)
            (or (= c \") (and (not clj-line?) (= c \')))
            (recur (inc i) stack spans pairs c)
            (open->close c)
            (let [d (count stack)
                  sgr (rainbow (mod d (count rainbow)))]
              (recur (inc i) (conj stack [c i]) (conj spans [i (inc i) sgr]) pairs nil))
            (close->open c)
            (if (and (seq stack) (= (first (peek stack)) (close->open c)))
              (let [[_ open-i] (peek stack)
                    d (dec (count stack))
                    sgr (rainbow (mod d (count rainbow)))]
                (recur (inc i) (pop stack) (conj spans [i (inc i) sgr]) (conj pairs [open-i i]) nil))
              (recur (inc i) stack (conj spans [i (inc i) sgr-cmd-bad]) pairs nil))
            :else (recur (inc i) stack spans pairs nil)))))))

(defn spans
  "Returns a vector of [start end sgr] spans for buffer `buf` with optional
  cursor position `cur`."
  ([buf] (spans buf -1))
  ([^String buf cur]
   (if (str/blank? buf)
     []
     (let [n (count buf)
           clj-line? (= :clj (parse/classify buf))
           dspans (delim-spans buf cur clj-line?)]
       (loop [i 0 cmd-pos? (not clj-line?) values-in? false out (transient dspans)]
         (if (>= i n)
           (persistent! out)
           (let [c (.charAt buf i)
                 nxt (when (< (inc i) n) (.charAt buf (inc i)))]
             (cond
               (Character/isWhitespace c)
               (recur (inc i) cmd-pos? values-in? out)

               ;; Comment
               (or (and clj-line? (= c \;))
                   (and (not clj-line?) (= c \#) (not (#{\( \{} nxt))
                        (or (zero? i) (Character/isWhitespace (.charAt buf (dec i))))))
               (let [e (or (str/index-of buf "\n" i) n)]
                 (recur e cmd-pos? values-in? (conj! out [i e sgr-comment])))

               ;; Quoted strings
               (or (= c \") (and (not clj-line?) (= c \')))
               (let [e (loop [k (inc i)]
                         (cond (>= k n) n
                               (and (= c \") (= \\ (.charAt buf k))) (recur (+ k 2))
                               (= c (.charAt buf k)) (inc k)
                               :else (recur (inc k))))]
                 (recur e false values-in? (conj! out [i e sgr-str])))

               ;; Shell operators
               (and (not clj-line?) (= c \|))
               (let [is-or? (= nxt \|)
                     e (if is-or? (+ i 2) (inc i))]
                 (recur e true (if is-or? false true) (conj! out [i e sgr-op])))

               (and (not clj-line?) (or (and (= c \&) (#{\& \>} nxt)) (= c \;) (= c \&)))
               (let [e (if (and (= c \&) (#{\& \>} nxt)) (+ i 2) (inc i))]
                 (recur e true false (conj! out [i e sgr-op])))

               (and (not clj-line?) (#{\> \<} c))
               (let [e (if (or (= nxt \>) (= nxt \=) (= nxt \&)) (+ i 2) (inc i))]
                 (recur e false values-in? (conj! out [i e sgr-op])))

               ;; Delimiters (already colored by delim-spans)
               (#{\( \) \[ \] \{ \}} c)
               (recur (inc i) false values-in? out)

               ;; Shell variable $FOO
               (and (not clj-line?) (= c \$))
               (let [e (loop [k (inc i)]
                         (if (and (< k n) (let [d (.charAt buf k)]
                                            (or (Character/isLetterOrDigit d) (#{\_ \? \{ \}} d))))
                           (recur (inc k)) k))]
                 (recur e false values-in? (conj! out [i e sgr-var])))

               ;; Word / token
               :else
               (let [e (loop [k i]
                         (if (and (< k n)
                                  (let [d (.charAt buf k)]
                                    (not (or (Character/isWhitespace d)
                                             (#{\( \) \[ \] \{ \} \" \' \| \; \& \> \<} d)))))
                           (recur (inc k)) k))
                     e (max e (inc i))
                     w (subs buf i e)
                     sgr (cond
                           (str/starts-with? w ":") sgr-kw
                           (num-or-unit? w) sgr-num
                           cmd-pos? (command-style w values-in?)
                           (and clj-line? (pos? i) (= \( (.charAt buf (dec i)))) sgr-cmd-clj
                           :else nil)]
                 (recur e false values-in? (if sgr (conj! out [i e sgr]) out)))))))))))

(defn schema-hint
  "When the cursor is in a pipeline stage with a known incoming schema,
  returns a dimmed 1-line hint string like `keys: :name :type :size ...`."
  [^String buf cur]
  (when-let [ks (and (not (str/blank? buf)) (complete/input-keys buf (min cur (count buf))))]
    (when (seq ks)
      (str "\u001b[2mkeys: " (str/join " " (map str ks)) "\u001b[0m"))))
