(ns cljsh.keys
  "Keys by name, as Rex and fish name them (ctrl+a, alt+., shift+enter, ctrl+x
  ctrl+e), and the bytes a terminal sends for them. Terminals disagree:
  legacy xterm sends a control byte for Ctrl and ESC before the key for Alt,
  xterm's modifyOtherKeys sends CSI 27;m;code~, and the kitty keyboard
  protocol (CSI u) sends CSI code;m u. sequences gives every form, so one
  binding works in all of them; decode reads one back. Rex in its default
  mode sends Shift+Enter as CSI 27;2;13~ and Alt+Up as CSI 1;3A."
  (:require [clojure.string :as str]))

(def ^:private esc "\u001b")
(def ^:private csi (str esc "["))

;; Named keys: their legacy bytes, their CSI u code, and for cursor keys the
;; final byte (CSI 1;m A) or the number of a CSI n~ key.
(def ^:private named
  {"enter" {:bytes "\r" :code 13}
   "tab" {:bytes "\t" :code 9}
   "backspace" {:bytes "\u007f" :code 127}
   "escape" {:bytes esc :code 27}
   "space" {:bytes " " :code 32}
   "up" {:final "A"} "down" {:final "B"} "right" {:final "C"} "left" {:final "D"}
   "home" {:final "H"} "end" {:final "F"}
   "insert" {:tilde 2} "delete" {:tilde 3} "pageup" {:tilde 5} "pagedown" {:tilde 6}})

(def named-keys (set (keys named)))

(defn parse-chord
  "{:key :ctrl :alt :shift} of a chord such as ctrl+a, alt+. or shift+enter.
  A key is a named key or one character; a shifted letter is its capital."
  [chord]
  (let [chord (str/lower-case chord)
        [mods key] (if (str/ends-with? chord "++")
                     [(str/split (subs chord 0 (- (count chord) 2)) #"\+") "+"]
                     (let [ps (str/split chord #"\+")] [(butlast ps) (last ps)]))
        k (reduce (fn [k m] (case m "ctrl" (assoc k :ctrl true) ("alt" "meta" "m") (assoc k :alt true)
                                  "shift" (assoc k :shift true)                                   (throw (ex-info (str "unknown modifier " m " in " chord) {:chord chord}))))
                  {:key key} (remove empty? mods))]
    (when-not (or (named (:key k)) (= 1 (count (:key k))))
      (throw (ex-info (str "unknown key " (:key k) " in " chord) {:chord chord})))
    k))

(defn parse
  "The chords of a key sequence: ctrl+x ctrl+e is two."
  [s]
  (mapv parse-chord (str/split (str/trim s) #"\s+")))

(defn chord-name
  "The canonical name of a chord: modifiers in the order ctrl, alt, shift."
  [{:keys [key ctrl alt shift]}]
  (str (when ctrl "ctrl+") (when alt "alt+") (when shift "shift+") key))

(defn- modifier [{:keys [ctrl alt shift]}]
  (+ 1 (if shift 1 0) (if alt 2 0) (if ctrl 4 0)))

(defn- ctrl-byte
  "The C0 byte Ctrl+c sends in legacy mode, or nil."
  [c]
  (let [c (Character/toLowerCase (char c))]
    (cond (<= (int \a) (int c) (int \z)) (str (char (- (int c) 96)))
          (= c \space) (str (char 0))
          (= c \[) esc
          (= c \\) (str (char 28))
          (= c \]) (str (char 29))
          (= c \^) (str (char 30))
          (= c \_) (str (char 31))
          (= c \/) (str (char 31))
          (= c \?) (str (char 127)))))

(defn chord-sequences
  "Every byte sequence a terminal may send for one chord."
  [{:keys [key ctrl alt shift] :as k}]
  (let [m (modifier k)
        n (named key)]
    (set
     (remove nil?
             (cond
               (:final n) (concat [(when (= m 1) (str csi (:final n)))
                                   (when (= m 1) (str esc "O" (:final n)))
                                   (when (> m 1) (str csi "1;" m (:final n)))]
                                  ;; Alt as an ESC prefix on the plain key
                                  (when (and alt (not ctrl) (not shift))
                                    [(str esc csi (:final n)) (str esc esc "O" (:final n))]))
               (:tilde n) [(str csi (:tilde n) (if (> m 1) (str ";" m) "") "~")]
               :else
               (let [code (or (:code n) (int (Character/toLowerCase (char (first key)))))
                     plain (or (:bytes n) key)
                     shifted (when (and shift (not n)) (str/upper-case key))
                     legacy (cond
                              (and (not ctrl) (not alt) (not shift)) plain
                              (and (not ctrl) (not alt) shift) (or shifted (when (= key "tab") (str csi "Z")))
                              (and ctrl (not shift) (not n)) (ctrl-byte (first key))
                              (and ctrl (not shift) (= key "space")) (str (char 0))
                              (and ctrl (= key "backspace")) "\b"
                              :else nil)
                     alt-legacy (when alt
                                  (let [base (chord-sequences (assoc k :alt false))]
                                    (for [b base :when (and (not (str/starts-with? b csi)) (not= b esc))]
                                      (str esc b))))]
                 (concat [(when-not alt legacy)]
                         alt-legacy
                         [(when (or (> m 1) n) (str csi code (when (> m 1) (str ";" m)) "u"))
                          (when (> m 1) (str csi "27;" m ";" code "~"))])))))))

(defn sequences
  "Every byte sequence for a key sequence such as ctrl+x ctrl+e."
  [s]
  (reduce (fn [acc chord] (set (for [a acc b (chord-sequences chord)] (str a b))))
          #{""} (parse s)))

(def ^:private finals (into {} (for [[k {:keys [final]}] named :when final] [final k])))
(def ^:private tildes (into {} (for [[k {:keys [tilde]}] named :when tilde] [tilde k])))
(def ^:private codes (into {} (for [[k {:keys [code]}] named :when code] [code k])))

(defn- mods-of [m]
  (let [b (dec m)]
    (cond-> {} (bit-test b 0) (assoc :shift true) (bit-test b 1) (assoc :alt true) (bit-test b 2) (assoc :ctrl true))))

(defn- code-key [code]
  (or (codes code) (str (char code))))

(defn decode
  "The canonical chord name of one terminal sequence, or nil. Legacy bytes that
  two keys share decode to the plainer one: \\t is tab, not ctrl+i."
  [^String s]
  (let [one (fn [s]
              (or
               (when-let [[_ m f] (re-matches #"\u001b\[(?:1;(\d+))?([ABCDHF])" s)]
                 (merge {:key (finals f)} (when m (mods-of (parse-long m)))))
               (when-let [[_ f] (re-matches #"\u001bO([ABCDHF])" s)] {:key (finals f)})
               (when-let [[_ n m] (re-matches #"\u001b\[(\d+)(?:;(\d+))?~" s)]
                 (when-let [k (tildes (parse-long n))] (merge {:key k} (when m (mods-of (parse-long m))))))
               (when-let [[_ c m] (re-matches #"\u001b\[(\d+)(?:;(\d+))?u" s)]
                 (merge {:key (code-key (parse-long c))} (when m (mods-of (parse-long m)))))
               (when-let [[_ m c] (re-matches #"\u001b\[27;(\d+);(\d+)~" s)]
                 (merge {:key (code-key (parse-long c))} (mods-of (parse-long m))))
               (when (= s (str csi "Z")) {:key "tab" :shift true})
               (when (= 1 (count s))
                 (let [c (.charAt s 0)]
                   (cond (codes (int c)) {:key (codes (int c))}
                         (= c \backspace) {:key "backspace" :ctrl true}
                         (= (int c) 0) {:key "space" :ctrl true}
                         (< (int c) 27) {:key (str (char (+ 96 (int c)))) :ctrl true}
                         (< (int c) 32) {:key (str ({28 \\ 29 \] 30 \^ 31 \_} (int c))) :ctrl true}
                         (Character/isUpperCase c) {:key (str (Character/toLowerCase c)) :shift true}
                         :else {:key (str c)})))))]
    (some-> (or (one s)
                (when (and (> (count s) 1) (= (subs s 0 1) esc))
                  (some-> (one (subs s 1)) (assoc :alt true))))
            chord-name)))

(defn canonical
  "The canonical name of a key sequence written any way: Alt+Ctrl+X is ctrl+alt+x."
  [s]
  (str/join " " (map chord-name (parse s))))
