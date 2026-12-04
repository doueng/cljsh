(ns cljsh.term
  "The terminal the editor draws on, through libc (babashka.ffi), the same
  on bb and fastbb: its modes (raw while a line is edited, the ones main
  found while a command runs), its size, and keys read from fd 0 as byte
  sequences. Ctrl+C at the prompt arrives as a byte (ISIG is off while
  editing); while a line runs it is SIGINT, handled by sun.misc.Signal."
  (:require [babashka.ffi :as ffi]
            [cljsh.state :as st]))

(def ^:private cfns (atom {}))

(defn- c [sym args ret & xs]
  (let [f (or (get @cfns sym) (let [f (ffi/cfn sym args ret)] (swap! cfns assoc sym f) f))]
    (apply f xs)))

;; struct termios on Linux: c_iflag 0, c_oflag 4, c_cflag 8, c_lflag 12,
;; c_line 16, c_cc 17 (VTIME 5, VMIN 6).
(def ^:private ICRNL 0x100) (def ^:private INLCR 0x40) (def ^:private IXON 0x400)
(def ^:private ISIG 0x1) (def ^:private ICANON 0x2) (def ^:private ECHO 0x8) (def ^:private IEXTEN 0x8000)

(defonce ^:private raw-attrs (atom nil))
(defonce ^:private saved-attrs (atom nil))

(defn raw!
  "Raw mode for editing: bytes one at a time, no echo, no signals from
  Ctrl+C, Ctrl+Z or Ctrl+\\, no flow control, CR not turned into NL. Output
  processing stays on."
  []
  (when-not @saved-attrs
    (let [s (ffi/alloc (ffi/global-arena) 64)]
      (when (zero? (c "tcgetattr" [:int :pointer] :int 0 s))
        (reset! saved-attrs s))))
  (let [t (or @raw-attrs (reset! raw-attrs (ffi/alloc (ffi/global-arena) 64)))]
    (when (zero? (c "tcgetattr" [:int :pointer] :int 0 t))
      (ffi/write t :int (bit-and-not (ffi/read t :int 0) (bit-or ICRNL INLCR IXON)) 0)
      (ffi/write t :int (bit-and-not (ffi/read t :int 12) (bit-or ISIG ICANON ECHO IEXTEN)) 12)
      (let [cc (ffi/read t :int 20)]
        ;; c_cc[5] VTIME 0 and c_cc[6] VMIN 1: bytes 22 and 23, inside the int at 20.
        (ffi/write t :int (-> cc (bit-and-not 0xffff0000) (bit-or (bit-shift-left 1 24))) 20))
      (c "tcsetattr" [:int :int :pointer] :int 0 0 t))))

(defn restore!
  "Restores the terminal attributes captured before raw!."
  []
  (when-let [s @saved-attrs]
    (c "tcsetattr" [:int :int :pointer] :int 0 0 s)))

(def ^:private TIOCGWINSZ 0x5413)

(defonce ^:private native-term-size
  (delay (when (find-ns 'cljsh.native) (resolve 'cljsh.native/term-size))))

(defn size
  "[columns rows] of the terminal on fd 0, or of $COLUMNS and $LINES, or 80x24."
  []
  (let [env (fn [k d] (or (some-> (get @st/env k) parse-long) d))]
    (if-let [nts @native-term-size]
      (let [[cols rows] (nts)]
        [(if (pos? cols) cols (env "COLUMNS" 80))
         (if (pos? rows) rows (env "LINES" 24))])
      (let [ws (ffi/alloc (ffi/global-arena) 8)
            [rows cols] (when (zero? (c "ioctl" [:int :long :pointer] :int 0 TIOCGWINSZ ws))
                          (let [v (ffi/read ws :int 0)] [(bit-and v 0xffff) (bit-and (bit-shift-right v 16) 0xffff)]))]
        [(if (and cols (pos? cols)) cols (env "COLUMNS" 80))
         (if (and rows (pos? rows)) rows (env "LINES" 24))]))))

(defn width [] (first (size)))

(defn emit!
  "Writes s to the terminal at once."
  [^String s]
  (print s)
  (flush))

;; ------------------------------------------------------------ signals

(defn on-signal!
  "Runs f (on whatever thread the runtime gives) at each signal named sig,
  such as \"INT\" or \"WINCH\"."
  [sig f]
  (try (sun.misc.Signal/handle (sun.misc.Signal. ^String sig)
                               (reify sun.misc.SignalHandler (handle [_ _] (f))))
       (catch Throwable _ nil)))

;; ------------------------------------------------------------ keys

(def ^:private ^java.io.InputStream in System/in)

;; Bytes read past the end of a key, given back for the next one.
(defonce ^:private pending (atom []))

(defn- take-pending! []
  (let [[old _] (swap-vals! pending #(if (seq %) (subvec % 1) %))]
    (first old)))

(defn read-byte
  "The next byte from the terminal, waiting for it; -1 at end of input."
  []
  (or (take-pending!) (.read in)))

(defn byte-within
  "The next byte if one comes within ms milliseconds, else nil."
  [ms]
  (or (take-pending!)
      (let [deadline (+ (System/currentTimeMillis) ms)]
        (loop []
          (cond (pos? (.available in)) (.read in)
                (>= (System/currentTimeMillis) deadline) nil
                :else (do (Thread/sleep 1) (recur)))))))

(defn input-waiting?
  "Whether a key is already there to read (typed ahead or pasted)."
  []
  (or (seq @pending) (pos? (.available in))))

(def ^:private paste-start "\u001b[200~")
(def ^:private paste-end "\u001b[201~")

(defn trie
  "The lookup for byte sequences (strings of chars 0-255) bound to actions:
  {:bound {seq action} :prefixes #{proper prefixes}}. A bracketed paste's
  start is a prefix too, so it is read whole."
  [bindings]
  {:bound (into {} bindings)
   :prefixes (set (for [[s] (conj (vec bindings) [paste-start]) i (range 1 (count s))] (subs s 0 i)))})

(defn- utf8-tail
  "How many continuation bytes follow lead byte b."
  [b]
  (cond (= 0xC0 (bit-and b 0xE0)) 1
        (= 0xE0 (bit-and b 0xF0)) 2
        (= 0xF0 (bit-and b 0xF8)) 3
        :else 0))

(defn- bytes->str [bs] (String. (byte-array (map unchecked-byte bs)) "UTF-8"))
(defn- chars->str [bs] (apply str (map char bs)))

(def ambiguous-ms
  "How long a bound sequence that a longer one starts with waits for more
  (Escape alone, or the first byte of Alt+key), as JLine's ambiguous-binding."
  10)

(defn- read-paste
  "The text of a bracketed paste, up to its end sequence."
  []
  (loop [acc []]
    (let [b (read-byte)]
      (if (neg? b)
        [:paste (bytes->str acc)]
        (let [acc (conj acc b) n (count acc)]
          (if (and (>= n 6) (= paste-end (chars->str (subvec acc (- n 6)))))
            [:paste (bytes->str (subvec acc 0 (- n 6)))]
            (recur acc)))))))

(defn- csi-rest
  "The rest of a CSI sequence after got (ESC [ ...), up to its final byte."
  [got]
  (loop [acc got]
    (if (or (and (> (count acc) 2) (<= 0x40 (peek acc) 0x7E)) (> (count acc) 32))
      acc
      (if-let [nb (byte-within 50)] (recur (conj acc nb)) acc))))

(defn read-key
  "The next key: [:action a] for a bound sequence, [:text s] for typed
  text, [:paste s] for a bracketed paste, [:ignore seq] for an unbound
  control or escape sequence, or [:eof]. tr is a trie."
  [{:keys [bound prefixes]}]
  (let [b (read-byte)]
    (if (neg? b)
      [:eof]
      (loop [got [b]]
        (let [s (chars->str got)]
          (cond
            (= s paste-start) (read-paste)
            (contains? prefixes s)
            ;; A bound sequence waits briefly for a longer one; an unbound
            ;; prefix (the first key of a chord, or ESC [) waits for the next byte.
            (let [nb (if (contains? bound s) (byte-within ambiguous-ms) (read-byte))]
              (cond
                (or (nil? nb) (neg? nb)) (if (contains? bound s) [:action (bound s)] [:ignore s])
                (let [ls (str s (char nb))] (or (contains? bound ls) (contains? prefixes ls))) (recur (conj got nb))
                (contains? bound s) (do (swap! pending #(into [nb] %)) [:action (bound s)])
                :else (recur (conj got nb))))
            (contains? bound s) [:action (bound s)]
            (and (= 27 (first got)) (= 1 (count got)))
            (if-let [nb (byte-within ambiguous-ms)] (recur (conj got nb)) [:ignore s])
            (and (= 27 (first got)) (= 91 (second got))) [:ignore (chars->str (csi-rest got))]
            (or (= 27 (first got)) (< (first got) 32) (= (first got) 127)) [:ignore s]
            :else
            (let [n (utf8-tail (first got))
                  bs (into got (for [_ (range (- (inc n) (count got)))] (read-byte)))]
              [:text (bytes->str bs)])))))))
