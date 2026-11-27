(ns cljsh.edit
  "The line editor's logic as data, apart from JLine: a state {:buf :cur :kill
  :yank :hist :tok :arg :last}, and step, a pure function from a state and an
  action to the next state. JLine still draws, reads keys, completes and owns
  the buffer during readLine; each cljsh widget copies the buffer and cursor in,
  steps, and copies them back (cljsh.repl). Actions follow fish's defaults:
  line and word motion, kills that collect in a kill ring, yank and yank-pop,
  Up and Down prefix search in history, Alt+Up and Alt+Down token search,
  Alt+. for the last argument, and Ctrl+D, Ctrl+C and Enter. The Quint model
  in verify/quint/editor.qnt describes the same machine."
  (:require [clojure.string :as str]
            [cljsh.parse :as parse]
            [cljsh.parinfer :as pi]))

(def kill-ring-size 10)

(defn state
  "A fresh state for buffer buf with the cursor at cur (the end by default)."
  ([] (state "" 0))
  ([buf] (state buf (count buf)))
  ([buf cur] {:buf buf :cur (max 0 (min cur (count buf))) :kill [] :yank nil :hist nil :tok nil :arg nil :last nil}))

(defn sync
  "st with JLine's buffer and cursor. An edit made outside step (typing a
  letter) ends any yank, search or Alt+. cycle under way."
  [st buf cur]
  (if (and (= buf (:buf st)) (= cur (:cur st)))
    st
    (assoc st :buf buf :cur (max 0 (min cur (count buf))) :yank nil :hist nil :tok nil :arg nil :last nil)))

;; ------------------------------------------------------------ text helpers

(defn- word-char? [c] (or (Character/isLetterOrDigit (char c)) (= c \_)))
(defn- space? [c] (Character/isWhitespace (char c)))

(defn line-start [^String s i] (let [j (.lastIndexOf s "\n" (int (dec i)))] (if (neg? j) 0 (inc j))))
(defn line-end [^String s i] (let [j (.indexOf s "\n" (int i))] (if (neg? j) (count s) j)))

(defn- skip [s i dir pred]
  (if (= dir :back)
    (loop [i i] (if (and (pos? i) (pred (.charAt ^String s (dec i)))) (recur (dec i)) i))
    (loop [i i] (if (and (< i (count s)) (pred (.charAt ^String s i))) (recur (inc i)) i))))

(defn word-back
  "Where Alt+B lands: the start of this or the previous word."
  [s i]
  (skip s (skip s i :back (complement word-char?)) :back word-char?))

(defn word-forward
  "Where Alt+F lands: the end of this or the next word."
  [s i]
  (skip s (skip s i :fwd (complement word-char?)) :fwd word-char?))

(defn- path-sep? [c] (or (space? c) (= c \/)))

(defn path-back
  "Where Ctrl+W kills back to: over separators, then to a space or slash, as
  fish's backward-kill-path-component."
  [s i]
  (skip s (skip s i :back path-sep?) :back (complement path-sep?)))

(defn token-at
  "[start end] of the whitespace-separated token at or before cursor i."
  [s i]
  [(skip s i :back (complement space?)) (skip s i :fwd (complement space?))])

(defn tokens
  "The whitespace-separated words of a line."
  [line]
  (remove str/blank? (str/split line #"\s+")))

;; ------------------------------------------------------------ kill ring

(defn- push-kill
  "Adds text to the kill ring. Kills in a row join into one entry, appended
  or prepended by their direction, as in Emacs and fish."
  [st text dir ring-size]
  (cond
    (empty? text) st
    (and (#{:kill-fwd :kill-back} (:last st)) (seq (:kill st)))
    (update st :kill (fn [k] (assoc k 0 (if (= dir :back) (str text (k 0)) (str (k 0) text)))))
    :else (update st :kill (fn [k] (vec (take ring-size (cons text k)))))))

(def ^:dynamic *ring-size* kill-ring-size)

(defn- kill-range [st a b dir]
  (let [{:keys [buf]} st a (max 0 a) b (min (count buf) b)]
    (if (>= a b)
      st
      (-> (push-kill st (subs buf a b) dir *ring-size*)
          (assoc :buf (str (subs buf 0 a) (subs buf b)) :cur a)))))

;; ------------------------------------------------------------ history

(defn search
  "The next history line from index idx going :up (older) or :down that
  starts with prefix and is not skip: [index line], or nil."
  [hist prefix skip idx dir]
  (let [idxs (if (= dir :up) (range (dec idx) -1 -1) (range (inc idx) (count hist)))]
    (first (for [i idxs :let [e (nth hist i)]
                 :when (and (str/starts-with? e prefix) (not= e skip))]
             [i e]))))

(defn- history-step
  "Up or Down: the next history line starting with what was typed when the
  search began. Down past the newest brings that text back."
  [st hist dir]
  (let [n (count hist)
        s (:buf st)
        h (if (and (:hist st) (= s (:shown (:hist st)))) (:hist st) {:prefix s :idx n :shown s})
        hit (search hist (:prefix h) s (:idx h) dir)
        [i e] (or hit (when (= dir :down) [n (:prefix h)]))]
    (if e
      (assoc st :buf e :cur (count e) :hist (assoc h :idx i :shown e))
      (assoc st :hist h))))

(defn- line-move
  "Up or Down inside a multi-line buffer: the same column on the line above or
  below, or nil on the first or last line."
  [st dir]
  (let [{:keys [buf cur]} st
        ls (line-start buf cur)
        col (- cur ls)]
    (if (= dir :up)
      (when (pos? ls)
        (let [pe (dec ls) ps (line-start buf pe)] (+ ps (min col (- pe ps)))))
      (let [le (line-end buf cur)]
        (when (< le (count buf))
          (let [ns (inc le) ne (line-end buf ns)] (+ ns (min col (- ne ns)))))))))

(defn- token-step
  "Alt+Up and Alt+Down: replace the token at the cursor with the next older
  or newer history token containing it."
  [st hist dir]
  (let [{:keys [buf cur]} st
        t (or (:tok st)
              (let [[a b] (token-at buf cur)
                    orig (subs buf a b)]
                {:orig orig :start a :idx -1
                 :cands (vec (distinct (for [l (rseq (vec hist)) w (reverse (tokens l))
                                             :when (and (str/includes? w orig) (not= w orig))]
                                         w)))}))
        i (if (= dir :up) (min (inc (:idx t)) (dec (count (:cands t)))) (max -1 (dec (:idx t))))
        shown (if (neg? i) (:orig t) (nth (:cands t) i nil))]
    (if (nil? shown)
      (assoc st :tok t)
      (let [a (:start t)
            [_ b] (token-at buf a)
            nb (str (subs buf 0 a) shown (subs buf b))]
        (assoc st :buf nb :cur (+ a (count shown)) :tok (assoc t :idx i))))))

(defn- bang
  "fish's !! and !$ as your bind_bang and bind_dollar: typing ! or $ where
  the token at the cursor is a lone ! puts the previous line (for !) or its
  last word (for $) in its place; anywhere else the key types itself."
  [st hist key]
  (let [{:keys [buf cur]} st
        [a b] (token-at buf cur)
        prev (peek (vec hist))
        put (when (and prev (= "!" (subs buf a b)))
              (if (= key "!") prev (last (tokens prev))))]
    (if put
      (assoc st :buf (str (subs buf 0 a) put (subs buf b)) :cur (+ a (count put)))
      (assoc st :buf (str (subs buf 0 cur) key (subs buf cur)) :cur (inc cur)))))

(defn- last-argument
  "Alt+.: insert the last word of the previous line; again, of the one before."
  [st hist]
  (let [{:keys [buf cur]} st
        lines (vec (rseq (vec hist)))
        {:keys [idx start end]} (or (:arg st) {:idx -1 :start cur :end cur})
        i (loop [i (inc idx)] (cond (>= i (count lines)) nil
                                    (seq (tokens (lines i))) i
                                    :else (recur (inc i))))]
    (if (nil? i)
      st
      (let [w (last (tokens (lines i)))
            nb (str (subs buf 0 start) w (subs buf end))]
        (assoc st :buf nb :cur (+ start (count w)) :arg {:idx i :start start :end (+ start (count w))})))))

;; ------------------------------------------------------------ step

(def actions
  "Every action step knows, with its doc for help and the keymap."
  {:beginning-of-line "to the start of the line"
   :end-of-line "to the end of the line"
   :backward-char "one character left"
   :forward-char "one character right"
   :backward-word "to the start of the word"
   :forward-word "to the end of the word"
   :backward-kill-word "kill back to a space or slash (fish's Ctrl+W)"
   :backward-kill-bigword "kill back to a space"
   :kill-word "kill to the end of the word"
   :backward-kill-line "kill to the start of the line"
   :kill-line "kill to the end of the line"
   :kill-whole-line "kill the line"
   :yank "insert the last kill"
   :yank-pop "after a yank, swap in the kill before it"
   :delete-char "delete the character under the cursor"
   :backward-delete-char "delete the character before the cursor"
   :delete-or-exit "delete a character, or end the shell on an empty line"
   :cancel "drop the line and start a fresh one"
   :insert-newline "a new line in the buffer"
   :transpose-chars "swap the two characters before the cursor"
   :upcase-word "upper-case the word"
   :capitalize-word "capitalize the word"
   :up "a line up, or the previous history line starting with what you typed"
   :down "a line down, or the next history line starting with what you typed"
   :history-token-up "the previous history word containing the word at the cursor"
   :history-token-down "the next history word containing it"
   :last-argument "insert the last word of the previous line; again for older ones"
   :bang "type !, or after a lone ! put the previous line in its place (!!)"
   :bang-dollar "type $, or after a lone ! put the previous line's last word in its place (!$)"})

(defn- case-word [st f]
  (let [{:keys [buf cur]} st
        a (skip buf cur :fwd (complement word-char?))
        b (skip buf a :fwd word-char?)]
    (assoc st :buf (str (subs buf 0 a) (f (subs buf a b)) (subs buf b)) :cur b)))

(defn step*
  [st action {:keys [history] :or {history []}}]
  (let [{:keys [buf cur]} st
        n (count buf)]
    (case action
      :beginning-of-line (assoc st :cur (line-start buf cur))
      :end-of-line (assoc st :cur (line-end buf cur))
      :backward-char (assoc st :cur (max 0 (dec cur)))
      :forward-char (assoc st :cur (min n (inc cur)))
      :backward-word (assoc st :cur (word-back buf cur))
      :forward-word (assoc st :cur (word-forward buf cur))
      :backward-kill-word (kill-range st (path-back buf cur) cur :back)
      :backward-kill-bigword (kill-range st (skip buf (skip buf cur :back space?) :back (complement space?)) cur :back)
      :kill-word (kill-range st cur (word-forward buf cur) :fwd)
      :backward-kill-line (kill-range st (let [ls (line-start buf cur)] (if (and (= ls cur) (pos? cur)) (dec cur) ls)) cur :back)
      :kill-line (kill-range st cur (let [le (line-end buf cur)] (if (and (= le cur) (< cur n)) (inc cur) le)) :fwd)
      :kill-whole-line (kill-range st 0 n :fwd)
      :yank (if-let [t (first (:kill st))]
              (assoc st :buf (str (subs buf 0 cur) t (subs buf cur)) :cur (+ cur (count t))
                     :yank {:start cur :end (+ cur (count t)) :idx 0})
              st)
      :yank-pop (if-let [{:keys [start end idx]} (and (#{:yank :yank-pop} (:last st)) (:yank st))]
                  (let [i (mod (inc idx) (count (:kill st)))
                        t ((:kill st) i)]
                    (assoc st :buf (str (subs buf 0 start) t (subs buf end)) :cur (+ start (count t))
                           :yank {:start start :end (+ start (count t)) :idx i}))
                  st)
      :delete-char (if (< cur n) (assoc st :buf (str (subs buf 0 cur) (subs buf (inc cur)))) st)
      :backward-delete-char (if (pos? cur) (assoc st :buf (str (subs buf 0 (dec cur)) (subs buf cur)) :cur (dec cur)) st)
      :delete-or-exit (if (zero? n) (assoc st :signal :eof) (step* st :delete-char {}))
      :cancel (assoc st :buf "" :cur 0 :signal :cancel)
      :insert-newline (assoc st :buf (str (subs buf 0 cur) "\n" (subs buf cur)) :cur (inc cur))
      :transpose-chars (cond (< n 2) st
                             (zero? cur) st
                             :else (let [c (if (= cur n) (dec cur) cur)]
                                     (assoc st :buf (str (subs buf 0 (dec c)) (subs buf c (inc c)) (subs buf (dec c) c) (subs buf (inc c)))
                                            :cur (inc c))))
      :upcase-word (case-word st str/upper-case)
      :capitalize-word (case-word st str/capitalize)
      (:up :down) (let [dir action]
                    (if-let [c (and (not (:hist st)) (line-move st dir))]
                      (assoc st :cur c)
                      (history-step st history dir)))
      :history-token-up (token-step st history :up)
      :history-token-down (token-step st history :down)
      :last-argument (last-argument st history)
      :bang (bang st history "!")
      :bang-dollar (bang st history "$")
      (throw (ex-info (str "unknown editor action " action) {:action action})))))

(def ^:private kill-dir
  {:backward-kill-word :kill-back :backward-kill-bigword :kill-back :backward-kill-line :kill-back
   :kill-word :kill-fwd :kill-line :kill-fwd :kill-whole-line :kill-fwd})

(defn step
  "The state after action. ctx is {:history [line ...]}, oldest first, and
  :ring-size (10 by default). The result may carry :signal :eof (Ctrl+D on an
  empty line) or :cancel."
  ([st action] (step st action {}))
  ([st action ctx]
   (let [st (dissoc st :signal)
         nx (binding [*ring-size* (:ring-size ctx kill-ring-size)] (step* st action ctx))]
     ;; A kill that killed nothing starts no run of kills: the next kill
     ;; must not join the ring's last entry, killed long before.
     (cond-> (assoc nx :last (if (and (kill-dir action) (not= (:buf nx) (:buf st))) (kill-dir action) action))
       (not (#{:yank :yank-pop} action)) (assoc :yank nil)
       (not (#{:up :down} action)) (assoc :hist nil)
       (not (#{:history-token-up :history-token-down} action)) (assoc :tok nil)
       (not= :last-argument action) (assoc :arg nil)))))

(defn ok?
  "The editor's invariants: the cursor is inside the buffer, a yank region is
  inside it too, and the kill ring is bounded and holds no empty kill."
  [{:keys [buf cur kill yank]}]
  (and (string? buf) (<= 0 cur (count buf))
       (<= (count kill) (max kill-ring-size *ring-size*)) (every? seq kill)
       (or (nil? yank) (<= 0 (:start yank) (:end yank) (count buf)))))

;; ------------------------------------------------------------ Enter

(defn enter
  "What Enter does to line s with the cursor at cur, by the paren rule. An
  open Clojure form gets a new line, indented under it; a blank last line
  closes the forms by their indentation (cljsh.parinfer) and runs them; any
  other line runs (JLine itself continues an open command line, a trailing
  pipe or quote, through the parser). Returns :accept, [:insert text] or
  [:replace text]."
  [s cur]
  (if (and (= :clj (parse/classify s)) (parse/incomplete? s))
    (let [lines (str/split s #"\n" -1)
          closed (when (and (> (count lines) 1) (str/blank? (peek lines)))
                   (pi/close (str/join "\n" (pop lines))))
          before (subs s 0 cur)]
      (if closed
        [:replace closed]
        [:insert (str "\n" (when-not (:in-string? (pi/analyze before))
                               (apply str (repeat (pi/indent before) \space))))]))
    :accept))
