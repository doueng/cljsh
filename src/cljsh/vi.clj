(ns cljsh.vi
  "vi normal mode as pure steps over cljsh.edit's state, the keys JLine's
  vicmd map gave: motions (h l w b e W B E 0 ^ $ f F t T ; ,), operators
  with a motion or doubled (d c y), x X D C s S r ~ p P, the ways back to
  insert mode (i a I A o O) and counts. A key typed in normal mode goes to
  step with the state; a half-typed command waits in :vi."
  (:require [clojure.string :as str]
            [cljsh.edit :as edit]))

(defn- line-bounds [buf cur] [(edit/line-start buf cur) (edit/line-end buf cur)])

(defn clamp
  "The cursor where normal mode allows it: on a character of its line, not
  past the last one."
  [{:keys [buf cur] :as st}]
  (let [[a b] (line-bounds buf cur)]
    (assoc st :cur (max a (min cur (dec b))))))

(defn- cls [c]
  (cond (Character/isWhitespace (char c)) :space
        (or (Character/isLetterOrDigit (char c)) (= c \_)) :word
        :else :punct))

(defn- big-cls [c] (if (Character/isWhitespace (char c)) :space :word))

(defn- at [^String s i] (.charAt s i))

(defn next-start
  "w (or W with big?): the start of the next word."
  [buf i big?]
  (let [k (if big? big-cls cls) n (count buf)]
    (if (>= i n)
      n
      (let [c0 (k (at buf i))
            j (loop [j i] (if (and (< j n) (= c0 (k (at buf j))) (not= c0 :space)) (recur (inc j)) j))]
        (loop [j j] (if (and (< j n) (= :space (k (at buf j)))) (recur (inc j)) j))))))

(defn prev-start
  "b (or B): the start of this or the previous word."
  [buf i big?]
  (let [k (if big? big-cls cls)
        j (loop [j (dec i)] (if (and (pos? j) (= :space (k (at buf j)))) (recur (dec j)) j))]
    (if (neg? j)
      0
      (let [c0 (k (at buf j))]
        (loop [j j] (if (and (pos? j) (= c0 (k (at buf (dec j))))) (recur (dec j)) j))))))

(defn word-end
  "e (or E): the end of this or the next word, on its last character."
  [buf i big?]
  (let [k (if big? big-cls cls) n (count buf)
        j (loop [j (inc i)] (if (and (< j n) (= :space (k (at buf j)))) (recur (inc j)) j))]
    (if (>= j n)
      (max 0 (dec n))
      (let [c0 (k (at buf j))]
        (loop [j j] (if (and (< (inc j) n) (= c0 (k (at buf (inc j))))) (recur (inc j)) j))))))

(defn- find-char
  "f F t T: where the cursor lands looking for c on its line, or nil."
  [buf cur kind c]
  (let [[a b] (line-bounds buf cur)]
    (case kind
      "f" (some #(when (= c (at buf %)) %) (range (inc cur) b))
      "t" (some #(when (= c (at buf %)) (dec %)) (range (+ cur 2) b))
      "F" (some #(when (= c (at buf %)) %) (range (dec cur) (dec a) -1))
      "T" (some #(when (= c (at buf %)) (inc %)) (range (- cur 2) (dec a) -1)))))

(defn motion
  "[target inclusive?] for motion key m from the cursor, or nil."
  [{:keys [buf cur] :as st} m arg]
  (let [[a b] (line-bounds buf cur)]
    (case m
      "h" [(max a (dec cur)) false]
      "l" [(min b (inc cur)) false]
      " " [(min b (inc cur)) false]
      "0" [a false]
      "^" [(or (some #(when-not (Character/isWhitespace (at buf %)) %) (range a b)) b) false]
      "$" [(max a (dec b)) true]
      "w" [(next-start buf cur false) false]
      "W" [(next-start buf cur true) false]
      "b" [(prev-start buf cur false) false]
      "B" [(prev-start buf cur true) false]
      "e" [(word-end buf cur false) true]
      "E" [(word-end buf cur true) true]
      ("f" "F" "t" "T") (when-let [p (find-char buf cur m arg)] [p (contains? #{"f" "t"} m)])
      ";" (when-let [[k c] (:vi-find st)] (motion st k c))
      "," (when-let [[k c] (:vi-find st)]
              (motion st ({"f" "F" "F" "f" "t" "T" "T" "t"} k) c))
      nil)))

(defn- kill [st a b]
  (let [{:keys [buf]} st a (max 0 a) b (min (count buf) b)]
    (if (>= a b)
      st
      (-> st
          (update :kill (fn [k] (vec (take edit/kill-ring-size (cons (subs buf a b) k)))))
          (assoc :buf (str (subs buf 0 a) (subs buf b)) :cur a)))))

(defn- yank-range [st a b]
  (let [{:keys [buf]} st]
    (if (>= a b) st (update st :kill (fn [k] (vec (take edit/kill-ring-size (cons (subs buf a b) k))))))))

(defn- operate
  "Operator op (d c y) over the cursor to target, inclusive or not."
  [st op [target incl?]]
  (let [cur (:cur st)
        [a b] (if (< target cur) [target cur] [cur (if incl? (inc target) target)])]
    (case op
      "d" (clamp (kill st a b))
      "c" (assoc (kill st a b) :mode :insert)
      "y" (assoc (yank-range st a b) :cur (min a cur)))))

(defn- whole-line [st op]
  (let [{:keys [buf cur]} st
        [a b] (line-bounds buf cur)]
    (case op
      "d" (clamp (if (and (= 0 a) (= b (count buf)))
                    (kill st a b)
                    (let [[a b] (if (< b (count buf)) [a (inc b)] [(max 0 (dec a)) b])] (kill st a b))))
      "c" (assoc (kill st a b) :mode :insert)
      "y" (yank-range st a b))))

(defn- put [st before?]
  (if-let [t (first (:kill st))]
    (let [{:keys [buf cur]} st
          p (if (or before? (empty? buf)) cur (min (count buf) (inc cur)))]
      (assoc st :buf (str (subs buf 0 p) t (subs buf p)) :cur (+ p (dec (count t)))))
    st))

(defn- one
  "One normal-mode command key (already past any operator), or nil when
  the key starts a longer command."
  [st k]
  (let [{:keys [buf cur]} st
        [a b] (line-bounds buf cur)]
    (case k
      "i" (assoc st :mode :insert)
      "a" (assoc st :mode :insert :cur (min b (inc cur)))
      "I" (assoc st :mode :insert :cur (first (motion st "^" nil)))
      "A" (assoc st :mode :insert :cur b)
      "o" (assoc st :mode :insert :buf (str (subs buf 0 b) "\n" (subs buf b)) :cur (inc b))
      "O" (assoc st :mode :insert :buf (str (subs buf 0 a) "\n" (subs buf a)) :cur a)
      "x" (clamp (kill st cur (min b (inc cur))))
      "X" (kill st (max a (dec cur)) cur)
      "D" (clamp (kill st cur b))
      "C" (assoc (kill st cur b) :mode :insert)
      "s" (assoc (kill st cur (min b (inc cur))) :mode :insert)
      "S" (whole-line st "c")
      "p" (put st false)
      "P" (put st true)
      "~" (if (< cur b)
            (let [c (at buf cur)
                  t (if (Character/isUpperCase c) (Character/toLowerCase c) (Character/toUpperCase c))]
              (clamp (assoc st :buf (str (subs buf 0 cur) t (subs buf (inc cur))) :cur (inc cur))))
            st)
      (if-let [[t] (motion st k nil)] (clamp (assoc st :cur t)) st))))

(defn step
  "The state after key k (a one-character string) in normal mode. A count,
  an operator or f/t/r waiting for its next key stays in :vi."
  [st k]
  (let [{:keys [count op find]} (:vi st)
        n (or count 1)
        done #(dissoc % :vi)]
    (cond
      (and (re-matches #"[1-9]" k) (not find)) (assoc-in st [:vi :count] (+ (* 10 (or count 0)) (parse-long k)))
      (and (= k "0") count (not find)) (assoc-in st [:vi :count] (* 10 count))
      find
      (let [[kind] find]
        (if (= kind "r")
          (let [{:keys [buf cur]} st]
            (done (if (< cur (edit/line-end buf cur))
                    (assoc st :buf (str (subs buf 0 cur) k (subs buf (inc cur))))
                    st)))
          (let [st (assoc st :vi-find [kind k])
                tgt (reduce (fn [s _] (if-let [[t] (motion s kind k)] (assoc s :cur t) (reduced s))) st (range n))
                m [(:cur tgt) (contains? #{"f" "t"} kind)]]
            (done (cond (= (:cur tgt) (:cur st)) st
                        op (operate st op m)
                        :else (assoc st :cur (first m)))))))
      (contains? #{"f" "F" "t" "T" "r"} k) (assoc-in st [:vi :find] [k])
      op
      (done (cond
              (= k op) (reduce (fn [s _] (whole-line s op)) st (range n))
              :else (if-let [m (motion st k nil)]
                      (let [far (reduce (fn [s _] (if-let [[t] (motion s k nil)] (assoc s :cur t) (reduced s))) st (range n))]
                        (operate st op [(:cur far) (second m)]))
                      st)))
      (contains? #{"d" "c" "y"} k) (assoc-in st [:vi :op] k)
      :else (done (reduce (fn [s _] (one s k)) st (range (if (contains? #{"i" "a" "I" "A" "o" "O" "C" "S" "s"} k) 1 n)))))))
