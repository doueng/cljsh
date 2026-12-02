(ns cljsh.screen
  "Drawing the line being edited, as a pure function: from the prompt's last
  line, the buffer, the cursor, colour spans, an autosuggestion and lines
  below (a completion menu or a search) to the one string that redraws them
  in place, and where it leaves the cursor. Rows count from the prompt's
  last line, the first row the editor owns."
  (:require [clojure.string :as str]
            [cljsh.width :as width]))

(def esc "\u001b")

(defn strip-ansi [s] (str/replace s #"\u001b\[[0-9;?]*[ -/]*[@-~]" ""))

(defn- cols [s] (width/display-width (strip-ansi s)))

(defn- shown
  "How a buffer character is drawn: a tab as a space, other controls as ^X."
  [c]
  (cond (= c \tab) " "
        (< (int c) 32) (str "^" (char (+ 64 (int c))))
        :else (str c)))

(defn style-of
  "A vector, one SGR string or nil per character of buf, from spans [start
  end sgr]: the span starting first wins where two overlap."
  [buf spans]
  (let [n (count buf)]
    (loop [v (transient (vec (repeat n nil))) i 0 [[s e sgr] & more] (sort-by first spans)]
      (cond
        (nil? s) (persistent! v)
        (< s i) (recur v i more)
        :else (let [e (min e n)]
                (recur (reduce #(assoc! %1 %2 sgr) v (range s e)) (max i e) more))))))

(defn- shown-text
  "s as drawn: tabs as spaces, other controls as ^X."
  [s]
  (str/replace s #"[\x00-\x1f]" #(shown (first %))))

(defn- paint
  "Characters a to b of buf with their styles, a run of one style at a time
  (bb interprets each step, and a key redraws the line)."
  [^String buf styles a b]
  (let [sb (StringBuilder.)]
    (loop [i a]
      (if (>= i b)
        (str sb)
        (let [st (nth styles i)
              j (loop [j (inc i)] (if (and (< j b) (= st (nth styles j))) (recur (inc j)) j))]
          (when st (.append sb ^String st))
          (.append sb ^String (shown-text (subs buf i j)))
          (when st (.append sb (str esc "[0m")))
          (recur j))))))

(defn- text-cols
  "Columns characters a to b of buf take as drawn: one pass, not a regex per
  character (4 ms a key on bb for an 80-character line)."
  [buf a b]
  (width/display-width (shown-text (subs buf a b))))

(defn- rows-of
  "Rows w columns take on a terminal width columns wide."
  [w width]
  (max 1 (quot (+ w (dec width)) width)))

(defn render
  "The redraw. opts: :prompt (the prompt's last line), :cont (the prompt of
  each further line), :buf, :cur, :spans, :suggestion (dim text after the
  buffer, or nil), :below (lines under the input), :width, :prev-row (the
  row the cursor was left on by the last draw, 0 for a fresh prompt).
  Returns {:out string :row the cursor's row :rows rows drawn}."
  [{:keys [prompt cont buf cur spans suggestion below width prev-row] :or {cont "" spans [] prev-row 0}}]
  (let [width (max 1 width)
        buf (str buf)
        styles (style-of buf spans)
        starts (loop [i 0 acc [0]] (let [j (str/index-of buf "\n" i)] (if j (recur (inc j) (conj acc (inc j))) acc)))
        ends (conj (mapv dec (rest starts)) (count buf))
        nlines (count starts)
        sb (StringBuilder.)
        _ (.append sb (str "\r" (when (pos? prev-row) (str esc "[" prev-row "A")) esc "[J"))
        ;; Each logical line: its prefix and text; widths decide the rows.
        layout (loop [k 0 row 0 acc []]
                 (if (= k nlines)
                   acc
                   (let [a (starts k) b (ends k)
                         pre (if (zero? k) prompt cont)
                         last? (= k (dec nlines))
                         sug (when (and last? suggestion) suggestion)
                         w (+ (cols pre) (text-cols buf a b) (if sug (cols sug) 0))
                         full? (and (pos? w) (zero? (mod w width)))
                         rows (if (and last? full?) (inc (quot w width)) (rows-of w width))]
                     (.append sb ^String pre)
                     (.append sb ^String (paint buf styles a b))
                     (when sug (.append sb (str esc "[2m" sug esc "[0m")))
                     (cond last? (when full? (.append sb " \r"))
                           :else (.append sb "\n"))
                     (recur (inc k) (+ row rows) (conj acc {:a a :b b :row row :pre pre})))))
        input-rows (let [{:keys [row]} (peek layout)
                         k (dec nlines)
                         w (+ (cols (:pre (peek layout))) (text-cols buf (starts k) (ends k)) (if suggestion (cols suggestion) 0))]
                     (+ row (if (and (pos? w) (zero? (mod w width))) (inc (quot w width)) (rows-of w width))))
        below (vec (remove nil? below))
        _ (doseq [l below] (.append sb (str "\n" (width/cut (str l) (dec width)) esc "[0m")))
        end-row (+ (dec input-rows) (count below))
        ;; The cursor: its logical line, and the columns before it there.
        k (or (last (keep-indexed (fn [i s] (when (<= s cur) i)) starts)) 0)
        {:keys [row pre a]} (layout k)
        cw (+ (cols pre) (text-cols buf a (min cur (count buf))))
        crow (+ row (quot cw width))
        ccol (mod cw width)]
    (when (> end-row crow) (.append sb (str esc "[" (- end-row crow) "A")))
    (.append sb "\r")
    (when (pos? ccol) (.append sb (str esc "[" ccol "C")))
    {:out (str sb) :row crow :rows (inc end-row)}))

(defn menu-lines
  "Completion candidates (display strings) in columns that fit width, at
  most max-rows rows; the one at index sel, if any, in reverse video."
  [items sel width max-rows]
  (when (seq items)
    (let [cw (+ 2 (reduce max 1 (map cols items)))
          ncol (max 1 (quot (max 1 (dec width)) cw))
          nrow (min max-rows (quot (+ (count items) (dec ncol)) ncol))
          shown (take (* nrow ncol) items)
          cells (vec (map-indexed (fn [i s] (let [pad (apply str (repeat (- cw (cols s)) \space))]
                                              (if (= i sel) (str esc "[7m" s esc "[0m" pad) (str s pad))))
                                  shown))]
      (concat
       (for [r (range nrow)]
         (str/trimr (apply str (for [c (range ncol) :let [i (+ r (* c nrow))] :when (< i (count cells))] (cells i)))))
       (when (> (count items) (count shown))
         [(str esc "[2m" "… " (- (count items) (count shown)) " more" esc "[0m")])))))
