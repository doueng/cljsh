(ns cljsh.table
  "Draws values for the terminal. A seq of maps is a table, a map a
  key/value table, a seq of other things a numbered list, anything else is
  pprinted. Only max-rows items are realized, so endless seqs are safe."
  (:require [clojure.pprint :as pp]
            [clojure.string :as str]
            [cljsh.width :refer [display-width cut]])
  (:import [java.time Instant ZoneId LocalDateTime]
           [java.time.format DateTimeFormatter]))

(def ^:private size-keys #{:size :mem :rss :used :avail :free :total :mem-total :mem-available :swap-used :bytes})

(defn human-size [n]
  (let [n (double n)]
    (loop [n n [u & us] ["B" "KiB" "MiB" "GiB" "TiB" "PiB"]]
      (if (and (>= (Math/abs n) 1024) (seq us))
        (recur (/ n 1024) us)
        (if (= u "B") (str (long n) " B") (format "%.1f %s" n u))))))

(def ^:private dt (DateTimeFormatter/ofPattern "yyyy-MM-dd HH:mm"))

(defn cell
  "Text of one table cell."
  [k v]
  (cond (nil? v) ""
        (and (number? v) (size-keys k)) (human-size v)
        (instance? Instant v) (.format dt (LocalDateTime/ofInstant v (ZoneId/systemDefault)))
        (keyword? v) (name v)
        (string? v) (str/replace v #"[\n\t]" " ")
        (double? v) (let [s (format "%.2f" v)] (str/replace s #"\.?0+$" ""))
        :else (str/replace (pr-str v) #"\n" " ")))

(defn- right? [k v] (number? v))

(defn- pad [s w right]
  (let [n (display-width s)]
    (cond (> n w) (let [c (if (> w 1) (str (cut s (dec w)) "…") (cut s w))]
                    (str c (apply str (repeat (- w (display-width c)) \space))))
          right (str (apply str (repeat (- w n) \space)) s)
          :else (str s (apply str (repeat (- w n) \space))))))

(defn- fit-widths
  "Shrinks the widest columns until the row fits in width."
  [widths width]
  (let [gaps (* 2 (dec (count widths)))]
    (loop [ws (vec widths)]
      (let [total (+ gaps (reduce + ws))
            i (when (seq ws) (apply max-key ws (range (count ws))))]
        (if (or (<= total width) (nil? i) (<= (ws i) 4))
          ws
          (recur (update ws i dec)))))))

(defn- style [color code s] (if color (str "\u001b[" code "m" s "\u001b[0m") s))

(def column-order
  "Columns that built-ins share come first, in this order; others follow
  in the order they first appear."
  [:# :key :job :pid :ppid :name :kind :path :filesystem :type :state :user :group :size :mem :used :avail :use% :cpu-s :threads :modified :mode :mount :target :command :value])

(defn columns [rows]
  (let [seen (into [] (comp (mapcat keys) (distinct)) rows)
        rank (zipmap column-order (range))]
    (sort-by #(get rank % (+ 1000 (.indexOf ^java.util.List seen %))) seen)))

(defn row-format
  "The header lines and a fn [i row] -> line for a table whose columns and
  widths come from rows, a sample; later rows are cut to those widths and
  keys they add are not shown. For a table that streams in."
  [rows {:keys [width color index]}]
  (let [cols (vec (columns rows))
        cells (fn [r] (mapv #(cell % (get r %)) cols))
        rights (mapv (fn [k] (boolean (some #(right? k (get % k)) rows))) cols)
        rights (if index (into [true] rights) rights)
        heads (mapv name (if index (into [:#] cols) cols))
        widths (mapv (fn [i] (reduce max (display-width (heads i))
                                     (map #(display-width ((if index (into ["999"] (cells %)) (cells %)) i)) rows)))
                     (range (count heads)))
        widths (fit-widths widths (or width 120))
        line (fn [cs] (str/trimr (str/join "  " (map-indexed (fn [i c] (pad c (widths i) (rights i))) cs))))]
    {:header [(style color "1;32" (line heads))
              (style color "2" (str/join "  " (map #(apply str (repeat % \─)) widths)))]
     :row (fn [i r] (line (if index (into [(str i)] (cells r)) (cells r))))}))

(defn item-line
  "One item of a streamed seq that is not a map: strings as they are, others
  numbered."
  [i x color]
  (if (string? x) x (str (style color "2" (pad (str i) 3 true)) "  " (cell nil x))))

(defn table-rows
  "Lines of a table of maps (already realized, at most max-rows)."
  [rows {:keys [width color index kv]}]
  (let [cols (vec (columns rows))
        cells (mapv (fn [r] (mapv #(if (and kv (= % :value)) (cell (:key r) (get r %)) (cell % (get r %))) cols)) rows)
        rights (mapv (fn [k] (boolean (and (not kv) (some #(right? k (get % k)) rows)))) cols)
        cols* (if index (into [:#] cols) cols)
        cells (if index (vec (map-indexed (fn [i c] (into [(str i)] c)) cells)) cells)
        rights (if index (into [true] rights) rights)
        heads (mapv #(if (keyword? %) (name %) (str %)) cols*)
        widths (mapv (fn [i] (reduce max (display-width (heads i)) (map #(display-width (% i)) cells))) (range (count cols*)))
        widths (fit-widths widths (or width 120))
        line (fn [cs] (str/join "  " (map-indexed (fn [i c] (pad c (widths i) (rights i))) cs)))]
    (concat [(style color "1;32" (str/trimr (line heads)))
             (style color "2" (str/join "  " (map #(apply str (repeat % \─)) widths)))]
            (map (comp str/trimr line) cells))))

(defn render
  "The text to show for value v. opts: :width (columns), :max-rows,
  :color (ANSI styles)."
  [v {:keys [width max-rows color] :or {width 120 max-rows 1000} :as opts}]
  (cond
    (nil? v) nil
    (and (map? v) (empty? v)) "{}"
    (map? v)
    (if (and (seq v) (every? map? (vals v)) (<= (count v) max-rows))
      (str/join "\n" (table-rows (map (fn [[k m]] (assoc m :key k)) v) opts))
      (str/join "\n" (table-rows (map (fn [[k x]] {:key k :value x}) v) (assoc opts :kv true))))
    (or (seq? v) (sequential? v) (set? v))
    (let [items (doall (take (inc max-rows) v))
          more? (> (count items) max-rows)
          items (take max-rows items)
          tail (when more? (style color "2" (str "… more (showing " max-rows ")")))]
      (cond (empty? items) (style color "2" "(empty)")
            (every? map? items) (str/join "\n" (cond-> (vec (table-rows items (assoc opts :index true))) tail (conj tail)))
            (every? string? items) (str/join "\n" (cond-> (vec items) tail (conj tail)))
            :else (str/join "\n" (cond-> (vec (map-indexed (fn [i x] (str (style color "2" (pad (str i) (count (str (count items))) true)) "  " (cell nil x))) items)) tail (conj tail)))))
    (string? v) v
    :else (str/trimr (with-out-str (pp/pprint v)))))
