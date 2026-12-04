(ns cljsh.explore
  "Interactive alternate-screen TUI Data Explorer for structured Clojure values.
  Launch via `ls | explore`, `(explore *1)`, or `Alt+E` in the prompt.

  Keys:
    j/k or Down/Up     move row selection
    h/l or Left/Right  move column selection
    g/G                first / last row
    Enter              drill down into selected row or cell
    Backspace / u      go up one level
    /                  live incremental filter (Esc clears)
    s                  toggle sort asc/desc by selected column
    y                  yank exact Clojure access path (e.g. (-> *1 (nth 3) :size))
    q / Esc / Ctrl+C   quit"
  (:require [clojure.string :as str]
            [cljsh.table :as table]
            [cljsh.term :as term]
            [cljsh.width :as width]))

;; ------------------------------------------------------------ pure model

(defn- normalize-value
  "Turns any Clojure value into {:kind :table|:map|:seq|:scalar :rows [...] :cols [...] :raw v}."
  [v]
  (cond
    (map? v)
    (let [rows (mapv (fn [[k val]] {:key k :value val}) v)]
      {:kind :map :rows rows :cols [:key :value] :raw v})

    (or (sequential? v) (seq? v) (set? v))
    (let [xs (vec (take 10000 v))]
      (if (and (seq xs) (every? map? (take 50 xs)))
        (let [cols (into [] (comp (take 200) (mapcat keys) (distinct)) xs)]
          {:kind :table :rows xs :cols (if (seq cols) cols [:value]) :raw xs})
        {:kind :seq :rows (vec (map-indexed (fn [i x] {:index i :value x}) xs))
         :cols [:index :value] :raw xs}))

    :else
    {:kind :scalar :rows [{:value v}] :cols [:value] :raw v}))

(defn- apply-view
  "Computes visible rows after filter and optional sort."
  [{:keys [view filter-text sort-col sort-dir]}]
  (let [rows (:rows view)
        filtered (if (str/blank? filter-text)
                   (vec (map-indexed (fn [i r] {:orig-idx i :row r}) rows))
                   (let [q (str/lower-case filter-text)]
                     (vec (for [[i r] (map-indexed vector rows)
                                :when (some #(str/includes? (str/lower-case (str %)) q)
                                            (if (map? r) (vals r) [r]))]
                            {:orig-idx i :row r}))))]
    (if sort-col
      (let [cmp (fn [a b]
                  (let [va (get (:row a) sort-col)
                        vb (get (:row b) sort-col)
                        c (try (compare va vb)
                               (catch Exception _ (compare (str va) (str vb))))]
                    (if (= sort-dir :desc) (- c) c)))]
        (vec (sort cmp filtered)))
      filtered)))

(defn init-state
  "Initial pure state for exploring value `v` (labeled `root-name`, default \"*1\")."
  ([v] (init-state v "*1"))
  ([v root-name]
   {:stack [{:label root-name :view (normalize-value v) :row 0 :col 0 :top 0
             :filter-text "" :sort-col nil :sort-dir nil}]
    :filtering? false
    :done nil}))

(defn- cur-frame [st] (peek (:stack st)))

(defn- update-cur [st f & args]
  (let [s (:stack st)
        i (dec (count s))]
    (assoc st :stack (assoc s i (apply f (nth s i) args)))))

(defn- quote-key-str
  "Formats a map key as an evaluable Clojure literal."
  [k]
  (if (or (symbol? k) (seq? k))
    (str "'" (pr-str k))
    (pr-str k)))

(defn- path-step-str
  "Formats one tagged navigation step `[:nth i]` or `[:key k]` for `->`."
  [[kind val]]
  (case kind
    :nth (str "(nth " val ")")
    :key (if (keyword? val)
           (pr-str val)
           (str "(get " (quote-key-str val) ")"))))

(defn access-path
  "Builds the exact Clojure expression reaching the currently focused cell or
  frame from the root (e.g. `(-> *1 (nth 3) :size)` or `(get-in *1 [:a :b])`)."
  [st]
  (let [frames (:stack st)
        root (:label (first frames))
        cur (peek frames)
        visible (apply-view cur)
        sel (when (< (:row cur) (count visible)) (nth visible (:row cur)))
        col-k (when (< (:col cur) (count (:cols (:view cur)))) (nth (:cols (:view cur)) (:col cur)))
        steps (vec (concat
                    (keep :step (rest frames))
                    (when sel
                      (case (:kind (:view cur))
                        :table (cond-> [[:nth (:orig-idx sel)]]
                                 col-k (conj [:key col-k]))
                        :map [[:key (:key (:row sel))]]
                        :seq [[:nth (:orig-idx sel)]]
                        nil))))]
    (cond
      (empty? steps) root
      (every? #(= :key (first %)) steps)
      (str "(get-in " root " [" (str/join " " (map #(quote-key-str (second %)) steps)) "])")
      :else (str "(-> " root " " (str/join " " (map path-step-str steps)) ")"))))

(defn- drill-down [st]
  (let [cur (cur-frame st)
        visible (apply-view cur)]
    (if (empty? visible)
      st
      (let [{:keys [orig-idx row]} (nth visible (min (:row cur) (dec (count visible))))
            cols (:cols (:view cur))
            col-k (nth cols (min (:col cur) (dec (count cols))))
            [label step target]
            (case (:kind (:view cur))
              :table (let [cell (get row col-k)]
                       (if (coll? cell)
                         [(str "[" orig-idx "] " (pr-str col-k)) [:nth orig-idx] cell]
                         [(str "[" orig-idx "]") [:nth orig-idx] row]))
              :map [(pr-str (:key row)) [:key (:key row)] (:value row)]
              :seq [(str "[" orig-idx "]") [:nth orig-idx] (:value row)]
              nil)]
        (if (nil? label)
          st
          (let [steps (if (and (= :table (:kind (:view cur))) (coll? (get row col-k)))
                        [{:label (str "[" orig-idx "]") :step [:nth orig-idx]
                          :view (normalize-value row) :row 0 :col 0 :top 0
                          :filter-text "" :sort-col nil :sort-dir nil}
                         {:label (pr-str col-k) :step [:key col-k]
                          :view (normalize-value target) :row 0 :col 0 :top 0
                          :filter-text "" :sort-col nil :sort-dir nil}]
                        [{:label label :step step
                          :view (normalize-value target) :row 0 :col 0 :top 0
                          :filter-text "" :sort-col nil :sort-dir nil}])]
            (update st :stack into steps)))))))

(defn step-key
  "Pure transition for one key event (string char or keyword action)."
  [st key page-rows]
  (if (:filtering? st)
    (case key
      :enter (assoc st :filtering? false)
      :esc (-> st (assoc :filtering? false) (update-cur assoc :filter-text "" :row 0 :top 0))
      :backspace (update-cur st (fn [f]
                                  (let [t (:filter-text f)]
                                    (assoc f :filter-text (if (pos? (count t)) (subs t 0 (dec (count t))) "")
                                           :row 0 :top 0))))
      (if (string? key)
        (update-cur st (fn [f] (assoc f :filter-text (str (:filter-text f) key) :row 0 :top 0)))
        st))
    (let [cur (cur-frame st)
          visible (apply-view cur)
          nrows (count visible)
          ncols (max 1 (count (:cols (:view cur))))
          clamp-row (fn [r] (max 0 (min (dec (max 1 nrows)) r)))
          move-row (fn [r]
                     (update-cur st (fn [f]
                                      (let [nr (clamp-row r)
                                            top (:top f)
                                            ntop (cond (< nr top) nr
                                                       (>= nr (+ top page-rows)) (max 0 (- nr (dec page-rows)))
                                                       :else top)]
                                        (assoc f :row nr :top ntop)))))]
      (case key
        ("q" :esc :ctrl-c) (assoc st :done [:quit])
        "y" (assoc st :done [:yank (access-path st)])
        ("j" :down) (move-row (inc (:row cur)))
        ("k" :up) (move-row (dec (:row cur)))
        ("h" :left) (update-cur st update :col #(max 0 (dec %)))
        ("l" :right) (update-cur st update :col #(min (dec ncols) (inc %)))
        "g" (move-row 0)
        "G" (move-row (dec nrows))
        (:pgdn :ctrl-d) (move-row (+ (:row cur) (max 1 (quot page-rows 2))))
        (:pgup :ctrl-u) (move-row (- (:row cur) (max 1 (quot page-rows 2))))
        :enter (drill-down st)
        ("u" :backspace) (if (> (count (:stack st)) 1) (update st :stack pop) st)
        "/" (assoc st :filtering? true)
        "s" (let [ck (nth (:cols (:view cur)) (min (:col cur) (dec ncols)))]
              (update-cur st (fn [f]
                               (let [nd (cond (not= ck (:sort-col f)) :desc
                                              (= :desc (:sort-dir f)) :asc
                                              :else nil)]
                                 (assoc f :sort-col (when nd ck) :sort-dir nd :row 0 :top 0)))))
        st))))

;; ------------------------------------------------------------ rendering

(defn- cell-str [v max-w]
  (let [s (cond (nil? v) ""
                (string? v) (str/replace v #"[\r\n\t]+" " ")
                (keyword? v) (str v)
                (map? v) (str "{" (count v) " keys}")
                (sequential? v) (str "[" (count v) " items]")
                :else (str v))]
    (width/cut s max-w)))

(defn render-frame
  "Renders explorer state `st` for terminal dimensions `[w h]` into an ANSI string."
  [st w h]
  (let [w (max 20 w)
        h (max 8 h)
        cur (cur-frame st)
        visible (apply-view cur)
        cols (:cols (:view cur))
        nrows (count visible)
        body-rows (max 1 (- h 5))
        top (:top cur)
        sel-row (:row cur)
        sel-col (:col cur)
        crumbs (str/join " › " (map :label (:stack st)))
        col-w (max 8 (quot (- w 4) (max 1 (min 6 (count cols)))))
        vis-cols (vec (take (max 1 (quot (- w 2) (+ col-w 2)))
                            (drop (max 0 (- sel-col 3)) (map-indexed vector cols))))
        sb (StringBuilder.)]
    (.append sb "\u001b[H\u001b[2J")
    ;; Top breadcrumb bar
    (.append sb (str "\u001b[1;36m" (width/cut (str " explore: " crumbs "  (" nrows " rows)") (dec w)) "\u001b[0m\r\n"))
    ;; Column header
    (doseq [[ci ck] vis-cols]
      (let [mark (when (= ck (:sort-col cur)) (if (= :desc (:sort-dir cur)) " ▼" " ▲"))
            hdr (width/cut (str (if (keyword? ck) (name ck) (str ck)) mark) col-w)
            pad (apply str (repeat (max 0 (- col-w (width/display-width hdr))) " "))]
        (.append sb (if (= ci sel-col) "\u001b[1;4;33m" "\u001b[1;34m"))
        (.append sb hdr)
        (.append sb pad)
        (.append sb "\u001b[0m  ")))
    (.append sb "\r\n")
    ;; Rows
    (doseq [ri (range top (min nrows (+ top body-rows)))]
      (let [{:keys [row]} (nth visible ri)
            row-sel? (= ri sel-row)]
        (doseq [[ci ck] vis-cols]
          (let [txt (cell-str (get row ck) col-w)
                pad (apply str (repeat (max 0 (- col-w (width/display-width txt))) " "))
                cell-sel? (and row-sel? (= ci sel-col))]
            (.append sb (cond cell-sel? "\u001b[7;1;33m"
                              row-sel? "\u001b[7m"
                              :else ""))
            (.append sb txt)
            (.append sb pad)
            (.append sb "\u001b[0m  ")))
        (.append sb "\r\n")))
    ;; Filter / path / help footer
    (.append sb (str "\u001b[" (dec h) ";1H\u001b[2m"
                     (width/cut (if (:filtering? st)
                                  (str " /" (:filter-text st) "_")
                                  (str " path: " (access-path st)
                                       (when-not (str/blank? (:filter-text st)) (str "  filter=" (:filter-text st)))))
                                (dec w))
                     "\u001b[0m\r\n"))
    (.append sb (str "\u001b[2m"
                     (width/cut " j/k:row  h/l:col  Enter:drill  u/BS:up  /:filter  s:sort  y:yank-path  q:quit" (dec w))
                     "\u001b[0m"))
    (str sb)))

;; ------------------------------------------------------------ interactive loop

(defn- read-utf8-char [^java.io.InputStream in b0]
  (let [need (cond (< b0 0x80) 1
                   (= 0xc0 (bit-and b0 0xe0)) 2
                   (= 0xe0 (bit-and b0 0xf0)) 3
                   (= 0xf0 (bit-and b0 0xf8)) 4
                   :else 1)]
    (if (= need 1)
      (str (char b0))
      (let [bs (byte-array need)]
        (aset-byte bs 0 (unchecked-byte b0))
        (loop [i 1]
          (when (< i need)
            (let [b (.read in)]
              (when (>= b 0)
                (aset-byte bs i (unchecked-byte b))
                (recur (inc i))))))
        (String. bs "UTF-8")))))

(defn- decode-csi [^java.io.InputStream in]
  ;; Read full CSI parameter/intermediate bytes until final byte in 0x40..0x7E
  ;; so multi-byte sequences never leave trailing bytes in stdin.
  (let [sb (StringBuilder.)]
    (loop [n 0]
      (if (>= n 32)
        :ignore
        (let [b (.read in)]
          (cond
            (< b 0) :esc
            (and (>= b 0x40) (<= b 0x7e))
            (do (.append sb (char b))
                (case (str sb)
                  "A" :up
                  "B" :down
                  "C" :right
                  "D" :left
                  "5~" :pgup
                  "6~" :pgdn
                  :ignore))
            :else
            (do (.append sb (char b))
                (recur (inc n)))))))))

(defn- decode-key [in]
  (let [b (.read ^java.io.InputStream in)]
    (cond
      (< b 0) :ctrl-c
      (= b 3) :ctrl-c
      (= b 4) :ctrl-d
      (= b 21) :ctrl-u
      (or (= b 10) (= b 13)) :enter
      (or (= b 127) (= b 8)) :backspace
      (= b 27)
      (if (pos? (.available ^java.io.InputStream in))
        (let [b2 (.read ^java.io.InputStream in)]
          (cond
            (= b2 (int \[)) (decode-csi in)
            (= b2 (int \O)) (let [b3 (.read ^java.io.InputStream in)]
                              (case (char b3)
                                \A :up \B :down \C :right \D :left :ignore))
            :else :esc))
        :esc)
      :else (read-utf8-char in b))))

(defn explore
  "Interactive TUI explorer for value v (defaults to *1). Returns the yanked
  access path string when exiting with `y`, or nil on quit."
  ([] (explore (some-> (ns-resolve (the-ns 'user) '*1) deref)))
  ([v]
   (if (nil? v)
     (do (println "explore: nothing to explore (*1 is nil)") nil)
     (do
       (term/raw!)
       (term/emit! "\u001b[?1049h\u001b[?25l")
       (try
         (loop [st (init-state v "*1")]
           (let [[w h] (term/size)
                 w (if (pos? w) w 100)
                 h (if (pos? h) h 30)]
             (term/emit! (render-frame st w h))
             (let [k (decode-key System/in)
                   nx (step-key st k (max 1 (- h 5)))]
               (if-let [[kind payload] (:done nx)]
                 (when (= kind :yank) payload)
                 (recur nx)))))
         (finally
           (term/emit! "\u001b[?25h\u001b[?1049l")
           (term/restore!)))))))
