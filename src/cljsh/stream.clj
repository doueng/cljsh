(ns cljsh.stream
  "Printing a lazy seq whose items come slowly, such as a program's lines
  as in tail -f log | (filter ...). A seq that fills a screen at once is
  printed as one screen, as before; one that does not within 150 ms is
  streamed: what came is printed, then each item as it comes, until the seq
  ends or Ctrl+C. Items are realized on a second thread with back-pressure
  (queue capacity 1) so waiting for the next one never blocks Ctrl+C and
  stopping at max-rows never over-realizes thousands of extra items."
  (:require [cljsh.table :as table])
  (:import [java.util.concurrent LinkedBlockingQueue TimeUnit]))

(def ^:dynamic *wait-ms* "How long a seq may take to fill a screen before it streams." 150)

(defn- producer
  "Realizes v into q on a second thread, then [:end], or [:error e]."
  [v ^LinkedBlockingQueue q]
  (future (try (doseq [x v] (.put q [:item x]))
               (.put q [:end])
               (catch InterruptedException _ nil)
               (catch Throwable e (.put q [:error e])))))

(defn- next! [^LinkedBlockingQueue q ms]
  (let [[k x :as m] (if ms (.poll q (long (max 0 ms)) TimeUnit/MILLISECONDS) (.take q))]
    (if (= k :error) (throw x) m)))

(defn print-seq!
  "Prints seq v with print-text (a fn of a string of lines). Returns
  :screen when v filled a screen or ended quickly, :streamed otherwise."
  [v {:keys [max-rows color] :as opts} print-text]
  (let [q (LinkedBlockingQueue. 1)
        f (producer v q)
        deadline (+ (System/currentTimeMillis) *wait-ms*)]
    (try
      (loop [items []]
        (let [m (when (<= (count items) max-rows) (next! q (- deadline (System/currentTimeMillis))))]
          (cond
            ;; Ended, or a screen full and one more: one screen, as render does.
            (or (= :end (first m)) (> (count items) max-rows))
            (do (some-> (table/render items opts) print-text) :screen)
            (= :item (first m)) (recur (conj items (second m)))
            ;; Slow: stream.
            :else
            (let [maps? (and (seq items) (every? map? items))
                  fmt (atom (when maps? (table/row-format items (assoc opts :index true))))
                  line (fn [i x]
                         (if (and (map? x) (or @fmt (reset! fmt (table/row-format [x] (assoc opts :index true)))))
                           (let [h (when (zero? i) (:header @fmt))]
                             (clojure.string/join "\n" (concat h [((:row @fmt) i x)])))
                           (table/item-line i x color)))]
              (when (seq items)
                (print-text (clojure.string/join "\n" (map-indexed line items))))
              (loop [i (count items)]
                (let [[k x] (next! q nil)]
                  (when (= k :item)
                    (print-text (line i x))
                    (recur (inc i)))))
              :streamed))))
      (finally (future-cancel f)))))
