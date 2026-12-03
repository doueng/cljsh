(ns cljsh.preview
  "Speculative live pipeline preview (Alt+P in the line editor).
  Safely evaluates pure/read-only prefix stages with a strict timeout (30 ms)
  and renders a compact 3-row mini-table below the prompt as you type."
  (:require [clojure.string :as str]
            [cljsh.complete :as complete]
            [cljsh.exec :as exec]
            [cljsh.parse :as parse]
            [cljsh.table :as table]))

(def ^:private safe-sources
  "Read-only data commands safe to evaluate speculatively as you type."
  #{"ls" "ps" "df" "env" "jobs" "history" "alias" "sys" "which" "open" "dirh"})

(def ^:private safe-transforms
  "Pure table/seq transforms safe to evaluate speculatively."
  #{"where" "?" "select" "reject" "column" "columns" "sort-desc" "top"
    "uniq" "uniq-by" "count-by" "group-rows" "sum" "avg" "stats"
    "rename" "insert" "update-col" "compact" "enumerate" "find-text"
    "transpose" "length" "default" "flatten-rows" "window"
    "take" "drop" "first" "last" "reverse" "count" "sort"})

(defn safe-pipeline?
  "True only when every stage in `ast` is a pure/read-only command on the
  allowlist with no redirections or external program execution."
  [ast]
  (and (= 1 (count (:items ast)))
       (nil? (:then (first (:items ast))))
       (let [stages (get-in ast [:items 0 :pipeline :stages])]
         (and (seq stages)
              (every? (fn [stg]
                        (and (= :cmd (:op stg))
                             (empty? (:redirs stg))
                             (empty? (:assigns stg))
                             (let [w0 (first (:words stg))
                                   cmd (when (= 1 (count w0)) (or (:lit (first w0)) (when (= "?" (:glob (first w0))) "?")))]
                               (and cmd
                                    (or (str/starts-with? cmd ":")
                                        (safe-sources cmd)
                                        (safe-transforms cmd))))))
                      stages)
              ;; First stage must be a safe source (not a transform with no input)
              (let [cmd0 (get-in (first stages) [:words 0 0 :lit])]
                (boolean (safe-sources cmd0)))))))

(defonce ^:private last-preview (atom {:buf nil :lines nil}))

(defn preview-lines
  "Returns up to 5 lines of a compact live preview table for `buf`, or nil
  if `buf` is not a safe read-only pipeline or exceeds `timeout-ms`."
  ([buf width] (preview-lines buf width 30))
  ([^String buf width timeout-ms]
   (let [trimmed (str/trim (or buf ""))]
     (cond
       (str/blank? trimmed) nil
       (= trimmed (:buf @last-preview)) (:lines @last-preview)
       :else
       ;; If trailing pipe is incomplete, preview the prefix before it!
       (let [cand (str/trim (str/replace trimmed #"\|\s*$" ""))
             lines (try
                     (let [ast (parse/parse cand)]
                       (when (safe-pipeline? ast)
                         (let [pipe (get-in ast [:items 0 :pipeline])
                               fut (future
                                     (let [{:keys [value cleanup]} (exec/run-pipeline pipe {:mode :capture :cmd cand})]
                                       (try
                                         (let [sample (if (or (seq? value) (sequential? value))
                                                        (vec (take 4 value))
                                                        value)]
                                           (when (some? sample)
                                             (table/render sample {:width (max 40 width) :max-rows 3 :color true})))
                                         (finally (when cleanup (cleanup))))))
                               rendered (deref fut timeout-ms ::timeout)]
                           (if (= ::timeout rendered)
                             (do (future-cancel fut) ["\u001b[2m[preview: >30ms]\u001b[0m"])
                             (when (string? rendered)
                               (into ["\u001b[2m── preview (Alt+P) ──\u001b[0m"]
                                     (take 6 (str/split-lines rendered))))))))
                     (catch Throwable _ nil))]
         (reset! last-preview {:buf trimmed :lines lines})
         lines)))))
