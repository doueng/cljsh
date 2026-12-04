(ns cljsh.preview
  "Speculative live pipeline preview (Alt+P in the line editor).
  Safely evaluates pure/read-only prefix stages with a strict timeout (30 ms)
  and renders a compact 3-row mini-table below the prompt as you type."
  (:require [clojure.string :as str]
            [cljsh.complete :as complete]
            [cljsh.exec :as exec]
            [cljsh.parse :as parse]
            [cljsh.state :as st]
            [cljsh.table :as table])
  (:import [java.nio.file Files LinkOption Paths]))

(def ^:private safe-sources
  "Read-only data commands safe to evaluate speculatively as you type."
  #{"ls" "ps" "df" "env" "jobs" "history" "alias" "sys" "which" "open" "dirh"})

(def ^:private safe-transforms
  "Pure table/seq transforms with no arbitrary code evaluation."
  #{"where" "select" "reject" "column" "columns" "sort-desc" "top"
    "uniq" "uniq-by" "count-by" "group-rows" "sum" "avg" "stats"
    "rename" "compact" "enumerate" "find-text"
    "transpose" "length" "default" "flatten-rows" "window"
    "take" "drop" "first" "last" "reverse" "count" "sort"})

(def ^:private max-preview-file-bytes (* 10 1024 1024))

(defn- safe-word-part?
  "Only literal text, env vars, globs and tilde are allowed; reject $(...)
  command substitutions and inline Clojure expressions."
  [part]
  (and (not (contains? part :sub))
       (not (contains? part :clj))))

(defn- safe-open-args? [args]
  (and (= 1 (count args))
       (= 1 (count (first args)))
       (when-let [raw (:lit (ffirst args))]
         (try
           (let [p (Paths/get (st/resolve-path raw) (into-array String []))]
             (and (Files/isRegularFile p (into-array LinkOption []))
                  (<= (Files/size p) max-preview-file-bytes)))
           (catch Throwable _ false)))))

(def ^:private safe-where-ops
  "Built-in comparison operators accepted by `where` without invoking user functions."
  #{"=" "!=" ">" ">=" "<" "<=" "eq" "ne" "gt" "ge" "lt" "le"
    "like" "not-like" "~" "!~" "in" "starts-with" "ends-with"})

(defn- safe-where-args? [args]
  ;; Only allow `:key` (1 arg) or `:key <known-op> <val>` (3 args), never arbitrary fns.
  (or (and (= 1 (count args))
           (= 1 (count (first args)))
           (some-> (:lit (ffirst args)) (str/starts-with? ":")))
      (and (= 3 (count args))
           (= 1 (count (first args)))
           (some-> (:lit (ffirst args)) (str/starts-with? ":"))
           (= 1 (count (second args)))
           (contains? safe-where-ops (:lit (first (second args)))))))

(defn safe-pipeline?
  "True only when every stage in `ast` is a pure/read-only command on the
  allowlist with no aliases, redirections, command substitutions, inline
  Clojure evaluation, or special-device reads."
  [ast]
  (and (= 1 (count (:items ast)))
       (nil? (:then (first (:items ast))))
       (let [stages (get-in ast [:items 0 :pipeline :stages])]
         (and (seq stages)
              (every? (fn [stg]
                        (and (= :cmd (:op stg))
                             (empty? (:redirs stg))
                             (empty? (:assigns stg))
                             (every? #(every? safe-word-part? %) (:words stg))
                             (let [w0 (first (:words stg))
                                   args (rest (:words stg))
                                   cmd (when (= 1 (count w0)) (:lit (first w0)))]
                               (and cmd
                                    (not (contains? @st/aliases cmd))
                                    (or (str/starts-with? cmd ":")
                                        (and (= cmd "open") (safe-open-args? args))
                                        (and (= cmd "alias") (empty? args))
                                        (and (= cmd "where") (safe-where-args? args))
                                        (and (not= cmd "open") (not= cmd "alias") (safe-sources cmd))
                                        (and (not= cmd "where") (safe-transforms cmd)))))))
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
