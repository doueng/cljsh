(ns cljsh.quint-traces
  "Random traces of a Quint model, for model-based tests: quint run --mbt
  writes each state with the action taken and its nondeterministic picks.
  A state is {:action \"typeChar\" :picks {:c \"a\"} var value ...}, with
  ITF values as Clojure data: ints, vectors for lists and tuples, sets,
  maps, keyword-keyed records, and a variant as its tag keyword (or [tag
  value] when it has one)."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [cheshire.core :as json]
            [clojure.string :as str]))

(defn quint? [] (some? (fs/which "quint")))

(defn itf [v]
  (cond
    (map? v) (cond
               (contains? v "#bigint") (parse-long (get v "#bigint"))
               (contains? v "#tup") (mapv itf (get v "#tup"))
               (contains? v "#set") (set (map itf (get v "#set")))
               (contains? v "#map") (into {} (for [[k x] (get v "#map")] [(itf k) (itf x)]))
               (and (contains? v "tag") (contains? v "value"))
               (let [x (itf (get v "value"))] (if (= [] x) (keyword (get v "tag")) [(keyword (get v "tag")) x]))
               :else (into {} (for [[k x] v] [(keyword k) (itf x)])))
    (vector? v) (mapv itf v)
    (sequential? v) (mapv itf v)
    :else v))

(defn- picks [m]
  (into {} (for [[k v] m :when (= "Some" (get v "tag"))] [(keyword k) (itf (get v "value"))])))

(defn traces
  "n random traces of module main in spec file, max-steps long, from seed."
  [file main n & {:keys [seed max-steps] :or {seed 1 max-steps 30}}]
  (let [dir (fs/create-temp-dir {:prefix "cljsh-mbt"})]
    (try
      (let [{:keys [exit out err]} (p/sh {:dir (str dir)} "quint" "run" "--main" main "--mbt" "--max-samples" (str n)
                                         "--n-traces" (str n) "--max-steps" (str max-steps) "--seed" (str seed)
                                         "--out-itf" "t{seq}.itf.json" (str (fs/absolutize file)))]
        (when-not (zero? exit) (throw (ex-info (str "quint run failed: " out err) {})))
        (vec (for [f (sort-by #(parse-long (re-find #"\d+" (fs/file-name %))) (fs/glob dir "t*.itf.json"))]
               (vec (for [st (get (json/parse-string (slurp (str f))) "states")]
                      (into {:action (get st "mbt::actionTaken") :picks (picks (get st "mbt::nondetPicks"))}
                            (for [[k v] (dissoc st "#meta" "mbt::actionTaken" "mbt::nondetPicks")]
                              [(keyword (last (str/split k #"::"))) (itf v)])))))))
      (finally (fs/delete-tree dir)))))
