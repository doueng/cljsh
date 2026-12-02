(ns cljsh.aliases-test
  "Every alias and command config/init.clj defines returns data, as cljsh's
  own commands do: l and lla are ls's file maps, wa is which's, tree is
  find's. A new alias in the config fails alias-coverage until it has a
  check here."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [babashka.fs :as fs]
            [cljsh.exec :as ex]
            [cljsh.parse :as p]
            [cljsh.state :as st]))

(def ^:private config
  ;; From this file, not the working directory, which other tests move.
  (str (fs/path (fs/parent (fs/parent (fs/parent (fs/absolutize *file*)))) "config" "init.clj")))

(def ^:private defined
  "The aliases and defcmds loading the config added; other tests add their own."
  (atom #{}))

(defn- with-config
  "The user namespace as cljsh sets it up, the config loaded, a folder of
  files to list; aliases, commands, env and cwd as they were afterwards."
  [f]
  (let [saved [@st/aliases @st/commands @st/env @st/cwd]
        dir (str (fs/create-temp-dir {:prefix "cljsh-alias-"}))]
    (try
      (binding [*ns* (create-ns 'user)]
        (refer-clojure)
        (require '[cljsh.api :refer :all])
        (let [names #(into (set (keys @st/aliases)) (keep (fn [[k v]] (when (fn? v) k)) @st/commands))
              before (names)]
          (load-file config)
          (reset! defined (reduce disj (names) before))))
      (spit (str dir "/a.txt") "a")
      (spit (str dir "/.hidden") "h")
      (fs/create-dirs (str dir "/src/node_modules/dep"))
      (spit (str dir "/src/main.clj") "(ns main)")
      (spit (str dir "/src/node_modules/dep/index.js") "")
      (fs/create-dirs (str dir "/Downloads"))
      (swap! st/env assoc "HOME" dir)
      (reset! st/cwd dir)
      (f)
      (finally
        (let [[a c e w] saved] (reset! st/aliases a) (reset! st/commands c) (reset! st/env e) (reset! st/cwd w))
        (fs/delete-tree dir)))))

(use-fixtures :once with-config)

(defn- run
  "Runs line; returns [exit [values...]] with lazy values realized."
  [line]
  (let [out (atom [])]
    [(ex/run-line (p/parse line) {:mode :capture-values :emit #(swap! out conj (if (seq? %) (doall %) %)) :src line}) @out]))

(defn- rows
  "The one value line returns, which must be a non-empty seq of maps."
  [line]
  (let [[exit vs] (run line)
        v (first vs)]
    (is (= 0 exit) line)
    (is (= 1 (count vs)) line)
    (is (and (sequential? v) (seq v) (every? map? v)) (str line " returns records"))
    v))

(def ^:private checked
  "Each alias and defcmd of the config, and how its data is checked below."
  #{"l" "ll" "la" "lla" "sl" "wa" "tree" "week" "exe" "dc" "cdd" "vi" "iv" "vim" "gg" "battery"})

(deftest alias-coverage
  (let [ours @defined]
    (is (= checked ours) "every alias and defcmd in config/init.clj has a check here")))

(deftest listings
  (doseq [a ["l" "ll"]]
    (let [v (rows a)]
      (is (= #{"a.txt" "src" "Downloads"} (set (map :name v))) a)
      (is (every? #(and (:user %) (:group %) (:mode %) (:size %) (:modified %)) v)
          (str a " has the long fields"))))
  (let [v (rows "lla")]
    (is (contains? (set (map :name v)) ".hidden") "lla lists hidden files")
    (is (every? :user v) "lla has the long fields"))
  (let [v (rows "la")]
    (is (contains? (set (map :name v)) ".hidden"))
    (is (not-any? :user v) "la is the short listing"))
  (is (= #{"a.txt" "src" "Downloads"} (set (map :name (rows "sl")))))
  (testing "pipes on as data"
    (is (= [0 [["a.txt"]]] (run "l | where :type eq :file | :name | (vec)")))))

(deftest which-alias
  (let [v (rows "wa ls")]
    (is (= :command (:kind (first v))) "ls runs cljsh's data command first")
    (is (every? #(= "ls" (:name %)) v))
    (when (ex/which "ls")
      (is (some #(= :program (:kind %)) v) "-a lists the program too")))
  (is (= [{:name "l" :kind :alias :path "ls -l"}] (rows "which l"))))

(deftest tree-alias
  (let [paths (set (map :path (rows "tree")))]
    (is (contains? paths "src/main.clj"))
    (is (not-any? #(re-find #"node_modules" %) paths) "node_modules is left out")
    (is (not-any? #(re-find #"(^|/)\." %) paths) "hidden files are left out")))

(deftest week-is-a-number
  (let [[exit [w]] (run "week")]
    (is (= 0 exit))
    (is (and (int? w) (<= 1 w 53)))))

(deftest exe-returns-the-files
  (let [[f] (rows "exe a.txt")]
    (is (= "a.txt" (:name f)))
    (is (= "rwxr-xr-x" (:mode f)))))

(deftest folder-aliases
  (let [home @st/cwd]
    (is (= [0 []] (run "dc src")) "cd returns nothing")
    (is (= (str home "/src") @st/cwd))
    (is (= [0 []] (run "cdd")))
    (is (= (str home "/Downloads") @st/cwd))
    (reset! st/cwd home)))

(deftest editor-aliases
  ;; nvim takes the terminal; there is no output to turn into data.
  (doseq [a ["vi" "iv" "vim"]]
    (is (= "nvim" (get @st/aliases a)))))

(deftest command-results
  (when (and (ex/which "git") (zero? (:exit (babashka.process/shell {:dir @st/cwd :out :string :err :string :continue true} "git" "init" "-q"))))
    (let [home @st/cwd]
      (reset! st/cwd (str home "/src"))
      (is (= [0 []] (run "gg")) "gg changes folder, returns nothing")
      (is (= (str (fs/canonicalize home)) (str (fs/canonicalize @st/cwd))))
      (reset! st/cwd home)))
  (when (fs/exists? "/sys/class/power_supply/macsmc-battery/capacity")
    (let [[exit [b]] (run "battery")]
      (is (= 0 exit))
      (is (int? b)))))
