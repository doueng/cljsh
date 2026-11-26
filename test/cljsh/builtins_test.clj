(ns cljsh.builtins-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.string :as str]
            [babashka.fs :as fs]
            [cljsh.builtins :as b]
            [cljsh.parsers :as parsers]
            [cljsh.state :as st]
            [cljsh.table :as table]
            [cljsh.value :as value]))

(deftest ls-returns-maps
  (let [d (str (fs/create-temp-dir))]
    (spit (str d "/a.txt") "hello")
    (fs/create-dirs (str d "/sub"))
    (spit (str d "/.hidden") "")
    (is (= [{:name "a.txt" :type :file :size 5} {:name "sub" :type :dir}]
           (map #(select-keys % (if (= :dir (:type %)) [:name :type] [:name :type :size])) (b/ls d))))
    (is (= 3 (count (b/ls "-a" d))))
    (is (= [(str d "/a.txt")] (map :path (b/find-files d "-name" "*.txt"))))
    (fs/delete-tree d)))

(deftest ps-is-lazy
  (reset! b/proc-reads 0)
  (is (= 5 (count (doall (take 5 (b/ps))))))
  (is (<= @b/proc-reads 6))
  (is (every? #(and (:pid %) (:command %)) (take 5 (b/ps)))))

(deftest df-has-root
  (is (some #(= "/" (:mount %)) (b/df))))

(deftest open-parses-by-extension
  (let [d (str (fs/create-temp-dir))]
    (spit (str d "/x.json") "{\"a\": [1, 2]}")
    (spit (str d "/x.csv") "name,size\na,1\n")
    (spit (str d "/x.toml") "title = \"t\"\n[server]\nport = 8080\nhosts = [\"a\", \"b\"]\n")
    (spit (str d "/x.edn") "{:k #{1}}")
    (is (= {:a [1 2]} (b/open (str d "/x.json"))))
    (is (= [{:name "a" :size "1"}] (b/open (str d "/x.csv"))))
    (is (= {:title "t" :server {:port 8080 :hosts ["a" "b"]}} (b/open (str d "/x.toml"))))
    (is (= {:k #{1}} (b/open (str d "/x.edn"))))
    (fs/delete-tree d)))

(deftest parsers
  (is (= [{:filesystem "/dev/x" :1k-blocks 100 :used 40 :available 60 :use% "40%" :mounted-on "/"}]
         (parsers/parse :df "Filesystem 1K-blocks Used Available Use% Mounted on\n/dev/x 100 40 60 40% /")))
  (is (= {:name "x" :count 3} (parsers/parse :kv "name: x\ncount = 3")))
  (is (= [{:path "b" :staged :renamed :worktree nil :from "a"}] (parsers/parse :git-status "R  a -> b")))
  (is (= :link (:type (first (parsers/parse :ls-l "lrwxrwxrwx 1 u g 4 Nov 26 23:13 l -> t")))))
  (is (= "/bin/sh" (:shell (first (parsers/parse :passwd "root:x:0:0:root:/root:/bin/sh"))))))

(deftest tables
  (is (= ["#  name     size" "─  ────  ───────" "0  a     1.0 KiB"]
         (str/split-lines (table/render [{:name "a" :size 1024}] {:width 80}))))
  (is (str/includes? (table/render (range) {:max-rows 3}) "more"))
  (is (= "{}" (table/render {} {}))))

(deftest csv-round-trip
  (let [rows [{:a "1" :b "x y"} {:a "2" :b "q,\"r\""}]]
    (is (= rows (value/from :csv (value/to :csv rows))))))
