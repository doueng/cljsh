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
  (is (= [{:filesystem "/dev/x" :size 102400 :used 40960 :avail 61440 :use% 40 :mount "/"}]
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

(deftest du-sums-a-tree
  (let [d (str (fs/create-temp-dir))]
    (fs/create-dirs (str d "/sub/deeper"))
    (spit (str d "/sub/a") "12345")
    (spit (str d "/sub/deeper/b") "123")
    (spit (str d "/c") "1")
    (fs/create-sym-link (str d "/link") (str d "/sub"))
    (let [cwd @st/cwd]
      (try (reset! st/cwd d)
           ;; A link counts as itself, never what it points to; a folder
           ;; counts its own size too, as du -b does.
           (let [[c link sub] (b/du)]
             (is (= {:path "c" :size 1 :files 1} c))
             (is (= ["link" 1] [(:path link) (:files link)]))
             (is (= ["sub" 2] [(:path sub) (:files sub)]))
             (is (<= 8 (:size sub))))
           (finally (reset! st/cwd cwd))))
    (fs/delete-tree d)))

(deftest parsers-for-jj-herd-and-pairs
  (is (= [{:path "src/a.clj" :status :modified} {:path "src/new.clj" :status :added}
          {:path "docs/b.html" :status :renamed :from "docs/a.html"}]
         (parsers/jj-diff "M src/a.clj\nA src/new.clj\nR docs/{a.html => b.html}\n")))
  (is (= [{:service "dbus" :state :running} {:service "log-rotation" :state :timer} {:service "x" :state :stopped}]
         (parsers/herd "Started:\n + dbus\nRunning timers:\n + log-rotation\nStopped:\n - x\n")))
  (is (= [{:name "sda" :size "8G"} {:name "sda1" :size 512}]
         (parsers/pairs "NAME=\"sda\" SIZE=\"8G\"\nNAME=\"sda1\" SIZE=\"512\"\n")))
  (is (= {:name "Guix System" :id "guix"} (parsers/pairs "NAME=\"Guix System\"\n# comment\nID=guix\n"))))
