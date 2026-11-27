(ns cljsh.edit-test
  "cljsh.edit against fish's behaviour for each default key."
  (:require [clojure.test :refer [deftest is]]
            [cljsh.edit :as e]))

(defn- run [st actions & [hist]]
  (reduce (fn [s a] (e/step s a {:history (or hist [])})) st actions))

(defn- bc [st] [(:buf st) (:cur st)])

(deftest motion
  (is (= ["echo hello" 0] (bc (run (e/state "echo hello") [:beginning-of-line]))))
  (is (= ["ab\ncd" 3] (bc (run (e/state "ab\ncd" 4) [:beginning-of-line]))))
  (is (= ["ab\ncd" 2] (bc (run (e/state "ab\ncd" 0) [:end-of-line]))))
  (is (= 5 (:cur (run (e/state "echo hello") [:backward-word]))))
  (is (= 4 (:cur (run (e/state "echo hello" 0) [:forward-word]))))
  (is (= 0 (:cur (run (e/state "ab") [:backward-char :backward-char :backward-char]))))
  (is (= 2 (:cur (run (e/state "ab" 0) [:forward-char :forward-char :forward-char])))))

(deftest kills-and-yank
  (is (= ["ls /usr/" 8] (bc (run (e/state "ls /usr/bin") [:backward-kill-word]))))
  (is (= ["rm " 3] (bc (run (e/state "rm -rf foo") [:backward-kill-bigword :backward-kill-bigword]))))
  (is (= ["echo  b" 5] (bc (run (e/state "echo a b" 5) [:kill-word]))))
  (is (= ["b" 0] (bc (run (e/state "a b" 2) [:backward-kill-line]))))
  (is (= ["a " 2] (bc (run (e/state "a b" 2) [:kill-line]))))
  ;; Kills in a row are one kill; Ctrl+Y brings it back; Alt+Y the one before.
  (let [st (run (e/state "one two three") [:backward-kill-word :backward-kill-word])]
    (is (= ["two three"] (:kill st)))
    (is (= ["one two three" 13] (bc (run st [:yank])))))
  (let [st (run (e/state "aa bb") [:backward-kill-word :backward-char :backward-kill-word])]
    (is (= ["aa" "bb"] (:kill st)))
    (is (= "aa " (:buf (run st [:yank]))))
    (is (= "bb " (:buf (run st [:yank :yank-pop]))))
    ;; yank-pop only right after a yank
    (is (= " " (:buf (run st [:yank-pop]))))))

(deftest an-empty-kill-starts-no-run
  ;; Found by TLC (verify/quint/editor.qnt): Ctrl+K at the end of the line
  ;; killed nothing but joined the next kill to an old ring entry.
  (let [st (run (e/state "ab cd") [:backward-kill-word])
        st (e/sync st "xy" 2)
        st (run st [:kill-line :backward-kill-line])]
    (is (= ["xy" "cd"] (:kill st)))))

(deftest ctrl-d-ctrl-c
  (is (= :eof (:signal (run (e/state "") [:delete-or-exit]))))
  (is (= ["ac" 1] (bc (run (e/state "abc" 1) [:delete-or-exit]))))
  (is (= ["" 0 :cancel] ((juxt :buf :cur :signal) (run (e/state "half typed") [:cancel])))))

(deftest history
  (let [h ["git status" "git log" "ls -la /tmp/x"]]
    (is (= "git log" (:buf (run (e/state "git") [:up] h))))
    (is (= "git status" (:buf (run (e/state "git") [:up :up] h))))
    (is (= "git" (:buf (run (e/state "git") [:up :down] h))))
    ;; in a multi-line buffer Up moves a line first
    (is (= ["ab\ncd" 1] (bc (run (e/state "ab\ncd" 4) [:up] h))))
    (is (= "/tmp/x" (:buf (run (e/state "") [:last-argument] h))))
    (is (= "-la" (:buf (run (e/state "") [:last-argument] ["ls -la" ""]))))
    (is (= "log" (:buf (run (e/state "") [:last-argument :last-argument] ["git log" "echo a"]))))
    (is (= "cat /tmp/x" (:buf (run (e/state "cat tmp") [:history-token-up] h))))
    (is (= "cat tmp" (:buf (run (e/state "cat tmp") [:history-token-up :history-token-down] h))))))

(deftest enter-follows-the-paren-rule
  (is (= :accept (e/enter "ls | (count)" 12)))
  (is (= [:insert "\n  "] (e/enter "(let [a 1]" 10)))
  (is (= [:replace "(let [a 1]\n  a)"] (e/enter "(let [a 1]\n  a\n" 15))))
