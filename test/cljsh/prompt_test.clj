(ns cljsh.prompt-test
  (:require [clojure.test :refer [deftest is]]
            [cljsh.api :as api]
            [cljsh.prompt :as prompt]
            [cljsh.state :as st]
            [cljsh.width :as width]))

(deftest default-prompt-hides-exit-code
  (let [before @st/last-exit]
    (try (reset! st/last-exit 0)
         (let [ok (prompt/default-prompt)]
           (reset! st/last-exit 3)
           (is (= ok (prompt/default-prompt)))
           (is (not (re-find #"\u001b\[31m" (prompt/default-prompt)))))
         (finally (reset! st/last-exit before)))))

(deftest lambda-leads-the-default-prompt
  ;; check.sh's job-control session, run with no init.clj, shows λ is built in.
  (let [before @st/prompt-symbol]
    (try (reset! st/prompt-symbol st/default-prompt-symbol)
         ;; λ, marker, folder; on the second line the marker and two blanks.
         (let [p (prompt/default-prompt)]
           (is (re-find #"^λ\u00a0\u001b\[1;95m" p))
           (is (not (re-find #"🐟" p)))
           (is (re-find #"\n\u00a0  $" p)))
         ;; λ takes one column, though it is two bytes in UTF-8.
         (is (= 1 (width/display-width "λ")))
         (finally (reset! st/prompt-symbol before)))))

(deftest prompt-symbol-can-be-overridden
  (let [before @st/prompt-symbol]
    (try (api/set-prompt-symbol! "🐟")
         (let [p (prompt/default-prompt)]
           (is (re-find #"^🐟\u00a0\u001b\[1;95m" p))
           (is (not (re-find #"λ" p)))
           ;; The input line, where the cursor sits, is unchanged.
           (is (re-find #"\n\u00a0  $" p))
           (is (= 3 (width/display-width (last (clojure.string/split p #"\n"))))))
         (finally (reset! st/prompt-symbol before)))))

(deftest erase-code-counts-rows
  ;; Two lines: back up one row.
  (is (= "\r\u001b[1A\u001b[J" (prompt/erase-code "🐟\u00a0\u001b[1;95m~/x\u001b[0m\n\u00a0  " 80)))
  ;; One line: stay on it.
  (is (= "\r\u001b[J" (prompt/erase-code "$ " 80)))
  ;; A first line wider than the terminal wraps once more: the emoji is
  ;; two columns, so 2 + 1 + 9 = 12 columns on a 10-column terminal.
  (is (= "\r\u001b[2A\u001b[J" (prompt/erase-code "🐟\u00a0abcdefghi\n> " 10)))
  (is (= "\r\u001b[1A\u001b[J" (prompt/erase-code "🐟\u00a0abcdefg\n> " 10)))
  ;; λ is one column: 1 + 1 + 8 = 10 fills the row, one more letter wraps.
  (is (= "\r\u001b[1A\u001b[J" (prompt/erase-code "λ\u00a0abcdefgh\n> " 10)))
  (is (= "\r\u001b[2A\u001b[J" (prompt/erase-code "λ\u00a0abcdefghi\n> " 10))))

(deftest take-early-only-once
  (reset! prompt/early "a\nb")
  (is (= "\r\u001b[1A\u001b[J" (prompt/take-early! 80)))
  (is (nil? (prompt/take-early! 80))))
