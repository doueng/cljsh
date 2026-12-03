(ns rex-session
  "cljsh in a real Rex pane on a throwaway Rex server (rexmux's testserver,
  never your own server): prompt, a pipeline, Ctrl+Z, fg, Ctrl+C, the
  exit code, and Alt+Space doing nothing. Run: bb test/rex_session.clj"
  (:require [babashka.classpath :as cp]
            [babashka.fs :as fs]
            [babashka.process :as p]
            [cheshire.core :as json]
            [clojure.string :as str]))

(def root (str (fs/parent (fs/parent (fs/absolutize *file*)))))

;; rexmux's test helpers: REXMUX_TEST, else :rexmux-test in local.edn (see
;; local.example.edn).
(cp/add-classpath (or (System/getenv "REXMUX_TEST")
                      (:rexmux-test (try (read-string (slurp (str root "/local.edn"))) (catch Exception _ nil)))
                      (do (println "rex_session: set REXMUX_TEST or :rexmux-test in local.edn") (System/exit 1))))
(require '[rexmux.testserver :as ts])

(defn rexctl [srv & args]
  (let [r (apply p/sh {:env (ts/env srv)} "rexctl" "-S" (:address srv) args)]
    (when-not (zero? (:exit r)) (throw (ex-info (str "rexctl " (first args) ": " (:err r)) {:args args})))
    (:out r)))

(defn screen [srv block] (rexctl srv "read" block "--visible"))

(defn wait-for [srv block text]
  (loop [n 0]
    (let [s (screen srv block)]
      (cond (str/includes? s text) s
            (> n 100) (throw (ex-info (str "not on screen: " text) {:screen s}))
            :else (do (Thread/sleep 100) (recur (inc n)))))))

(defn -main []
  (let [srv (ts/start!)
        fails (atom [])
        check (fn [what ok] (println (if ok "ok  " "FAIL") what) (when-not ok (swap! fails conj what)))]
    (try
      (let [created (json/parse-string (:out (ts/rex! srv "new" "cljsh" "--json" "--" (str (fs/which "bb")) "-cp" (str root "/src") "-m" "cljsh.main")) true)
            block (first (:block_ids (first (:initial_windows created))))]
        (check "prompt" (str/includes? (wait-for srv block "λ") "λ"))
        (rexctl srv "send" block "(+ 40 2)") (rexctl srv "keys" block "enter")
        (check "clojure value" (wait-for srv block "42"))
        (rexctl srv "send" block (str "cd " root)) (rexctl srv "keys" block "enter")
        (rexctl srv "send" block "ls src | (map :name)") (rexctl srv "keys" block "enter")
        (check "pipeline into clojure" (wait-for srv block "cljsh"))
        (rexctl srv "send" block "sleep 30") (rexctl srv "keys" block "enter")
        (Thread/sleep 500)
        (rexctl srv "keys" block "ctrl+z")
        (check "ctrl+z stops the job" (wait-for srv block "[1] stopped"))
        (rexctl srv "send" block "fg") (rexctl srv "keys" block "enter")
        (Thread/sleep 500)
        (rexctl srv "keys" block "ctrl+c")
        (Thread/sleep 300)
        (rexctl srv "send" block "echo code=$?") (rexctl srv "keys" block "enter")
        (check "ctrl+c exit code" (wait-for srv block "code=130"))
        ;; Alt+Space is a common multiplexer prefix; in cljsh it must do nothing, so the
        ;; next x is typed in insert mode rather than deleting in normal mode.
        (rexctl srv "keys" block "alt+space")
        (rexctl srv "send" block "echo alt-ok") (rexctl srv "keys" block "enter")
        (check "alt+space passes" (wait-for srv block "alt-ok"))
        (spit (str root "/test/rex_session.screen.txt") (screen srv block)))
      (catch Exception e (println "FAIL" (ex-message e) (pr-str (ex-data e))) (swap! fails conj :error))
      (finally (ts/stop! srv)))
    (System/exit (if (empty? @fails) 0 1))))

(-main)
