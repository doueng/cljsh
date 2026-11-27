(ns cljsh.keys-test
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.edn :as edn]
            [cljsh.keymap :as keymap]
            [cljsh.keys :as k]
            [cljsh.edit :as edit]))

(def rex (edn/read-string (slurp "test/cljsh/rex_keys.edn")))

(deftest rex-bytes-decode-to-their-keys
  ;; Recorded from a real Rex pane: every key the keymap uses arrives as a
  ;; sequence that cljsh binds, and decodes back to the key.
  (doseq [[key legacy kitty] (map vector (:keys rex) (:legacy rex) (:kitty rex))]
    (testing key
      (is (contains? (k/sequences key) legacy))
      (is (contains? (k/sequences key) kitty))
      (is (= key (k/decode kitty)))
      ;; Legacy Ctrl+H and Ctrl+Backspace are the same byte.
      (when-not (= key "ctrl+h") (is (= key (k/decode legacy)))))))

(deftest chord-names
  (is (= "ctrl+alt+x" (k/canonical "Alt+Ctrl+X")))
  (is (= "ctrl+x ctrl+e" (k/canonical "ctrl+x  ctrl+e")))
  (is (contains? (k/sequences "ctrl+x ctrl+e") "\u0018\u0005"))
  (is (thrown? Exception (k/parse "hyper+q"))))

(deftest default-keymap-is-valid
  (let [km (keymap/defaults)
        known? (fn [a] (or (contains? edit/actions a) (contains? keymap/glue-actions a)))]
    (doseq [tbl [:insert :normal]]
      (is (= [] (:problems (keymap/check km tbl known?))) tbl))))

(deftest user-keymap-merges-and-unbinds
  (let [m (keymap/merge-keymaps (keymap/defaults) {:editing-mode :emacs :insert {"ctrl+f" "cljsh-accept-suggestion-and-run" "ctrl+t" nil}})]
    (is (= :emacs (:editing-mode m)))
    (is (= "cljsh-accept-suggestion-and-run" (get-in m [:insert "ctrl+f"])))
    (is (not (contains? (:insert m) "ctrl+t")))
    (is (= :yank (get-in m [:insert "ctrl+y"])))))

(deftest a-chord-lead-waits-for-the-next-key
  ;; Found in a Rex pane: Ctrl+X then Ctrl+E typed apart never matched,
  ;; since JLine binds Ctrl+X alone and waits only 10 ms after it.
  (let [bs [["ctrl+x ctrl+e" :edit-in-editor (k/sequences "ctrl+x ctrl+e")]
            ["ctrl+a" :beginning-of-line (k/sequences "ctrl+a")]]]
    (is (some #{"\u0018"} (keymap/chord-leads bs)))
    (is (= (set (k/sequences "ctrl+x")) (set (keymap/chord-leads bs))))
    (is (empty? (keymap/chord-leads (conj bs ["ctrl+x" :nothing (k/sequences "ctrl+x")])))
        "a lead bound on its own stays bound")))
