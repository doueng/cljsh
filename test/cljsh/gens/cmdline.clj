(ns cljsh.gens.cmdline
  "Generators for command lines (test.check style: generators live apart from the
  properties in cljsh.parse-property-test, which judge them).
  gen-case yields {:items [{:stages [[word ...] ...] :then op} ...]} where a
  word is a vector of [kind text] parts; render prints it as source."
  (:require [clojure.string :as str]
            [clojure.test.check.generators :as gen]))

(def gen-plain
  "A word part without any shell meaning."
  (gen/fmap #(apply str %) (gen/not-empty (gen/vector (gen/elements (seq "abcxyzABC019_-.,+=@%/")) 1 6))))

(def gen-quoted
  "Text that needs quotes: spaces and shell operators."
  (gen/fmap #(apply str %) (gen/vector (gen/elements (seq "ab |&;<>()$*?#~'\"\\ ")) 0 6)))

(def gen-part
  (gen/frequency [[6 (gen/fmap (fn [s] [:plain s]) gen-plain)]
                  [2 (gen/fmap (fn [s] [:single s]) (gen/such-that #(not (str/includes? % "'")) gen-quoted 50))]
                  [2 (gen/fmap (fn [s] [:double s]) gen-quoted)]
                  [1 (gen/fmap (fn [s] [:escaped s]) (gen/elements [" " "|" "&" ";" "$" "(" "'" "\"" "*"]))]]))

(def gen-word (gen/not-empty (gen/vector gen-part 1 3)))

(def gen-command
  ;; First word is plain and without = so it is never an assignment or comment.
  (gen/let [cmd (gen/such-that #(not (clojure.string/includes? % "=")) gen-plain 100)
            args (gen/vector gen-word 0 4)]
    (into [[[:plain (str "c" cmd)]]] args)))

(def gen-pipeline (gen/not-empty (gen/vector gen-command 1 3)))

(def gen-case
  (gen/let [pipes (gen/not-empty (gen/vector gen-pipeline 1 3))
            ops (gen/vector (gen/elements [:and :or :seq]) (count pipes))
            bg gen/boolean]
    {:items (mapv (fn [p op i] {:stages p :then (if (= i (dec (count pipes))) (when bg :bg) op)})
                  pipes ops (range))}))

(defn- dq [s] (str/replace s #"([\"\\$])" "\\\\$1"))

(defn render-part [[k s]]
  (case k
    :plain s
    :single (str "'" s "'")
    :double (str "\"" (dq s) "\"")
    :escaped (str "\\" s)))

(defn render
  "Source text of a generated case."
  [{:keys [items]}]
  (str/join " "
            (for [{:keys [stages then]} items]
              (str (str/join " | " (for [st stages] (str/join " " (for [w st] (apply str (map render-part w))))))
                   (case then :and " &&" :or " ||" :seq ";" :bg " &" nil "")))))

(defn expected
  "What each stage's words should parse to: plain text per word."
  [{:keys [items]}]
  (vec (for [{:keys [stages then]} items]
         {:stages (vec (for [st stages] (vec (for [w st] (apply str (map second w))))))
          :then then})))

(def gen-text
  "Any text, including broken quotes and parens, for totality checks."
  (gen/fmap #(apply str %) (gen/vector (gen/frequency [[5 gen/char-ascii] [1 (gen/elements (seq "()[]{}'\"|&;<>$\\#"))]]) 0 40)))

(def gen-cell
  (gen/one-of [gen/small-integer gen/boolean (gen/fmap #(apply str %) (gen/vector gen/char-alphanumeric 0 8)) (gen/return nil)]))

(def gen-rows
  "Seqs of flat maps with keyword keys, as built-ins return."
  (gen/vector (gen/map (gen/elements [:name :size :type :pid :user :x-y]) gen-cell {:max-elements 5}) 0 30))

(def gen-lines
  "Strings without newlines."
  (gen/vector (gen/fmap #(apply str %) (gen/vector (gen/such-that #(not (#{\newline \return} %)) gen/char 20) 0 12)) 0 20))
