(ns cljsh.parinfer
  "Multi-line Clojure at the prompt, the parinfer way: indentation says where
  each form ends. Enter inside an open form starts a new line indented under
  it; Enter on a blank line closes every open form where its indentation
  ends and runs the line. Unlike parinfer's indent mode this only inserts
  closers, so it never drops one you typed."
  (:require [clojure.string :as str]))

(def ^:private closer {\( \) \[ \] \{ \}})

(defn- scan-line
  "Scans one line from state {:stack [[col ch] ...] :in-string? bool}.
  Returns the new state and :comment, the index where a ; comment starts."
  [^String line state]
  (let [n (count line)]
    (loop [i 0 stack (:stack state) in-str (:in-string? state)]
      (if (>= i n)
        {:stack stack :in-string? in-str :comment nil}
        (let [c (.charAt line i)]
          (cond
            in-str (cond (= c \\) (recur (+ i 2) stack true)
                         (= c \") (recur (inc i) stack false)
                         :else (recur (inc i) stack true))
            (= c \\) (recur (+ i 2) stack false) ; a char literal such as \( or \;
            (= c \") (recur (inc i) stack true)
            (= c \;) {:stack stack :in-string? false :comment i}
            (closer c) (recur (inc i) (conj stack [i c]) false)
            (#{\) \] \}} c) (recur (inc i)
                                   (if (and (seq stack) (= c (closer (second (peek stack))))) (pop stack) stack)
                                   false)
            :else (recur (inc i) stack false)))))))

(defn- indent-of [^String line] (count (take-while #(= \space %) line)))

(defn- append-closers
  "Line with closers added at the end of its code, before a comment."
  [^String line comment closers]
  (if (empty? closers)
    line
    (let [cut (if comment (count (str/trimr (subs line 0 comment))) (count (str/trimr line)))]
      (str (subs line 0 cut) (apply str closers) (subs line cut)))))

(defn analyze
  "{:stack [[col ch] ...] :in-string? bool} after all of s."
  [s]
  (reduce (fn [st line] (select-keys (scan-line line st) [:stack :in-string?]))
          {:stack [] :in-string? false} (str/split s #"\n" -1)))

(defn close
  "s with each open form closed at the end of the last line before a line
  indented at or left of its opening bracket, or at the very end. nil when a
  string is still open."
  [s]
  (let [lines (vec (str/split s #"\n" -1))]
    (loop [i 0 st {:stack [] :in-string? false} out lines last-code nil]
      (if (= i (count lines))
        (when-not (:in-string? st)
          (let [closers (map (comp closer second) (rseq (:stack st)))]
            (str/join "\n" (if last-code
                               (update out (:i last-code) append-closers (:comment last-code) closers)
                               out))))
        (let [line (nth lines i)
              blank? (str/blank? (if-let [c (:comment (scan-line line st))] (subs line 0 c) line))
              ;; A line that starts outside a string closes the forms it is not inside.
              [st out] (if (or blank? (:in-string? st) (nil? last-code))
                         [st out]
                         (let [k (indent-of line)
                               stack (:stack st)
                               keep (vec (take-while #(< (first %) k) stack))
                               closed (map (comp closer second) (rseq (subvec stack (count keep))))]
                           [(assoc st :stack keep)
                            (update out (:i last-code) append-closers (:comment last-code) closed)]))
              ;; Columns are recorded in the line as typed, before closers are added.
              r (scan-line line st)]
          (recur (inc i) (select-keys r [:stack :in-string?])
                 out (if blank? last-code {:i i :comment (:comment r)})))))))

(defn indent
  "Spaces to start a new line after s: under the innermost open form, two
  in from a ( and one in from a [ or {; none outside any form."
  [s]
  (let [{:keys [stack]} (analyze s)]
    (if-let [[col ch] (peek stack)]
      (+ col (if (= ch \() 2 1))
      0)))
