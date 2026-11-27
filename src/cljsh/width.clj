(ns cljsh.width
  "Display columns of text, as the terminal draws it: CJK and emoji take
  two, combining marks and joiners none. JLine's wcwidth, through
  AttributedString (bb does not expose WCWidth itself)."
  (:import [org.jline.utils AttributedString]))

(defn- ascii? [^String s] (every? #(< 31 (int %) 127) s))

(defn display-width
  "Columns s takes on a terminal."
  [^String s]
  (if (ascii? s) (count s) (.columnLength (AttributedString. s))))

(defn cut
  "The longest start of s that fits in w columns."
  [^String s w]
  (if (ascii? s)
    (subs s 0 (min w (count s)))
    (str (.columnSubSequence (AttributedString. s) 0 (int w)))))
