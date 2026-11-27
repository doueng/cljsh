(ns cljsh.prompt
  "The prompt, and the instant prompt: main prints the default prompt as
  soon as bb has started, before JLine and the editor load, and the editor
  erases and redraws it when it is ready (docs/design.html step 12)."
  (:require [clojure.string :as str]
            [cljsh.state :as st]
            [cljsh.width :as width]))

(defn- git-root [dir]
  (loop [f (java.io.File. ^String dir)]
    (when f
      (if (.exists (java.io.File. f ".git")) (str f) (recur (.getParentFile f))))))

(defn prompt-cwd
  "The folder as fish's set_prompt_cwd shows it: repo name plus path inside
  a git work tree, else the path with ~ for home."
  []
  (let [cwd @st/cwd]
    (if-let [root (git-root cwd)]
      (str/lower-case (str (.getName (java.io.File. ^String root)) (subs cwd (count root))))
      (let [h (st/home)] (if (str/starts-with? cwd h) (str "~" (subs cwd (count h))) cwd)))))

(defn default-prompt
  "Your fish prompt: 🐟, a no-break-space cell marker, the folder in bold
  bright magenta, a second line with the marker; the exit code in red
  when the last command failed."
  []
  (let [code @st/last-exit]
    (str "🐟\u00a0\u001b[1;95m" (prompt-cwd) "\u001b[0m"
         (when-not (zero? code) (str " \u001b[31m" code "\u001b[0m"))
         "\n\u00a0  ")))

(defn prompt-str []
  (or (when-let [f @st/prompt-fn] (try (f) (catch Throwable _ nil))) (default-prompt)))

(defonce ^{:doc "The text the instant prompt printed, until the editor erases it."}
  early (atom nil))

(defn print-early!
  "Prints the default prompt and hides the cursor (insert mode, T223), so
  the person sees a prompt while the editor loads. Keys typed meanwhile wait
  in the terminal's input queue for the editor."
  []
  (let [p (default-prompt)]
    (reset! early p)
    (print (str "\u001b[?25l" p))
    (flush)))

(defn- strip-ansi [s] (str/replace s #"\u001b\[[0-9;?]*[ -/]*[@-~]" ""))

(defn- cols
  "Terminal columns of s: wide characters (emoji, CJK) take two, combining
  marks none."
  [s]
  (width/display-width (strip-ansi s)))

(defn erase-code
  "The escape codes that move from the end of printed prompt p back to its
  first column and clear to the end of the screen, on a terminal width
  columns wide."
  [p width]
  (let [width (max 1 width)
        rows (reduce + (for [line (str/split p #"\n" -1)]
                         (max 1 (quot (+ (cols line) (dec width)) width))))
        up (dec rows)]
    (str "\r" (when (pos? up) (str "\u001b[" up "A")) "\u001b[J")))

(defonce ^{:doc "Puts back the terminal modes main found (echo on); set by main."}
  restore-tty (atom nil))

(defn restore-tty! [] (when-let [f @restore-tty] (f)))

(defn take-early!
  "The erase code for the instant prompt, once, after turning the
  terminal's echo back on; nil when none was printed."
  [width]
  (restore-tty!)
  (when-let [p @early]
    (reset! early nil)
    (erase-code p width)))
