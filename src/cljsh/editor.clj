(ns cljsh.editor
  "cljsh's line editor: reads keys (cljsh.term), steps
  the buffer (cljsh.edit, and cljsh.vi in normal mode), and draws it
  (cljsh.screen) with colours, the history autosuggestion, a completion menu
  and Ctrl+R search. handle is the editor as a function from a state and a
  key to the next state; read-line! is the loop around it. It runs the same
  on bb and fastbb, since it needs nothing but libc and System/in."
  (:require [clojure.string :as str]
            [cljsh.screen :as screen]
            [cljsh.term :as term]))

(def cursor-insert "\u001b[?25l")             ; no cursor in insert mode
(def cursor-normal "\u001b[?25h\u001b[4 q")   ; underscore in normal mode
(def cursor-command "\u001b[?25h\u001b[0 q")  ; a command gets the terminal's cursor

(def cont-prompt "The prompt of each line after the first." "\u00a0. ")

;; ------------------------------------------------------------ bindings

(def ^:private named-widgets
  "JLine widget names a keymap may still use, as editor actions."
  {"history-incremental-search-backward" :search-backward
   "clear-screen" :clear-screen
   "complete-word" :complete "expand-or-complete" :complete "menu-complete" :complete
   "accept-line" :accept
   "cljsh-accept-suggestion-and-run" :accept-suggestion-and-run
   "up-history" :up "up-line-or-history" :up "up-line-or-search" :up
   "down-history" :down "down-line-or-history" :down "down-line-or-search" :down
   "undo" :undo "vi-cmd-mode" :vi-cmd-mode "redisplay" :nothing "redraw-line" :nothing
   "beep" :nothing})

(defn widget-action
  "The action a keymap string names: one of named-widgets, or an editor
  action of the same name (backward-kill-word), or nil."
  [s known?]
  (or (named-widgets s) (let [k (keyword s)] (when (known? k) k))))

(def ^:private base-insert
  "Keys the editor has before the keymap: Enter, Backspace, arrows, Home,
  End, Delete, Ctrl+_ undo."
  {"\r" :enter "\n" :enter
   "\u007f" :backward-delete-char "\b" :backward-delete-char
   "\u001b[D" :backward-char "\u001bOD" :backward-char
   "\u001b[C" :forward-char "\u001bOC" :forward-char
   "\u001b[A" :up "\u001bOA" :up "\u001b[B" :down "\u001bOB" :down
   "\u001b[H" :beginning-of-line "\u001bOH" :beginning-of-line "\u001b[1~" :beginning-of-line
   "\u001b[F" :end-of-line "\u001bOF" :end-of-line "\u001b[4~" :end-of-line
   "\u001b[3~" :delete-char
   "\u001f" :undo
   "\u001bp" :toggle-preview
   "\u001be" :explore})

(def ^:private base-normal
  {"\r" :enter "\n" :enter
   "\u001b" :nothing
   "\u007f" :backward-char "\b" :backward-char
   "\u001b[D" :backward-char "\u001bOD" :backward-char
   "\u001b[C" :forward-char "\u001bOC" :forward-char
   "\u001b[A" :up "\u001bOA" :up "\u001b[B" :down "\u001bOB" :down
   "\u001b[H" :beginning-of-line "\u001b[F" :end-of-line "\u001b[3~" :delete-char
   "u" :undo})

(defn tries
  "The key lookups for insert and normal mode from a prepared keymap
  (cljsh.keymap/prepare), with the problems found: unknown widget names."
  [km known?]
  (let [problems (atom [])
        table (fn [base tbl]
                (into base
                      (for [[k a seqs] (get km tbl)
                            :let [act (if (string? a)
                                        (or (widget-action a known?)
                                            (do (swap! problems conj (str "keymap: " k ": no widget " a)) nil))
                                        a)]
                            :when act
                            s seqs]
                        [s act])))
        vi? (not= :emacs (:editing-mode km))
        ins (table (cond-> base-insert vi? (assoc "\u001b" :vi-cmd-mode)) :insert)
        nor (table base-normal :normal)]
    {:insert (term/trie ins) :normal (term/trie nor) :problems @problems}))

;; ------------------------------------------------------------ state

(defn fresh
  "The editor's state for a new line: cljsh.edit's state, the mode, the
  undo list, and no menu, search or completion under way."
  [edit-state]
  (assoc edit-state :mode :insert :undo [] :comp nil :search nil :preview? false))

(defn- set-text
  "buf and cur set as typing does: any yank, history or token cycle ends."
  [es buf cur]
  (assoc es :buf buf :cur cur :yank nil :hist nil :tok nil :arg nil :last :self-insert))

(defn- insert [es s]
  (let [{:keys [buf cur]} es]
    (set-text es (str (subs buf 0 cur) s (subs buf cur)) (+ cur (count s)))))

(defn suggestion
  "The rest of the newest history line that starts with buf and is longer,
  or nil: the autosuggestion."
  [buf hist]
  (when-not (str/blank? buf)
    (some (fn [l] (when (and (str/starts-with? l buf) (> (count l) (count buf))) (subs l (count buf))))
          (rseq (vec hist)))))

(defn- common-prefix [xs]
  (reduce (fn [a b] (subs a 0 (count (take-while true? (map = a b))))) xs))

(defn- complete
  "Tab: the word at the cursor completed, the common start of several
  candidates inserted with the menu shown, or the next candidate taken
  when the menu is up."
  [es ctx]
  (let [{:keys [buf cur comp]} es]
    (if (and comp (> (count (:cands comp)) 1) (= buf (:shown comp)))
      (let [i (mod (inc (:idx comp)) (count (:cands comp)))
            v (:value (nth (:cands comp) i))
            {:keys [start end]} comp
            nb (str (subs buf 0 start) v (subs buf end))]
        (assoc (set-text es nb (+ start (count v)))
               :comp (assoc comp :idx i :end (+ start (count v)) :shown nb)))
      (let [{:keys [start candidates]} ((:complete ctx) buf cur)
            word (subs buf start cur)]
        (case (count candidates)
          0 es
          1 (let [{:keys [value complete]} (first candidates)
                  v (str value (when complete " "))
                  nb (str (subs buf 0 start) v (subs buf cur))]
              (set-text es nb (+ start (count v))))
          (let [p (common-prefix (map :value candidates))
                es (if (> (count p) (count word))
                     (set-text es (str (subs buf 0 start) p (subs buf cur)) (+ start (count p)))
                     es)]
            (assoc es :comp {:cands candidates :idx -1 :start start :end (+ start (max (count p) (count word)))
                             :shown (:buf es)})))))))

(defn- search-step
  "Ctrl+R search: from index idx back, the newest line containing pat."
  [hist pat idx]
  (first (for [i (range (dec idx) -1 -1) :let [l (nth hist i)] :when (str/includes? l pat)] [i l])))

(defn- search-key
  "A key while Ctrl+R searches: text narrows, Ctrl+R goes older, Backspace
  widens, Ctrl+G or Escape gives the line back, Enter runs the match, and
  any other key takes the match and acts."
  [es [kind v :as key] ctx handle]
  (let [{:keys [pat idx hit saved matches]} (:search es)
        hist ((:history ctx))
        sfn (:search-fn ctx)
        show (fn [es pat from fresh?]
               (if (and sfn (not (str/blank? pat)))
                 (let [ms (if fresh? (vec (sfn pat)) (or matches (vec (sfn pat))))
                       pos (if fresh? 0 (inc (or idx -1)))
                       l (when (< pos (count ms)) (nth ms pos))]
                   (if l
                     (assoc (set-text es l (or (str/index-of l pat) 0))
                            :search {:pat pat :idx pos :hit l :saved saved :matches ms})
                     (assoc-in es [:search :pat] pat)))
                 (let [[i l] (search-step hist pat from)]
                   (if l
                     (assoc (set-text es l (or (str/index-of l pat) 0))
                            :search {:pat pat :idx i :hit l :saved saved :matches nil})
                     (assoc-in es [:search :pat] pat)))))]
    (cond
      (= kind :text) (show es (str pat v) (if hit (inc (or idx 0)) (count hist)) true)
      (= v :search-backward) (show es pat (or idx (count hist)) false)
      (= v :backward-delete-char) (show es (subs pat 0 (max 0 (dec (count pat)))) (count hist) true)
      (#{:cancel :vi-cmd-mode :nothing} v) (assoc (set-text es (first saved) (second saved)) :search nil)
      (= kind :ignore) (assoc (set-text es (first saved) (second saved)) :search nil)
      :else (handle (assoc es :search nil :cur (count (:buf es))) key ctx))))

(defn handle
  "The editor state after key, one of term/read-key's results. ctx holds
  the functions the editor calls: :step (cljsh.edit/step with the history),
  :vi (cljsh.vi/step), :clamp (cljsh.vi/clamp), :enter (cljsh.edit/enter),
  :incomplete? (cljsh.parse/incomplete?), :history (the lines), :complete
  (cljsh.complete/complete). A finished line has :done [:accept line],
  [:eof] or [:cancel]; :fx holds what the terminal must do first
  (:clear-screen, :edit-in-editor)."
  [es [kind v :as key] ctx]
  (let [es (dissoc es :fx :done)
        before (select-keys es [:buf :cur])
        normal? (= :normal (:mode es))
        es (cond-> es (not= v :complete) (assoc :comp nil))
        nx (cond
             (:search es) (search-key es key ctx handle)
             (= kind :eof) (assoc es :done [:eof])
             (= kind :ignore) es
             (= kind :paste) (insert es (str/replace v #"\r\n?" "\n"))
             (= kind :text) (if normal? ((:vi ctx) es v) (insert es v))
             :else
             (case v
               :nothing es
               :enter (let [{:keys [buf cur]} es
                            e ((:enter ctx) buf cur)]
                        (cond
                          (and (= e :accept) ((:incomplete? ctx) buf)) (set-text es (str buf "\n") (inc (count buf)))
                          (= e :accept) (assoc es :done [:accept buf])
                          (= :insert (first e)) (insert es (second e))
                          :else (assoc es :buf (second e) :cur (count (second e)) :done [:accept (second e)])))
               :accept (assoc es :done [:accept (:buf es)])
               :accept-suggestion-and-run (let [s (suggestion (:buf es) ((:history ctx)))
                                                b (str (:buf es) s)]
                                            (assoc es :buf b :cur (count b) :done [:accept b]))
               :vi-cmd-mode (let [{:keys [buf cur]} es]
                              ((:clamp ctx) (assoc es :mode :normal :cur (if (and (pos? cur) (not= \newline (.charAt ^String buf (dec cur)))) (dec cur) cur))))
               :undo (if-let [u (peek (:undo es))]
                       (-> (set-text es (:buf u) (:cur u)) (assoc :undo (pop (:undo es))))
                       es)
               :complete (complete es ctx)
               :prevd-if-empty (if (empty? (:buf es)) (assoc es :buf "prevd" :cur 5 :done [:accept "prevd"]) es)
               :nextd-if-empty (if (empty? (:buf es)) (assoc es :buf "nextd" :cur 5 :done [:accept "nextd"]) (complete es ctx))
               :search-backward (let [es (assoc es :search {:pat "" :idx nil :hit nil :saved [(:buf es) (:cur es)]})]
                                  es)
               :toggle-preview (update es :preview? not)
               (:clear-screen :edit-in-editor :explore) (assoc es :fx [v])
               ;; Forward at the end of the line takes the autosuggestion.
               (:forward-char :end-of-line)
               (let [{:keys [buf cur]} es
                     s (when (and (= cur (count buf)) (not normal?)) (suggestion buf ((:history ctx))))]
                 (if s (set-text es (str buf s) (+ cur (count s))) ((:step ctx) es v)))
               (let [nx ((:step ctx) es v)]
                 (case (:signal nx)
                   :eof (assoc nx :done [:eof])
                   :cancel (assoc es :done [:cancel])
                   nx))))
        nx (if (and (= :normal (:mode nx)) (not (:done nx)) (not= kind :text)) ((:clamp ctx) nx) nx)]
    (if (and (not= (:buf nx) (:buf before)) (not= v :undo) (not (and (= :self-insert (:last nx)) (= :self-insert (:last es)) (= kind :text))))
      (update nx :undo #(vec (take-last 100 (conj (or % []) before))))
      nx)))

;; ------------------------------------------------------------ drawing

(defn view
  "What screen/render draws for state es."
  [es {:keys [prompt width spans schema-hint preview history-now]}]
  (let [{:keys [buf cur comp search mode done preview?]} es
        hist (when history-now (history-now))
        sug (when (and (not done) (not search) (= mode :insert) (= cur (count buf)) (seq hist))
              (suggestion buf hist))
        computed-spans (or (when spans
                             (try (spans buf cur)
                                  (catch clojure.lang.ArityException _ (spans buf))
                                  (catch Throwable _ [])))
                           [])
        hint (when (and (not done) (not search) (not (and comp (> (count (:cands comp)) 1))) schema-hint)
               (try (schema-hint buf cur) (catch Throwable _ nil)))
        prev-lines (when (and preview? (not done) (not search) (not (and comp (> (count (:cands comp)) 1))) preview)
                     (try (preview buf width) (catch Throwable _ nil)))]
    {:prompt prompt :cont cont-prompt :buf buf :cur (if done (count buf) cur)
     :spans computed-spans
     :suggestion (when-not done sug)
     :below (cond
              done nil
              search [(str "bck-i-search: " (:pat search) "_")]
              (and comp (> (count (:cands comp)) 1))
              (screen/menu-lines (mapv #(or (:display %) (:value %)) (:cands comp)) (:idx comp) width 10)
              (seq prev-lines) (cond-> (vec prev-lines) hint (conj hint))
              hint [hint])
     :width width}))

;; ------------------------------------------------------------ the loop

(defn read-line!
  "Reads one line on the terminal after printing prompt. Returns the line,
  \"\" for Ctrl+C, or nil at Ctrl+D on an empty line or the end of input.
  ctx: as handle's, plus :tries (insert and normal mode), :spans,
  :edit-state (a fresh cljsh.edit state), and :effect, called with an
  effect and the state, returning the state after it."
  [prompt ctx]
  (let [i (str/last-index-of prompt "\n")
        head (if i (subs prompt 0 (inc i)) "")
        tail (if i (subs prompt (inc i)) prompt)
        row (atom 0)
        draw! (fn [es]
                (let [{:keys [out] r :row} (screen/render (assoc (view es (assoc ctx :prompt tail :width (term/width))) :prev-row @row))]
                  (reset! row r)
                  (term/emit! out)))]
    (term/emit! (str cursor-insert head "\u001b[?2004h"))
    ;; The empty line draws before the edit state exists: at the first
    ;; prompt, (:edit-state ctx) waits for the rest of cljsh to load.
    (draw! (fresh {:buf "" :cur 0}))
    (let [es0 (fresh ((:edit-state ctx)))]
      (loop [es es0]
        (let [key (term/read-key ((:tries ctx) (:mode es)))
              nx (handle es key ctx)
              nx (reduce (fn [s fx] ((:effect ctx) fx s)) nx (:fx nx))]
          (when (not= (:mode es) (:mode nx))
            (term/emit! (if (= :normal (:mode nx)) cursor-normal cursor-insert)))
          (cond
            (:done nx)
            (do (draw! nx)
                (term/emit! "\r\n\u001b[?2004l")
                (let [[how line] (:done nx)]
                  (case how :accept line :cancel "" :eof nil)))
            (some #{:clear-screen} (:fx nx))
            (do (term/emit! (str "\u001b[H\u001b[2J" head)) (reset! row 0) (draw! nx) (recur nx))
            :else
            (do (when-not (term/input-waiting?) (draw! nx)) (recur nx))))))))
