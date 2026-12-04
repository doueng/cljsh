(ns cljsh.parse
  "Pure parsing of what the user types. classify picks Clojure or a
  command line by the first character; parse turns a command line into
  data (see shape below); incomplete? says whether Enter should continue
  the line instead of running it.

  AST shape:
    {:op :list :items [{:pipeline P :then :and|:or|:seq|:bg|nil} ...]}
    P     = {:stages [S ...]}
    S     = {:op :cmd :words [W ...] :redirs [R ...] :assigns [[name W] ...]}
          | {:op :clj :form F :src s}        a parenthesised stage, threaded last
    W     = [part ...], part = {:lit s} | {:q s} | {:var n} | {:glob s} | {:tilde true} | {:clj F :src s}
    R     = {:fd 0|1|2 :op :<|:>|:>>|:dup :target W-or-fd}")

(def clj-starts #{\( \[ \{ \# \: \' \` \@ \\})

(declare scan-form)

(defn classify
  "Returns :clj when line is Clojure (first non-blank char is one of
  ( [ { # : ' ` @ or backslash), :blank when empty, else :shell. One mix:
  a leading form followed by a pipe, redirection, && or || is a command
  line whose first stage is that form, as in (ls) | wc -l, and so is one
  followed by a lone & (a Clojure job). *1, *2, *3 and *e are Clojure."
  [line]
  (let [t (clojure.string/triml (or line ""))]
    (cond (= "" t) :blank
          (clj-starts (first t))
          (let [e (when (or (#{\( \[ \{} (first t)) (and (= \# (first t)) (#{\( \{} (second t))))
                    (scan-form t 0))
                rest (when e (clojure.string/triml (subs t e)))]
            (if (and rest (re-find #"^(\||>|&&|<|&\s*$)" rest)) :shell :clj))
          ;; *1..*10 and *e alone: the REPL's output ring buffer and last error.
          (re-matches #"\*(?:10|[1-9]|e)" t) :clj
          :else :shell)))

;; ---------------------------------------------------------------- scanning

(defn scan-form
  "Index just past the Clojure form that starts at i in s (s[i] is an opening
  delimiter, or # before one), or nil when it is not closed. Skips strings,
  char literals and comments."
  [^String s i]
  (let [n (count s)]
    (loop [j i depth 0]
      (if (>= j n)
        nil
        (let [c (.charAt s j)]
          (case c
            (\( \[ \{) (recur (inc j) (inc depth))
            (\) \] \}) (if (= 1 depth) (inc j) (recur (inc j) (dec depth)))
            \" (let [e (loop [k (inc j)]
                          (cond (>= k n) nil
                                (= \\ (.charAt s k)) (recur (+ k 2))
                                (= \" (.charAt s k)) (inc k)
                                :else (recur (inc k))))]
                  (if e (recur e depth) nil))
            \\ (recur (+ j 2) depth)
            \; (let [e (clojure.string/index-of s "\n" j)] (if e (recur e depth) nil))
            (recur (inc j) depth)))))))

(defn clj-balanced?
  "True when every delimiter and string in Clojure source s is closed."
  [^String s]
  (let [n (count s)]
    (loop [j 0 stack ()]
      (if (>= j n)
        (empty? stack)
        (let [c (.charAt s j)]
          (case c
            (\( \[ \{) (recur (inc j) (conj stack c))
            (\) \] \}) (if (empty? stack) true (recur (inc j) (pop stack)))
            \" (let [e (loop [k (inc j)]
                          (cond (>= k n) nil
                                (= \\ (.charAt s k)) (recur (+ k 2))
                                (= \" (.charAt s k)) (inc k)
                                :else (recur (inc k))))]
                  (if e (recur e stack) false))
            \\ (recur (+ j 2) stack)
            \; (let [e (clojure.string/index-of s "\n" j)] (if e (recur e stack) (empty? stack)))
            (recur (inc j) stack)))))))

(defn- var-char? [c] (or (Character/isLetterOrDigit (char c)) (= c \_)))

(defn- rewrite-unit-literals
  "Rewrites bare byte/duration unit literals (e.g. 10kb, 1.5mib, 5m, 2h) inside
  Clojure forms outside strings and comments into (cljsh.std/unit-literal \"...\")
  so read-string accepts (> :size 10kb) without mangling quoted strings or BigDecimals."
  [^String src]
  (let [n (count src)
        sb (StringBuilder.)]
    (loop [i 0 q false]
      (if (>= i n)
        (str sb)
        (let [c (.charAt src i)]
          (cond
            q (do (.append sb c)
                  (if (and (= c \\) (< (inc i) n))
                    (do (.append sb (.charAt src (inc i))) (recur (+ i 2) true))
                    (recur (inc i) (not= c \"))))
            (= c \") (do (.append sb c) (recur (inc i) true))
            (= c \;) (let [e (or (clojure.string/index-of src "\n" i) n)]
                       (.append sb (subs src i e))
                       (recur e false))
            (and (Character/isDigit c)
                 (or (zero? i)
                     (let [p (.charAt src (dec i))]
                       (or (Character/isWhitespace p) (#{\( \[ \{ \,} p)))))
            (let [e (loop [k i]
                      (if (and (< k n)
                               (let [d (.charAt src k)]
                                 (or (Character/isLetterOrDigit d) (= d \.))))
                        (recur (inc k)) k))
                  tok (subs src i e)]
              ;; Exclude bare uppercase M (Clojure BigDecimal literal, e.g. 10M).
              (if (and (not (re-matches #"\d+(?:\.\d+)?M" tok))
                       (re-matches #"(?i)\d+(?:\.\d+)?(b|kb|mb|gb|tb|kib|mib|gib|tib|ms|s|m|h|d|w)" tok))
                (do (.append sb "(cljsh.std/unit-literal \"") (.append sb tok) (.append sb "\")") (recur e false))
                (do (.append sb tok) (recur e false))))
            :else (do (.append sb c) (recur (inc i) false))))))))

(defn- read-clj [src at]
  (try (binding [*read-eval* false] (read-string src))
       (catch Exception e
         (try (binding [*read-eval* false] (read-string (rewrite-unit-literals src)))
              (catch Exception _
                (throw (ex-info (str "cannot read Clojure: " (ex-message e)) {:at at :src src})))))))

(defn tokenize
  "Splits a command line into tokens: {:word [part ...] :start i :end j} or
  {:op kw :start i :end j}. Throws ex-info {:incomplete true} on an open
  quote or form."
  [^String s]
  (let [n (count s)
        incomplete (fn [what i] (throw (ex-info (str "unclosed " what) {:incomplete true :at i})))]
    (loop [i 0 toks [] word nil wstart nil]
      (let [flush (fn [toks] (if word (conj toks {:word word :start wstart :end i}) toks))
            add (fn [part] [(conj (or word []) part) (or wstart i)])]
        (if (>= i n)
          (flush toks)
          (let [c (.charAt s i)
                nxt (when (< (inc i) n) (.charAt s (inc i)))]
            (cond
              (Character/isWhitespace c) (recur (inc i) (flush toks) nil nil)

              (and (= c \#) (nil? word) (not (#{\( \{} nxt)))
              (flush toks)

              (and (= c \|) (= nxt \|)) (recur (+ i 2) (conj (flush toks) {:op :or :start i :end (+ i 2)}) nil nil)
              (= c \|) (recur (inc i) (conj (flush toks) {:op :pipe :start i :end (inc i)}) nil nil)
              (and (= c \&) (= nxt \&)) (recur (+ i 2) (conj (flush toks) {:op :and :start i :end (+ i 2)}) nil nil)
              (and (= c \&) (= nxt \>))
              (let [app (and (< (+ i 2) n) (= \> (.charAt s (+ i 2))))]
                (recur (if app (+ i 3) (+ i 2)) (conj (flush toks) {:op (if app :&>> :&>) :start i :end (+ i 2)}) nil nil))
              (= c \&) (recur (inc i) (conj (flush toks) {:op :bg :start i :end (inc i)}) nil nil)
              (= c \;) (recur (inc i) (conj (flush toks) {:op :seq :start i :end (inc i)}) nil nil)

              (or (= c \>) (= c \<))
              (let [fd-word (when (and word (= 1 (count word)) (:lit (first word)) (re-matches #"[0-2]" (:lit (first word)))) (Long/parseLong (:lit (first word))))
                    toks (if fd-word toks (flush toks))
                    fd (or fd-word (if (= c \<) 0 1))
                    start (or (and fd-word wstart) i)]
                (cond
                  (and (= c \>) (= nxt \&))
                  (let [m (re-find #"^[0-9]" (subs s (+ i 2)))]
                    (if m
                      (recur (+ i 3) (conj toks {:op :dup :fd fd :to (Long/parseLong m) :start start :end (+ i 3)}) nil nil)
                      (recur (+ i 2) (conj toks {:op :dup-word :fd fd :start start :end (+ i 2)}) nil nil)))
                  (and (= c \>) (= nxt \>)) (recur (+ i 2) (conj toks {:op :>> :fd fd :start start :end (+ i 2)}) nil nil)
                  :else (recur (inc i) (conj toks {:op (if (= c \<) :< :>) :fd fd :start start :end (inc i)}) nil nil)))

              (= c \') (let [e (clojure.string/index-of s "'" (inc i))]
                         (when-not e (incomplete "'" i))
                         (let [[w ws] (add {:q (subs s (inc i) e)})] (recur (inc e) toks w ws)))

              (= c \") (let [[parts e] (loop [k (inc i) parts [] buf (StringBuilder.)]
                                          (let [fl #(if (pos? (.length buf)) (conj parts {:q (str buf)}) parts)]
                                            (cond
                                              (>= k n) (incomplete "\"" i)
                                              (= \" (.charAt s k)) [(fl) (inc k)]
                                              (and (= \\ (.charAt s k)) (< (inc k) n) (#{\" \\ \$} (.charAt s (inc k))))
                                              (recur (+ k 2) parts (.append buf (.charAt s (inc k))))
                                              (and (= \$ (.charAt s k)) (< (inc k) n) (or (var-char? (.charAt s (inc k))) (#{\{ \?} (.charAt s (inc k)))))
                                              (let [[nm e] (cond (= \{ (.charAt s (inc k))) (let [e (clojure.string/index-of s "}" k)]
                                                                                              (when-not e (incomplete "${" k))
                                                                                              [(subs s (+ k 2) e) (inc e)])
                                                                 (= \? (.charAt s (inc k))) ["?" (+ k 2)]
                                                                 :else (let [e (loop [m (inc k)] (if (and (< m n) (var-char? (.charAt s m))) (recur (inc m)) m))]
                                                                         [(subs s (inc k) e) e]))]
                                                (recur e (conj (fl) {:var nm}) (StringBuilder.)))
                                              :else (recur (inc k) parts (.append buf (.charAt s k))))))
                                [w ws] (reduce (fn [[w ws] p] (let [w (conj (or w []) p)] [w (or ws i)])) [word wstart] (if (seq parts) parts [{:q ""}]))]
                            (recur e toks w ws))

              (= c \\) (if nxt
                          (let [[w ws] (add {:q (str nxt)})] (recur (+ i 2) toks w ws))
                          (incomplete "\\" i))

              (and (= c \$) nxt (or (var-char? nxt) (= nxt \{) (= nxt \?)))
              (let [[nm e] (cond (= nxt \{) (let [e (clojure.string/index-of s "}" i)]
                                               (when-not e (incomplete "${" i))
                                               [(subs s (+ i 2) e) (inc e)])
                                 (= nxt \?) ["?" (+ i 2)]
                                 :else (let [e (loop [m (inc i)] (if (and (< m n) (var-char? (.charAt s m))) (recur (inc m)) m))]
                                         [(subs s (inc i) e) e]))
                    [w ws] (add {:var nm})]
                (recur e toks w ws))

              (or (= c \() (and (= c \#) (#{\( \{} nxt)) (and (= c \[) (nil? word)) (and (= c \{) (nil? word)))
              (let [e (scan-form s i)]
                (when-not e (incomplete "(" i))
                (let [src (subs s i e)
                      [w ws] (add {:clj (read-clj src i) :src src})]
                  (recur e toks w ws)))

              (and (= c \~) (nil? word)) (let [[w ws] (add {:tilde true})] (recur (inc i) toks w ws))

              :else
              (let [e (loop [k i]
                        (if (and (< k n)
                                 (let [d (.charAt s k)]
                                   (not (or (Character/isWhitespace d) (#{\| \& \; \> \< \' \" \\ \$ \(} d)))))
                          (recur (inc k)) k))
                    e (max e (inc i))
                    txt (subs s i e)
                    [w ws] (add (if (re-find #"[*?\[]" txt) {:glob txt} {:lit txt}))]
                (recur e toks w ws)))))))))

;; ---------------------------------------------------------------- parsing

(def ^:private assign-re #"^([A-Za-z_][A-Za-z0-9_]*)=(.*)$")

(defn- stage [toks]
  (let [words (filter :word toks)]
    (if (and (= 1 (count toks)) (:word (first toks))
             (= 1 (count (:word (first toks)))) (:clj (first (:word (first toks)))))
      (let [p (first (:word (first toks)))] {:op :clj :form (:clj p) :src (:src p)})
      (loop [ts toks words [] redirs [] assigns []]
        (if-let [t (first ts)]
          (cond
            ;; Context-sensitive comparison operators inside `where :key > val` / `>=` / `<` / `<=`:
            ;; when the stage starts with `where` and we have [where <key>], treat > and <
            ;; (plus adjacent `=` for >= and <=) as operator words rather than redirections.
            (and (#{:< :>} (:op t))
                 (= 2 (count words))
                 (empty? redirs)
                 (= [{:lit "where"}] (first words)))
            (let [op-str (name (:op t))
                  nxt (second ts)
                  first-part (first (:word nxt))
                  adj-eq? (and (:word nxt) (= (:end t) (:start nxt))
                               (:lit first-part) (clojure.string/starts-with? (:lit first-part) "="))]
              (if adj-eq?
                (let [rest-lit (subs (:lit first-part) 1)
                      rem-word (cond-> (vec (rest (:word nxt)))
                                 (not= "" rest-lit) (#(into [{:lit rest-lit}] %)))
                      rem-ts (if (seq rem-word)
                               (cons (assoc nxt :word rem-word :start (inc (:start nxt))) (nnext ts))
                               (nnext ts))]
                  (recur rem-ts (conj words [{:lit (str op-str "=")}]) redirs assigns))
                (recur (next ts) (conj words [{:lit op-str}]) redirs assigns)))

            (#{:< :> :>> :&> :&>> :dup-word} (:op t))
            (let [target (second ts)]
              (when-not (:word target) (throw (ex-info (str "missing target for " (name (:op t))) {:at (:start t)})))
              (let [rs (case (:op t)
                         :&> [{:fd 1 :op :> :target (:word target)} {:fd 2 :op :dup :target 1}]
                         :&>> [{:fd 1 :op :>> :target (:word target)} {:fd 2 :op :dup :target 1}]
                         :dup-word [{:fd (:fd t) :op :> :target (:word target)}]
                         [{:fd (:fd t) :op (:op t) :target (:word target)}])]
                (recur (nnext ts) words (into redirs rs) assigns)))
            (= :dup (:op t)) (recur (next ts) words (conj redirs {:fd (:fd t) :op :dup :target (:to t)}) assigns)
            (:word t)
            (let [w (:word t)
                  m (and (empty? words) (:lit (first w)) (re-matches assign-re (:lit (first w))))]
              (if m
                (recur (next ts) words redirs (conj assigns [(nth m 1) (into (if (= "" (nth m 2)) [] [{:lit (nth m 2)}]) (rest w))]))
                (recur (next ts) (conj words w) redirs assigns)))
            :else (throw (ex-info (str "unexpected " (name (:op t))) {:at (:start t)})))
          (let [p (first (first words))]
            (if (and (= 1 (count words)) (= 1 (count (first words))) (:clj p) (empty? assigns))
              {:op :clj :form (:clj p) :src (:src p) :redirs redirs}
              {:op :cmd :words words :redirs redirs :assigns assigns})))))))

(defn parse
  "Parses a command line into the AST described in the ns doc."
  [line]
  (let [toks (tokenize line)
        conn #{:and :or :seq :bg}]
    (loop [ts toks items [] stages [] cur []]
      (let [t (first ts)
            end-stage (fn [] (when (empty? cur) (throw (ex-info "empty command" {:at (:start t) :incomplete (nil? t)})))
                        (conj stages (stage cur)))]
        (cond
          (nil? t) (cond (and (empty? cur) (empty? stages)) {:op :list :items items}
                         (empty? cur) (throw (ex-info "pipe needs a command after it" {:incomplete true}))
                         :else {:op :list :items (conj items {:pipeline {:stages (end-stage)} :then nil})})
          (= :pipe (:op t)) (recur (next ts) items (end-stage) [])
          (conn (:op t))
          (if (and (empty? cur) (empty? stages))
            (throw (ex-info (str "unexpected " (name (:op t))) {:at (:start t)}))
            (let [st (end-stage)]
              (when (and (#{:and :or} (:op t)) (nil? (next ts)))
                (throw (ex-info (str "needs a command after " (name (:op t))) {:incomplete true})))
              (recur (next ts) (conj items {:pipeline {:stages st} :then (:op t)}) [] [])))
          :else (recur (next ts) items stages (conj cur t)))))))

(defn incomplete?
  "True when Enter should continue the line: an open quote, paren or
  string, a trailing pipe, && or ||, or a trailing backslash."
  [line]
  (case (classify line)
    :blank false
    :clj (not (clj-balanced? line))
    :shell (try (parse line) false
                (catch clojure.lang.ExceptionInfo e (boolean (:incomplete (ex-data e))))
                (catch Exception _ false))))
