;; An example cljsh config: plain Clojure, loaded into the user namespace at start.
;; Functions from cljsh.api are referred: defalias, defcmd, set-prompt!,
;; set-prompt-symbol!, sh, lines, run, getenv, setenv!, ls, ps, df, which, open,
;; from, to, parse, http-get.

;; Aliases carried over from a fish config, each run by
;; cljsh's data commands so it returns data, as ls does: ls -l adds :user
;; :group, which and find are cljsh's too. ^ls, ^which, ^tree and
;; ^date are the programs.
(defalias "ll" "ls -l")
(defalias "l" "ls -l")
(defalias "la" "ls -a")
(defalias "lla" "ls -la")
(defalias "sl" "ls")
(defalias "dc" "cd")
(defalias "vi" "nvim")
(defalias "iv" "nvim")
(defalias "vim" "nvim")
(defalias "wa" "which -a")
;; tree: every file below as a map with :path, node_modules and hidden ones left out.
(defalias "tree" "find -exclude node_modules -exclude '.*'")
(defalias "cdd" "cd ~/Downloads")

;; week: the ISO week number, a number.
(defn iso-week
  "The ISO 8601 week of date (a java.time.LocalDate), by hand: bb has no IsoFields."
  [^java.time.LocalDate d]
  (let [weeks (fn [y] (let [jan1 (.getValue (.getDayOfWeek (java.time.LocalDate/of (int y) 1 1)))]
                        (if (or (= 4 jan1) (and (= 3 jan1) (.isLeapYear (java.time.LocalDate/of (int y) 1 1)))) 53 52)))
        y (.getYear d)
        w (quot (+ (- (.getDayOfYear d) (.getValue (.getDayOfWeek d))) 10) 7)]
    (cond (< w 1) (weeks (dec y))
          (> w (weeks y)) 1
          :else w)))
(defcmd "week" (fn [& _] (iso-week (java.time.LocalDate/now))))

;; exe: chmod 755, then the files as ls shows them.
(defcmd "exe" (fn [& files]
                (doseq [f files]
                  (java.nio.file.Files/setPosixFilePermissions
                   (.resolve (java.nio.file.Paths/get (cwd) (into-array String [])) ^String f)
                   (java.nio.file.attribute.PosixFilePermissions/fromString "rwxr-xr-x")))
                (apply ls files)))

;; gg: cd to the root of the git work tree.
(defcmd "gg" (fn [& _] (run (str "cd " (clojure.string/trim (sh "git rev-parse --show-toplevel")))) nil))

;; battery: the charge as a number, so (battery) composes.
(defcmd "battery" (fn [& _] (some->> (seq (.listFiles (java.io.File. "/sys/class/power_supply")))
                                     (map #(java.io.File. % "capacity"))
                                     (filter #(.canRead %))
                                     first slurp clojure.string/trim parse-long)))

;; The prompt is fish's (🐟, cell markers, folder in bold magenta). To give
;; it a symbol before the input: (set-prompt-symbol! "λ"). To replace it:
;; (set-prompt! (fn [] (str (cwd) " λ ")))
