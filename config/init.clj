;; cljsh config (T247): plain Clojure, loaded into the user namespace at start.
;; Functions from cljsh.api are referred: defalias, defcmd, set-prompt!, sh,
;; lines, run, getenv, setenv!, ls, ps, df, open, from, to, parse, http-get.

;; Your fish aliases (desktop/configs/fish/conf.d/aliases.fish). ls, ps and df
;; are cljsh's structured built-ins; ^ls is the program.
(defalias "ll" "^ls -lh --color=auto")
(defalias "l" "^ls -lh --color=auto")
(defalias "la" "ls -a")
(defalias "lla" "^ls -lha --color=auto")
(defalias "sl" "ls")
(defalias "dc" "cd")
(defalias "vi" "nvim")
(defalias "iv" "nvim")
(defalias "vim" "nvim")
(defalias "week" "date +%V")
(defalias "exe" "chmod 755")
(defalias "wa" "which -a")
(defalias "tree" "tree -I node_modules")
(defalias "cdd" "cd ~/Downloads")

;; gg: cd to the root of the git work tree.
(defcmd "gg" (fn [& _] (run (str "cd " (clojure.string/trim (sh "git rev-parse --show-toplevel")))) nil))

;; battery: the charge as a number, so (battery) composes.
(defcmd "battery" (fn [& _] (parse-long (clojure.string/trim (slurp "/sys/class/power_supply/macsmc-battery/capacity")))))

;; The prompt is fish's (🐟, cell markers, folder in bold magenta). To change it:
;; (set-prompt! (fn [] (str (cwd) " λ ")))
