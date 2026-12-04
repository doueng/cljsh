(ns cljsh.posix
  "The libc calls a shell needs, through babashka.ffi: pipes, posix_spawnp
  into a process group, waitpid, the terminal's foreground group and
  signals. Linux constants (same on aarch64 and x86_64)."
  (:require [babashka.ffi :as ffi]))


(def SIGINT 2) (def SIGQUIT 3) (def SIGKILL 9) (def SIGPIPE 13) (def SIGTERM 15)
(def SIGCHLD 17) (def SIGCONT 18) (def SIGSTOP 19) (def SIGTSTP 20) (def SIGTTIN 21) (def SIGTTOU 22)
(def WNOHANG 1) (def WUNTRACED 2) (def WCONTINUED 8)
(def O_RDONLY 0) (def O_WRONLY 1) (def O_CREAT 0x40) (def O_TRUNC 0x200) (def O_APPEND 0x400) (def O_CLOEXEC 0x80000)

;; Each C function is looked up on first call: binding them all eagerly
;; (or through a macro per function) cost 3 to 4 ms of start-up.
(def ^:private specs
  {:spawnp ["posix_spawnp" [:pointer :pointer :pointer :pointer :pointer :pointer] :int]
   :attr-init ["posix_spawnattr_init" [:pointer] :int]
   :attr-destroy ["posix_spawnattr_destroy" [:pointer] :int]
   :attr-setflags ["posix_spawnattr_setflags" [:pointer :int] :int]
   :attr-setpgroup ["posix_spawnattr_setpgroup" [:pointer :int] :int]
   :attr-setsigdefault ["posix_spawnattr_setsigdefault" [:pointer :pointer] :int]
   :attr-setsigmask ["posix_spawnattr_setsigmask" [:pointer :pointer] :int]
   :fa-init ["posix_spawn_file_actions_init" [:pointer] :int]
   :fa-destroy ["posix_spawn_file_actions_destroy" [:pointer] :int]
   :fa-dup2 ["posix_spawn_file_actions_adddup2" [:pointer :int :int] :int]
   :fa-close ["posix_spawn_file_actions_addclose" [:pointer :int] :int]
   :fa-open ["posix_spawn_file_actions_addopen" [:pointer :int :string :int :int] :int]
   :fa-chdir ["posix_spawn_file_actions_addchdir_np" [:pointer :string] :int]
   :fa-closefrom ["posix_spawn_file_actions_addclosefrom_np" [:pointer :int] :int]
   :fa-tcsetpgrp ["posix_spawn_file_actions_addtcsetpgrp_np" [:pointer :int] :int]
   :sigemptyset ["sigemptyset" [:pointer] :int]
   :sigaddset ["sigaddset" [:pointer :int] :int]
   :waitpid ["waitpid" [:int :pointer :int] :int]
   :pipe2 ["pipe2" [:pointer :int] :int]
   :strerror ["strerror" [:int] :string]
   :close ["close" [:int] :int]
   :dup ["dup" [:int] :int]
   :kill ["kill" [:int :int] :int]
   :getpid ["getpid" [] :int]
   :getpgrp ["getpgrp" [] :int]
   :setpgid ["setpgid" [:int :int] :int]
   :tcgetpgrp ["tcgetpgrp" [:int] :int]
   :tcsetpgrp ["tcsetpgrp" [:int :int] :int]
   :isatty ["isatty" [:int] :int]
   :chdir ["chdir" [:string] :int]
   :signal ["signal" [:int :pointer] :pointer]})

(def ^:private cfns (atom {}))

(defn- c [k & args]
  (let [f (or (get @cfns k)
              (let [[sym argtypes ret] (get specs k)
                    f (ffi/cfn sym argtypes ret)]
                (swap! cfns assoc k f)
                f))]
    (apply f args)))

(defn close [& args] (apply c :close args))
(defn kill [& args] (apply c :kill args))
(defn getpid [& args] (apply c :getpid args))
(defn getpgrp [& args] (apply c :getpgrp args))
(defn setpgid [& args] (apply c :setpgid args))
(defn tcgetpgrp [& args] (apply c :tcgetpgrp args))
(defn tcsetpgrp [& args] (apply c :tcsetpgrp args))
(defn isatty [& args] (apply c :isatty args))
(defn chdir [& args] (apply c :chdir args))

(defn ignore-signal!
  "Sets signal sig to SIG_IGN in this process. Children get defaults back
  (spawn! passes SETSIGDEF), so this only shapes the shell."
  [sig]
  (c :signal sig (ffi/segment 1)))


(defn dup-above
  "Duplicates fd to an unused fd >= min-fd using only POSIX dup/close."
  [fd min-fd]
  (loop [low []]
    (let [r (c :dup fd)]
      (cond
        (neg? r) (do (doseq [x low] (c :close x))
                     (throw (ex-info "dup failed" {:fd fd :min-fd min-fd})))
        (>= r min-fd) (do (doseq [x low] (c :close x)) r)
        :else (recur (conj low r))))))

(defn pipe
  "Returns [read-fd write-fd], both close-on-exec."
  []
  (with-open [a (ffi/confined-arena)]
    (let [fds (ffi/alloc a 8)]
      (when-not (zero? (c :pipe2 fds O_CLOEXEC)) (throw (ex-info "pipe failed" {})))
      [(ffi/read fds :int 0) (ffi/read fds :int 4)])))

(defn decode-status
  "Turns a waitpid status into {:state :exited|:signaled|:stopped :code n}.
  A signal death has code 128 + signal, as in POSIX shells."
  [st]
  (cond (= 0x7f (bit-and st 0xff)) {:state :stopped :sig (bit-and (bit-shift-right st 8) 0xff)}
        (zero? (bit-and st 0x7f)) {:state :exited :code (bit-and (bit-shift-right st 8) 0xff)}
        (= st 0xffff) {:state :continued}
        :else {:state :signaled :sig (bit-and st 0x7f) :code (+ 128 (bit-and st 0x7f))}))

(defn waitpid
  "waitpid(pid, flags). Returns nil when nothing changed (WNOHANG),
  {:state :gone} when there is no such child, else {:pid p :state ... :code ...}."
  [pid flags]
  (with-open [a (ffi/confined-arena)]
    (let [st (ffi/alloc a :int)
          r (c :waitpid pid st flags)]
      (cond (pos? r) (assoc (decode-status (ffi/read st :int)) :pid r)
            (zero? r) nil
            :else {:state :gone :pid pid}))))

(defn- c-strings [a xs]
  (let [arr (ffi/alloc a (* 8 (inc (count xs))))]
    (ffi/write-array arr :pointer (long-array (concat (map #(ffi/address (ffi/string->ptr a (str %))) xs) [0])))
    arr))

(def default-sigs [SIGINT SIGQUIT SIGTSTP SIGTTIN SIGTTOU SIGPIPE SIGCHLD SIGTERM])

(defn spawn!
  "Starts argv with posix_spawnp and returns its pid, or throws ex-info
  {:argv :errno} when it cannot start (e.g. command not found).

  opts: :env  vector of \"K=V\" strings
        :pgid 0 to lead a new process group, a pid to join one, nil to stay
        :dup2 [[from-fd to-fd] ...]   e.g. [[pipe-w 1]]
        :open [[fd path flags mode] ...]  redirections, opened in the child
        :close [fd ...]
        :close-from lowest fd to close via closefrom (default 3)
        :cwd  directory for the child
        :tty  a terminal fd to hand to the new group (foreground job)"
  [argv {:keys [env pgid dup2 open close close-from cwd tty]}]
  (with-open [a (ffi/confined-arena)]
    (let [attr (ffi/alloc a 1024)
          fa (ffi/alloc a 1024)
          sigs (ffi/alloc a 256)
          mask (ffi/alloc a 256)
          pidp (ffi/alloc a :int)]
      (c :attr-init attr)
      (c :fa-init fa)
      (try
        (c :sigemptyset sigs)
        (doseq [s default-sigs] (c :sigaddset sigs s))
        (c :sigemptyset mask)
        (c :attr-setsigdefault attr sigs)
        (c :attr-setsigmask attr mask)
        (c :attr-setflags attr (bit-or 0x04 0x08 (if pgid 0x02 0)))
        (when pgid (c :attr-setpgroup attr pgid))
        (when cwd (c :fa-chdir fa cwd))
        (when (and tty pgid) (c :fa-tcsetpgrp fa tty))
        (doseq [[from to] dup2] (c :fa-dup2 fa from to))
        (doseq [[fd path flags mode] open] (c :fa-open fa fd path flags (or mode 0644)))
        (doseq [fd close] (c :fa-close fa fd))
        ;; Close every other inherited fd. The JVM side reopens pipe ends
        ;; through /proc/self/fd without close-on-exec, and a program that
        ;; inherited a write end would keep its reader from ever seeing EOF.
        (c :fa-closefrom fa (or close-from 3))
        (let [rc (c :spawnp pidp (ffi/string->ptr a (first argv)) fa attr (c-strings a argv) (c-strings a env))]
          (if (zero? rc)
            (ffi/read pidp :int)
            (throw (ex-info (str (first argv) ": " (if (= rc 2) "command not found" (c :strerror rc)))
                            {:argv argv :errno rc}))))
        (finally (c :fa-destroy fa) (c :attr-destroy attr))))))
