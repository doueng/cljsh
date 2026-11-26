(ns cljsh.posix
  "The libc calls a shell needs, through babashka.ffi: pipes, posix_spawnp
  into a process group, waitpid, the terminal's foreground group and
  signals. Linux constants (same on aarch64 and x86_64)."
  (:require [babashka.ffi :as ffi]))

(defmacro ^:private defcfn
  "Like babashka.ffi/defcfn, but looks the symbol up on first call: binding
  thirty functions eagerly cost 3 ms of start-up."
  [name sym args ret]
  `(let [f# (delay (ffi/cfn ~sym ~args ~ret))]
     (defn ~name [& xs#] (apply @f# xs#))))

(def SIGINT 2) (def SIGQUIT 3) (def SIGKILL 9) (def SIGPIPE 13) (def SIGTERM 15)
(def SIGCHLD 17) (def SIGCONT 18) (def SIGSTOP 19) (def SIGTSTP 20) (def SIGTTIN 21) (def SIGTTOU 22)
(def WNOHANG 1) (def WUNTRACED 2) (def WCONTINUED 8)
(def O_RDONLY 0) (def O_WRONLY 1) (def O_CREAT 0x40) (def O_TRUNC 0x200) (def O_APPEND 0x400) (def O_CLOEXEC 0x80000)

(defcfn ^:private c-spawnp "posix_spawnp" [:pointer :pointer :pointer :pointer :pointer :pointer] :int)
(defcfn ^:private c-attr-init "posix_spawnattr_init" [:pointer] :int)
(defcfn ^:private c-attr-destroy "posix_spawnattr_destroy" [:pointer] :int)
(defcfn ^:private c-attr-setflags "posix_spawnattr_setflags" [:pointer :int] :int)
(defcfn ^:private c-attr-setpgroup "posix_spawnattr_setpgroup" [:pointer :int] :int)
(defcfn ^:private c-attr-setsigdefault "posix_spawnattr_setsigdefault" [:pointer :pointer] :int)
(defcfn ^:private c-attr-setsigmask "posix_spawnattr_setsigmask" [:pointer :pointer] :int)
(defcfn ^:private c-fa-init "posix_spawn_file_actions_init" [:pointer] :int)
(defcfn ^:private c-fa-destroy "posix_spawn_file_actions_destroy" [:pointer] :int)
(defcfn ^:private c-fa-dup2 "posix_spawn_file_actions_adddup2" [:pointer :int :int] :int)
(defcfn ^:private c-fa-close "posix_spawn_file_actions_addclose" [:pointer :int] :int)
(defcfn ^:private c-fa-open "posix_spawn_file_actions_addopen" [:pointer :int :string :int :int] :int)
(defcfn ^:private c-fa-chdir "posix_spawn_file_actions_addchdir_np" [:pointer :string] :int)
(defcfn ^:private c-fa-tcsetpgrp "posix_spawn_file_actions_addtcsetpgrp_np" [:pointer :int] :int)
(defcfn ^:private c-sigemptyset "sigemptyset" [:pointer] :int)
(defcfn ^:private c-sigaddset "sigaddset" [:pointer :int] :int)
(defcfn ^:private c-waitpid "waitpid" [:int :pointer :int] :int)
(defcfn ^:private c-pipe2 "pipe2" [:pointer :int] :int)
(defcfn ^:private c-strerror "strerror" [:int] :string)
(defcfn close "close" [:int] :int)
(defcfn kill "kill" [:int :int] :int)
(defcfn getpid "getpid" [] :int)
(defcfn getpgrp "getpgrp" [] :int)
(defcfn setpgid "setpgid" [:int :int] :int)
(defcfn tcgetpgrp "tcgetpgrp" [:int] :int)
(defcfn tcsetpgrp "tcsetpgrp" [:int :int] :int)
(defcfn isatty "isatty" [:int] :int)
(defcfn chdir "chdir" [:string] :int)
(defcfn ^:private c-signal "signal" [:int :pointer] :pointer)

(defn ignore-signal!
  "Sets signal sig to SIG_IGN in this process. Children get defaults back
  (spawn! passes SETSIGDEF), so this only shapes the shell."
  [sig]
  (c-signal sig (ffi/segment 1)))

(defn default-signal! [sig] (c-signal sig (ffi/segment 0)))

(defn pipe
  "Returns [read-fd write-fd], both close-on-exec."
  []
  (with-open [a (ffi/confined-arena)]
    (let [fds (ffi/alloc a 8)]
      (when-not (zero? (c-pipe2 fds O_CLOEXEC)) (throw (ex-info "pipe failed" {})))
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
          r (c-waitpid pid st flags)]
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
        :cwd  directory for the child
        :tty  a terminal fd to hand to the new group (foreground job)"
  [argv {:keys [env pgid dup2 open close cwd tty]}]
  (with-open [a (ffi/confined-arena)]
    (let [attr (ffi/alloc a 1024)
          fa (ffi/alloc a 1024)
          sigs (ffi/alloc a 256)
          mask (ffi/alloc a 256)
          pidp (ffi/alloc a :int)]
      (c-attr-init attr)
      (c-fa-init fa)
      (try
        (c-sigemptyset sigs)
        (doseq [s default-sigs] (c-sigaddset sigs s))
        (c-sigemptyset mask)
        (c-attr-setsigdefault attr sigs)
        (c-attr-setsigmask attr mask)
        (c-attr-setflags attr (bit-or 0x04 0x08 (if pgid 0x02 0)))
        (when pgid (c-attr-setpgroup attr pgid))
        (when cwd (c-fa-chdir fa cwd))
        (when (and tty pgid) (c-fa-tcsetpgrp fa tty))
        (doseq [[from to] dup2] (c-fa-dup2 fa from to))
        (doseq [[fd path flags mode] open] (c-fa-open fa fd path flags (or mode 0644)))
        (doseq [fd close] (c-fa-close fa fd))
        (let [rc (c-spawnp pidp (ffi/string->ptr a (first argv)) fa attr (c-strings a argv) (c-strings a env))]
          (if (zero? rc)
            (ffi/read pidp :int)
            (throw (ex-info (str (first argv) ": " (if (= rc 2) "command not found" (c-strerror rc)))
                            {:argv argv :errno rc}))))
        (finally (c-fa-destroy fa) (c-attr-destroy attr))))))
