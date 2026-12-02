# cljsh

A shell with Clojure syntax that passes data between commands, like Nushell.
It runs on babashka (bb) and on fastbb: its own line editor, and libc through
babashka.ffi for the terminal, processes and job control. Design: docs/design.html

    ls | (filter #(> (:size %) 10240)) | (sort-by :size) | reverse
    (->> (ls) (filter #(> (:size %) 10240)) (sort-by :size) reverse)
    git status
    ^df -k | parse df | (map :use%)

## Rules

- A line starting with `(` `[` `{` `#` `:` or `'` is Clojure; anything else is a
  command line with fish/POSIX quoting, `$VAR`, `~`, globs, `|`, `>`, `>>`,
  `2>`, `2>&1`, `<`, `&&`, `||`, `;` and a trailing `&`.
- In a command line a `(form)` word is a value spliced as arguments; a whole
  `| (form)` stage gets its input threaded last, like `->>`; `#(...)` is called
  with it.
- A command word runs, in order: `^name` the program; a shell built-in (cd,
  exit, jobs, fg, bg, export, unset, pwd, source, alias, history, nrepl); a data
  command (ls, ps, df, du, find, open, http, http-get, from, to, parse, env,
  sys, git-status, jj-status, jj-log, services, which, and your defcmds); a program on PATH; a Clojure function in the user namespace
  (`| reverse`, `| take 5`). When values flow in, cljsh's table functions and
  yours come before a program of the same name: `ps | top 5 :mem` and
  `ls | sum :size` are cljsh's, `top` alone is the program.
- Program to program is a kernel pipe. Program into Clojure is a lazy seq of
  lines. Clojure into a program is text: strings as is, seqs as lines, maps
  as JSON lines.
- A seq of maps prints as a table of at most one screen; a slow seq streams as it
  comes (`tail -f log | (filter ...)`); `*1 *2 *3 *e` as in a REPL.
- Tab after `:` offers the keys of the value flowing in, known from the
  commands before it: `ls | (filter #(> (:s` offers `:size`.
- Ctrl+C stops the foreground job (or interrupts Clojure); Ctrl+Z stops a job;
  `jobs`, `fg`, `bg`. With jobs left, the first `exit` warns and the second
  hangs them up; closing the pane (SIGHUP) or SIGTERM hangs them up too.
  `(form) &`, or a pipeline ending in Clojure with `&`, is a Clojure job on a
  thread: reported at the next prompt with its value in `*1`; `fg` waits for
  it and Ctrl+C interrupts it, but it cannot be stopped.
- Folders as in your fish: `cd -`, `..` and `...` climb, `prevd`, `nextd` and
  `dirh` walk the folder history, Ctrl+O and Tab at an empty prompt do too,
  and `z WORDS` jumps through zoxide, which every `cd` feeds.
- Keys are fish's: Ctrl+A/E, Ctrl+B/F, Alt+B/F, Ctrl+W, Alt+D, Ctrl+U/K, Ctrl+Y
  and Alt+Y, Ctrl+R, Ctrl+P/N, Ctrl+D, Ctrl+C, Alt+Enter or Shift+Enter for a
  new line, Alt+Up/Down for history words, Alt+. for the last argument, `!!`
  and `!$` (typed: the last line, its last word), Ctrl+X
  Ctrl+E or Alt+E to edit the line in $VISUAL, Ctrl+L, in vi insert mode (or
  emacs mode). `help keys` lists them; ~/.config/cljsh/keymap.edn rebinds them
  over src/cljsh/keymap.edn. Every terminal encoding is bound (legacy, xterm,
  kitty CSI u), and pastes arrive as text (bracketed paste). In the Rex
  window bare Ctrl+H/J/K/L move focus, except keys keyleader's
  `:terminal :keeps` gives cljsh (Ctrl+L); Alt+Space is the Rex prefix.
- Enter inside an open Clojure form starts an indented line; Enter on a blank
  line closes the forms by their indentation (parinfer style) and runs them.
  Up and Down recall history lines that start with what you typed.
- In a Rex pane cljsh reports itself (OSC 7577), so after a restart the pane
  comes back as cljsh.

## Table functions, help, errors

`where select reject column columns sort-desc top uniq uniq-by count-by
group-rows sum avg stats rename insert update-col default compact enumerate
find-text transpose length each flatten-rows window` take the rows last:

    ls | where :size gt 10kb | sort-desc :size | select :name :size
    (->> (ps) (top 5 :mem) (column :name))

A keyword is a stage too, nushell's `get`: `ls | :name` is the column,
`ls | first | :size` the field. `help`, `help NAME`, `help commands`;
`ls | describe`. Errors point at the word at fault and suggest close names.
Tables measure display columns, so CJK and emoji line up.

## Config

~/.config/cljsh/init.clj is Clojure: `defalias`, `defcmd`, `set-prompt!`.
See config/init.clj. ~/.config/cljsh/keymap.edn rebinds keys, for example
`{:insert {"ctrl+f" "cljsh-accept-suggestion-and-run"} :editing-mode :vi}`.
History is ~/.local/share/cljsh/history. Started from a stripped
environment (a Rex autostart), cljsh loads the Guix session's variables, as
your fish config does. `nrepl` starts
an nREPL server in the shell for live redefinition from your editor.

## Run, test, measure

    bin/cljsh                # interactive
    bin/cljsh -c 'ls | (count)'
    ./check.sh               # tests, pty sessions, a day in the life, Quint, benchmarks
    QUICK=1 ./check.sh
    REX=1 ./check.sh         # also run cljsh in a throwaway Rex server's pane

bench/pty.py runs a shell in a pseudo-terminal and answers terminal queries,
to time the first prompt and keystroke echo. bench/results.edn holds the last
benchmark run.

## Formal model

verify/quint holds Quint models of the shell: editor.qnt (buffer, cursor,
kill ring, yank, Up/Down history search, multi-line, !! and !$), reader.qnt
(the paren rule and Enter), jobs.qnt (process groups, terminal ownership,
Ctrl+C and Ctrl+Z, fg, bg, reaping and reports, Clojure jobs on threads, the
pane closing) and pipeline.qnt (the value-to-bytes boundary, backpressure,
early exit, SIGPIPE, and how a command word resolves). Their invariants
include: the cursor stays in the buffer, one group owns the terminal, Ctrl+C
never ends the shell, no zombie at a prompt, each finished job is reported
once, a Clojure job is never stopped, a hangup leaves no job running, and a
consumer that stops early ends the pipeline without failing it.

    bb verify:quint            # typecheck, tests, simulation, then TLC (checks.edn)
    bb verify:quint --quick    # without TLC
    bb test:mbt                # Quint traces replayed on the real code

The model-based tests replay `quint run --mbt` traces on cljsh.edit
(test/cljsh/editor_mbt_test.clj), on Enter (reader_mbt_test.clj) and on the
real job control with sleep processes in a pty (test/jobs_mbt.clj). Property
tests in the T231 style (generators in test/cljsh/gens) cover the editor, the
key codec and real pipelines that end early. ./check.sh runs all of it when
quint is installed.
