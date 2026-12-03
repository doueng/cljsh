#!/usr/bin/env bash
# cljsh's checks: unit and property tests, a scripted terminal session
# (job control, Ctrl+C, Ctrl+Z), then the benchmarks and their budgets
# (bench/budgets.edn). QUICK=1 runs fewer benchmark rounds.
set -euo pipefail
cd "$(dirname "$(readlink -f "$0")")"
# Sessions and benchmarks write history here, not into yours.
export XDG_DATA_HOME=$(mktemp -d)
export XDG_CACHE_HOME=$XDG_DATA_HOME/cache
trap 'rm -rf "$XDG_DATA_HOME"' EXIT

echo '== tests'
bb -cp src:test -m cljsh.test-runner

echo '== terminal session (job control)'
# No init.clj here, so the λ that leads the prompt is the built-in default.
mkdir -p "$XDG_DATA_HOME/noconfig"
out=$(XDG_CONFIG_HOME=$XDG_DATA_HOME/noconfig python3 -I bench/pty.py script '\u00a0  ' test/session/jobctl.json -- bb -cp src -m cljsh.main)
for want in 'λ' '[1] stopped' 'status=130' 'interrupted'; do
  if ! grep -qF "$want" <<<"$out"; then echo "session: missing '$want'"; exit 1; fi
done
# Cursor rules: hidden in insert mode, underscore in normal mode (after
# Escape), the terminal's own cursor while a command runs.
for want in $'\e[?25l' $'\e[?25h\e[4 q' $'\e[?25h\e[0 q'; do
  if ! grep -qF "$want" <<<"$out"; then echo "session: missing cursor code $(printf %q "$want")"; exit 1; fi
done
echo 'session ok'

echo '== instant prompt and type-ahead'
# Keys typed under the instant prompt are drawn once, by the editor (the
# kernel echo is off until then), and the terminal's echo is back on exit.
out=$(python3 -I bench/pty.py script '\u00a0  ' test/session/typeahead.json -- \
  bash -c 'bb -cp src -m cljsh.main; echo TTY $(stty -a | grep -oE "(^| )-?echo( |$)")')
before=${out%%$'\e[J'*}
if grep -qF 'typed-ahead' <<<"$before"; then echo 'type-ahead: echoed before the editor drew it'; exit 1; fi
if ! grep -qF 'TTY echo' <<<"$out"; then echo 'type-ahead: terminal echo not restored on exit'; exit 1; fi
echo 'type-ahead ok'

echo '== history prefix search, exit with jobs'
# Up recalls lines starting with what is typed (fish); the first exit with a
# job left warns, the second hangs the job up.
python3 -I bench/pty.py script '\u00a0  ' test/session/history.json -- \
  bash -c 'bb -cp src -m cljsh.main; echo SLEEPS $(pgrep -fx "sleep 30" | wc -l)' >/dev/null
echo 'history ok'

echo '== multi-line Clojure'
# Enter in an open form indents a new line; Enter on a blank line closes the
# forms by their indentation (cljsh.parinfer) and runs them.
python3 -I bench/pty.py script '\u00a0  ' test/session/multiline.json -- bb -cp src -m cljsh.main >/dev/null
echo 'multi-line ok'

echo '== keys (fish defaults, Rex encodings, bracketed paste, Ctrl+X Ctrl+E)'
# Ctrl+W, Ctrl+A, Alt+F, Ctrl+E, Ctrl+Y, Alt+., Ctrl+U, Alt+B, Ctrl+K, Shift+Enter
# as Rex sends it (CSI 27;2;13~), Alt+Up (CSI 1;3A), Ctrl+X Ctrl+E through
# \$VISUAL, a bracketed paste, Ctrl+L, Ctrl+D, Ctrl+C and Ctrl+Z at the prompt,
# and Ctrl+D on an empty line ending the shell. Each step waits for its output.
out=$(python3 -I bench/pty.py script '\u00a0  ' test/session/keys.json -- \
  env VISUAL='sed -i s/before-edit/after-edit/' bash -c 'bb -cp src -m cljsh.main; echo SHELL-ENDED')
if ! grep -qF 'SHELL-ENDED' <<<"$out"; then echo 'keys: Ctrl+D did not end the shell'; exit 1; fi
if tr -d '\r' <<<"$out" | grep -qx 'never-ran'; then echo 'keys: Ctrl+C ran the line'; exit 1; fi
echo 'keys ok'

# Local paths (local.edn, ignored by git; see local.example.edn).
local() { bb -e "(print (or (get (try (read-string (slurp \"local.edn\")) (catch Exception _ nil)) $1) \"\"))"; }

if command -v quint >/dev/null; then
  echo '== Quint models (verify/quint) and model-based tests'
  if [ -n "${QUINT_SRC:-$(local :quint-src)}" ]; then
    # Typecheck, tests and a seeded simulation of every model; TLC too unless QUICK.
    bb verify:quint ${QUICK:+--quick}
  else
    echo 'skipping bb verify:quint: no QUINT_SRC or :quint-src in local.edn'
  fi
  # Quint traces replayed on the real editor, Enter, and job control (in a pty).
  bb -cp src:test -m cljsh.test-runner cljsh.editor-mbt-test cljsh.reader-mbt-test
  bash test/jobs_mbt.sh
fi

if [ -r "$HOME/.guix-home/setup-environment" ]; then
  echo '== stripped environment'
  # Started with almost no environment, as a Rex autostart does, cljsh loads
  # the Guix session's variables before the first line runs.
  python3 -I bench/pty.py script '\u00a0  ' test/session/stripped_env.json -- \
    env -i HOME="$HOME" PATH="$PATH" TERM=xterm-256color bb -cp src -m cljsh.main >/dev/null
  echo 'stripped env ok'
fi

echo '== fish habits'
# Ctrl+O and Tab at an empty prompt walk the folder history, .. climbs, !!
# and !$ recall the last line and its last word, Tab elsewhere completes.
out=$(python3 -I bench/pty.py script '\u00a0  ' test/session/fish_habits.json -- bb -cp src -m cljsh.main)
n=$(grep -cF $'\e[0 qBANG-OUT' <<<"$out" || true)
if [ "$n" != 3 ]; then echo "fish habits: !! and !\$ ran $n of 3 times"; exit 1; fi
echo 'fish habits ok'

echo '== resize'
# After the window shrinks (SIGWINCH) the next table fits the new width.
python3 -I bench/pty.py script '\u00a0  ' test/session/resize.json -- bb -cp src -m cljsh.main | python3 -I test/resize_check.py

echo '== Clojure jobs'
# (form) & runs on a thread: reported at a prompt with its value in *1; fg
# waits for one, where Ctrl+Z does nothing and Ctrl+C interrupts it (130).
python3 -I bench/pty.py script '\u00a0  ' test/session/clj_jobs.json -- bb -cp src -m cljsh.main >/dev/null
echo 'Clojure jobs ok'

echo '== hangup and SIGTERM'
# Closing the pane or SIGTERM ends the shell and every job it started.
python3 -I test/hangup_session.py

echo '== a day in the life'
bash test/day_in_the_life.sh

echo '== streaming'
# A slow endless stream prints as it comes, and Ctrl+C ends it.
python3 -I bench/pty.py script '\u00a0  ' test/session/stream.json -- bb -cp src -m cljsh.main >/dev/null
echo 'streaming ok'

echo '== value-aware completion'
# Tab after : offers the keys of what flows in: ls's, before it ran.
python3 -I bench/pty.py script '\u00a0  ' test/session/complete.json -- bb -cp src -m cljsh.main >/dev/null
echo 'completion ok'

# cljsh in a pane of a throwaway Rex server (builds Rex through Guix once).
if [ -n "${REX:-}" ]; then
  echo '== Rex pane'
  bb test/rex_session.clj
fi

echo '== benchmarks'
bb bench/bench.clj ${QUICK:+--quick}
