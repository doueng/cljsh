#!/usr/bin/env bash
# cljsh's checks: unit and property tests, a scripted terminal session
# (job control, Ctrl+C, Ctrl+Z), then the benchmarks and their budgets
# (bench/budgets.edn). QUICK=1 runs fewer benchmark rounds.
set -euo pipefail
cd "$(dirname "$(readlink -f "$0")")"

echo '== tests'
bb -cp src:test -m cljsh.test-runner

echo '== terminal session (job control)'
out=$(python3 -I bench/pty.py script '\u00a0  ' test/session/jobctl.json -- bb -cp src -m cljsh.main)
for want in '[1] stopped' 'status=130' 'interrupted'; do
  if ! grep -qF "$want" <<<"$out"; then echo "session: missing '$want'"; exit 1; fi
done
# T223 cursor rules: hidden in insert mode, underscore in normal mode (after
# Escape), the terminal's own cursor while a command runs.
for want in $'\e[?25l' $'\e[?25h\e[4 q' $'\e[?25h\e[0 q'; do
  if ! grep -qF "$want" <<<"$out"; then echo "session: missing cursor code $(printf %q "$want")"; exit 1; fi
done
echo 'session ok'

# cljsh in a pane of a throwaway Rex server (builds Rex through Guix once).
if [ -n "${REX:-}" ]; then
  echo '== Rex pane'
  bb test/rex_session.clj
fi

echo '== benchmarks'
bb bench/bench.clj ${QUICK:+--quick}
