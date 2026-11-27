#!/usr/bin/env bash
# A day in the life: common tasks in one interactive cljsh session, in a
# pty, in a scratch project: find big files, git, read a log, JSON, ps, df,
# environment, redirection, a multi-line defn, an alias from init.clj, a
# typo, help, a job stopped with Ctrl+C, the folder history, history Up and
# a pipeline into Clojure. Each step waits for its output
# (test/session/day.json). Run from the project root by ./check.sh.
set -euo pipefail
root=$(pwd)
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
mkdir -p "$tmp/proj/sub" "$tmp/config/cljsh" "$tmp/data"
cd "$tmp/proj"
head -c 20480 /dev/zero >big.bin
echo small >small.txt
printf 'INFO up\nWARN slow\nERROR disk\nWARN slow\nERROR net\nWARN slow\n' >app.log
printf '{"users": [{"name": "ann", "age": 28}, {"name": "bob", "age": 35}, {"name": "carol", "age": 41}]}' >data.json
git init -q . && git add -A && git -c user.email=t@t -c user.name=t commit -qm init
echo new >new.txt
echo '(defalias ll "ls -l")' >"$tmp/config/cljsh/init.clj"
XDG_CONFIG_HOME="$tmp/config" XDG_DATA_HOME="$tmp/data" \
  python3 -I "$root/bench/pty.py" script '\u00a0  ' "$root/test/session/day.json" -- \
  bb -cp "$root/src" -m cljsh.main >"$tmp/screen" || { tail -c 3000 "$tmp/screen"; exit 1; }
echo 'day in the life ok'
