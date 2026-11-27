#!/usr/bin/env bash
# The job-control model-based test (test/jobs_mbt.clj) on a terminal of its
# own: bench/pty.py gives it one. Fails on any divergence from
# verify/quint/jobs.qnt.
set -euo pipefail
cd "$(dirname "$(readlink -f "$0")")/.."
out=$(mktemp)
steps=$(mktemp)
trap 'rm -f "$out" "$steps"' EXIT
echo '[{"expect": "JOBS-MBT DONE", "timeout": 300}]' >"$steps"
JOBS_MBT_OUT=$out python3 -I bench/pty.py script 'JOBS-MBT START' "$steps" -- bb -cp src:test test/jobs_mbt.clj >/dev/null
bb -e "(let [r (clojure.edn/read-string (slurp \"$out\"))]
         (println (format \"jobs-mbt: %d traces, %d steps, %s\" (:traces r) (:steps r) (pr-str (:actions r))))
         (doseq [d (take 3 (:divergences r))] (println \"divergence:\" (pr-str d)))
         (System/exit (if (empty? (:divergences r)) 0 1)))"
