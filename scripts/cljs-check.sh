#!/usr/bin/env bash
# The ClojureScript compile gate: compiles dev/hive_spi/cljs_gate.cljc COLD —
# a namespace requiring every .cljc under src/ — and classifies every compiler
# warning with scripts/cljs-warnings.sh. The compiler exits 0 on "Use of
# undeclared Var", which is a run-time failure in ClojureScript, so a warning
# in this repository fails the gate, and a dependency warning fails it unless
# scripts/cljs-known-dependency-warnings.txt lists it with its card.
#
# COLD BY CONSTRUCTION: a namespace the compiler does not recompile prints no
# warning, so a warm run proves nothing. The output directory is removed and
# the compiler gets a fresh AOT cache: its user.home is target/cljs-home,
# removed first and on exit. Both live under target/ inside the worktree, so
# nothing is written outside the repository.
#
# CLJ names the launcher (default: clojure); it must accept -J options, as
# clojure and hive-clj do.
set -uo pipefail
cd "$(dirname "$0")/.."

home=$PWD/target/cljs-home
out_dir=target/cljs-gate
rm -rf "$home" "$out_dir" .cljs_node_repl
mkdir -p "$home" "$out_dir"
trap 'rm -rf "$home"' EXIT

out=$(CLJ_HOME=$home OUT_DIR=$out_dir ${CLJ:-clojure} -J-Duser.home="$home" -M:cljs-check 2>&1)
status=$?
printf '%s\n' "$out"
if [ "$status" -ne 0 ]; then
  echo "cljs-check: FAILED: the compiler exited $status"
  exit "$status"
fi
printf '%s\n' "$out" | scripts/cljs-warnings.sh . scripts/cljs-known-dependency-warnings.txt
