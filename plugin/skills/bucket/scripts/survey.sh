#!/usr/bin/env bash
# Survey a Clojure codebase for places where the Bucket library could help.
#
# Usage: survey.sh [repo-dir]        (default: the current directory)
#
# Prints, for the project: build tool, whether bucket is already a dependency,
# direct linking (which hides calls from funnel!/fill), and the test setup.
# Then one row per source file with counts of the signals that matter when
# deciding how to use buckets there:
#
#   defn     public functions           candidates for wrap-ns / funnel!
#   try      try forms                  error handling bucket could replace
#   throw    throw / ex-info            failures that become bucket errors
#   print    println / prn / printf     output wrap and fill capture into logs
#   log      calls to a logging library logs that could live in the bucket
#   io       slurp/spit/http/jdbc/sh    calls to things the code doesn't control
#   batch    doseq / mapv / pmap / for  loops over inputs (gather-with)
#   main     a -main                    a script or job (spill :exit :fail)
#   poly     defmulti / defprotocol     not funnelable: trace their callers
#   bucket   requires bucket already
#
# Only grep is needed, so it runs anywhere bash does. The counts are hints for
# where to read first, not a verdict: open the files before proposing anything.

set -euo pipefail

root="${1:-.}"
if [ ! -d "$root" ]; then
  echo "survey.sh: no such directory: $root" >&2
  exit 2
fi
cd "$root"

count() { # count <extended-regex> <file>
  grep -cE -- "$1" "$2" 2>/dev/null || true
}

has() { # has <extended-regex> <file...>  -> yes/no
  # With no files, grep would read stdin and wait.
  if [ $# -lt 2 ]; then echo no; return; fi
  if grep -qsE -- "$1" "${@:2}" 2>/dev/null; then echo yes; else echo no; fi
}

echo "# Bucket survey of $(pwd)"
echo

build_files=()
for f in deps.edn project.clj build.boot bb.edn shadow-cljs.edn; do
  [ -f "$f" ] && build_files+=("$f")
done

echo "## Project"
if [ ${#build_files[@]} -eq 0 ]; then
  echo "- build files: none found at the root (monorepo? look in subdirectories)"
else
  echo "- build files: ${build_files[*]}"
  echo "- bucket dependency: $(has 'stoating/bucket' "${build_files[@]}")"
  echo "- direct linking: $(has 'direct-linking' "${build_files[@]}") (yes means funnel!/fill can't see calls in that build)"
  echo "- clojure version: $(grep -hoE 'org\.clojure/clojure[^}]*' "${build_files[@]}" 2>/dev/null | grep -oE '"[0-9][^"]*"' | head -1 || true)"
fi
test_dirs=$(find . -type d \( -name test -o -name tests \) -not -path '*/node_modules/*' -not -path '*/.git/*' 2>/dev/null | head -5 | tr '\n' ' ')
echo "- test directories: ${test_dirs:-none found}"
echo "- test framework: clojure.test $(has 'clojure\.test' $(find . -name '*_test.clj*' 2>/dev/null | head -50) ), kaocha $(has 'kaocha' "${build_files[@]:-/dev/null}" tests.edn), midje $(has 'midje' "${build_files[@]:-/dev/null}")"
echo

# A read loop rather than mapfile, which needs bash 4: macOS ships bash 3.2.
files=()
while IFS= read -r file; do
  files+=("$file")
done < <(find . -type f \( -name '*.clj' -o -name '*.cljc' \) \
  -not -path '*/.git/*' -not -path '*/target/*' -not -path '*/.cpcache/*' \
  -not -path '*/node_modules/*' -not -path '*/.clj-kondo/*' -not -path '*/.lsp/*' \
  -not -name '*_test.clj' -not -name '*_test.cljc' -not -path './test/*' -not -path '*/test/*' \
  2>/dev/null | sort)

if [ ${#files[@]} -eq 0 ]; then
  echo "No .clj/.cljc source files found."
  exit 0
fi

echo "## Source files (${#files[@]}), busiest first"
echo
printf '%s\n' "| file | ns | defn | try | throw | print | log | io | batch | main | poly | bucket |"
printf '%s\n' "|---|---|---|---|---|---|---|---|---|---|---|---|"

rows=()
for f in "${files[@]}"; do
  ns=$(grep -m1 -oE '^\(ns[[:space:]]+[^[:space:])]+' "$f" | awk '{print $2}' || true)
  defn=$(count '^\(defn[[:space:]]' "$f")
  try=$(count '\(try([[:space:]]|$)' "$f")
  throw=$(count '\(throw[[:space:]]|\(ex-info[[:space:]]' "$f")
  print=$(count '\((println|prn|printf|print)[[:space:]]' "$f")
  log=$(count '\((log|timbre|mulog|u)/(trace|debug|info|warn|warning|error|fatal|log|infof|warnf|errorf)[[:space:]]' "$f")
  io=$(count '\((slurp|spit|sh|jdbc/[a-z!-]+|sql/[a-z!-]+|http/[a-z]+|client/(get|post|put|delete|request)|hato[a-z./-]*)[[:space:]]' "$f")
  batch=$(count '\((doseq|mapv|pmap|run!|for|keep|reduce)[[:space:]]' "$f")
  main=$(count '^\(defn-?[[:space:]]+-main' "$f")
  poly=$(count '^\((defmulti|defprotocol)[[:space:]]' "$f")
  uses=$(count '\[bucket(\.[a-z.-]+)?[[:space:]]+:as' "$f")
  score=$((try * 3 + throw * 2 + print + log + io * 2 + main * 3))
  rows+=("$score|| ${f#./} | ${ns:--} | $defn | $try | $throw | $print | $log | $io | $batch | $main | $poly | $uses |")
done

printf '%s\n' "${rows[@]}" | sort -t'|' -k1,1nr | cut -d'|' -f3- | sed 's/^/|/'

echo
echo "Columns: try/throw = error handling bucket could absorb; print/log = output that"
echo "could become bucket logs; io = calls to things the code doesn't control (wrap them);"
echo "batch = loops over inputs (gather-with collects every failure); main = scripts/jobs"
echo "(spill :exit :fail); poly = multimethods/protocols, which funnel! skips."
