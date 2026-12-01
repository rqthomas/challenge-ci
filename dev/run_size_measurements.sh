#!/bin/sh
# Runs dev/size_measurements.R for each stage and size under /usr/bin/time (macOS -l, Linux -v)
# and prints one line per run: stage, rows, cells, seconds of the stage, total peak memory.
# Usage, from the repository root: sh dev/run_size_measurements.sh <work folder> [sizes...]
work=$1; shift
sizes=${*:-"100000 1000000 5000000 10000000"}
mkdir -p "$work"
flag=-l; [ "$(uname)" = Linux ] && flag=-v
for stage in intake scoring baselines; do
  for n in $sizes; do
    out=$( { /usr/bin/time $flag Rscript dev/size_measurements.R "$stage" "$n" "$work" ; } 2>&1 )
    result=$(echo "$out" | grep '^RESULT' | sed 's/RESULT //')
    peak=$(echo "$out" | awk '/maximum resident set size/ {print $1} /Maximum resident set size/ {print $NF * 1024}')
    echo "$result peak_gb=$(echo "$peak" | awk '{printf "%.1f", $1 / 1073741824}')"
    if [ -z "$result" ]; then echo "$out" | tail -5; fi
  done
done
