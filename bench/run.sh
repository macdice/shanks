#!/bin/sh
# Time each benchmark program, best of N runs (default 2).
here=$(cd "$(dirname "$0")" && pwd)
runner=${RUNNER:-$here/../shanks}
n=${N:-2}
for b in fib loop objects strings actors; do
  best=""
  for k in $(seq "$n"); do
    s=$(date +%s.%N); out=$("$runner" "$here/$b.pony" 2>&1); e=$(date +%s.%N)
    t=$(echo "$e - $s" | bc)
    if [ -z "$best" ] || [ "$(echo "$t < $best" | bc)" = 1 ]; then best=$t; fi
  done
  printf '%-8s %6.2fs  %s\n' "$b" "$best" "$out"
done
