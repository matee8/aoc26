#!/usr/bin/env bash
set -euo pipefail

mkdir -p haskell/build
ghc -O2 -XHaskell2010 -ihaskell/app haskell/app/Main.hs -rtsopts -outputdir haskell/build -o haskell/build/aoc26
binary="./haskell/build/aoc26"

day=$1
printf -v input 'data/%02d.txt' "$day"

"$binary" "$day" --benchmark < "$input"
for _ in {1..4}; do "$binary" "$day" --benchmark < "$input" >/dev/null; done
for _ in {1..20}; do "$binary" "$day" --benchmark < "$input"; done | awk '
    $1 == "p1_ns:" { p1 += $2 }
    $1 == "p2_ns:" { p2 += $2 }
    END {
        print "Average of 20 runs:"
        printf "  Part 1: %.3f us\n  Part 2: %.3f us\n  Combined: %.3f us\n",
            p1 / 20000, p2 / 20000, (p1 + p2) / 20000
    }'
