#!/usr/bin/env bash
set -euo pipefail

cabal build -O2 exe:aoc26
binary=$(cabal list-bin -O2 exe:aoc26)

"$binary" 3 --benchmark < data/03.txt
for _ in {1..4}; do "$binary" 3 --benchmark < data/03.txt >/dev/null; done
for _ in {1..20}; do "$binary" 3 --benchmark < data/03.txt; done | awk '
    $1 == "p1_ns:" { p1 += $2 }
    $1 == "p2_ns:" { p2 += $2 }
    END {
        print "Average of 20 runs:"
        printf "  Part 1: %.3f us\n  Part 2: %.3f us\n  Combined: %.3f us\n",
            p1 / 20000, p2 / 20000, (p1 + p2) / 20000
    }'
