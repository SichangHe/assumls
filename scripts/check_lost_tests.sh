#!/bin/bash
# Usage: check_lost_tests.sh BASE
# Fails if a test that existed where HEAD branched off BASE is gone, unless a commit message since then has a line `Removes-test: NAME`.
# Compares names only, so a renamed test counts as gone. Resources: very little.
set -euo pipefail
base=$(git merge-base "$1" HEAD)
names() {
  git grep -hE -A5 '^\s*#\[(tokio::)?test' "$1" -- '*.rs' |
    sed -nE 's/^\s*(pub )?(async )?fn ([a-z0-9_]+).*/\3/p' | sort
}
before=$(names "$base")
after=$(names HEAD)
[ -n "$before" ] || { echo "found no tests in $base"; exit 1; }
allowed=$(git log --format=%B "$base..HEAD" | sed -nE 's/^Removes-test: *([a-z0-9_]+) *$/\1/p' | sort)
lost=$(comm -23 <(echo "$before") <(echo "$after") | grep -vxF -f <(echo "${allowed:-none allowed}") || true)
[ -z "$lost" ] || { printf 'lost tests; restore them, or name each in a commit message as "Removes-test: NAME":\n%s\n' "$lost"; exit 1; }
