#!/bin/bash
# Runs one test file against what has been built and shows the result, for example: run-one.sh m8 --test-name-pattern=moves
here="$(cd "$(dirname "$0")" && pwd)"
log="${TMPDIR:-/tmp}/run-$1.log"
file="test/$1.test.mjs"
shift
cd "$here/.." || exit 1
"$here/with-rust.sh" node --no-warnings --test --test-force-exit --test-reporter=spec "$@" "$file" > "$log" 2>&1
result=$?
grep -E '^\s*(✔|✖|ℹ (pass|fail))' "$log" | awk '!seen[$0]++' | cut -c1-200
sed -n '/^✖ failing tests/,$p' "$log" | cut -c1-900 | sed -n '2,60p'
exit $result
