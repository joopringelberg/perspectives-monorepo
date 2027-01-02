#!/bin/bash
# Runs the acceptance commands of all milestones and the tests of the shared code, one after another, and
# shows only the results. With "release" it tests the packaged app instead and then makes the disk image.
here="$(cd "$(dirname "$0")" && pwd)"
logs="${TMPDIR:-/tmp}"
failed=0
run() { # name, command...
  local name="$1" result
  shift
  "$here/with-rust.sh" "$@" > "$logs/run-$name.log" 2>&1
  result=$?
  [ $result -eq 0 ] || { failed=1; grep -aE '^✖' "$logs/run-$name.log" | sort -u | head -20; }
  echo "$name: exit $result $(grep -aE '^ℹ (pass|fail)' "$logs/run-$name.log" | tr '\n' ' ')"
}
cd "$here/.." || exit 1
if [ "$1" = release ]; then
  "$here/rebuild.sh" core || exit 1
  run release pnpm run test:release
  run m1 pnpm run test:m1
  run backup node --no-warnings --test test/backup.test.mjs test/browser-documents.test.mjs
else
  for milestone in m9 m8 m7 m5 m4 m3 m2 m1; do run $milestone pnpm run test:$milestone; done
  run diagnostics node --no-warnings --test $(git ls-files diagnostics | grep '\.test\.mjs$')
fi
cd ../perspectives-core || exit 1
export TERM=xterm
for name in timedTransactions runtimeLifecycle transactionOwnership installationRouting peerDelivery snapshotRecovery recovery; do run $name pnpm run test:$name; done
run core node --test test/*.test.mjs
cd ../perspectives-proxy && run proxy node --test test/*.test.mjs
cd ../mycontexts && run mycontexts node --test test/*.test.mjs
run browser-build pnpm run build
cd ../mycontexts-desktop || exit 1
if [ "$1" = release ]; then run image pnpm run make:release; fi
[ $failed -eq 0 ] && echo "Everything passed" || echo "Something failed; the logs are $logs/run-*.log"
exit $failed
