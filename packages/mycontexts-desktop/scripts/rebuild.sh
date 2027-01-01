#!/bin/bash
# Rebuilds the development app after a change: the pages, the host, the window bridge and the native part.
# With "noui" it skips the pages, with "core" it first rebuilds the PDR for the browser. Never run this during a test.
here="$(cd "$(dirname "$0")" && pwd)"
logs="${TMPDIR:-/tmp}"
cd "$here/../.." || exit 1
build() { # directory, script
  (cd "$1" && caffeinate -i pnpm run "$2") > "$logs/build-$1.log" 2>&1 && return
  echo "$1 failed; see $logs/build-$1.log"
  grep -E 'error|Error' "$logs/build-$1.log" | head -20
  exit 1
}
if [ "$1" = core ]; then for package in perspectives-core perspectives-proxy perspectives-pageworker perspectives-sharedworker; do build $package build; done; fi
if [ "$1" != noui ]; then build mycontexts build:root; fi
build mycontexts-desktop build:host
build mycontexts-desktop build:window
cd mycontexts-desktop || exit 1
"$here/with-rust.sh" pnpm exec tauri build --debug --no-bundle --config '{"build":{"beforeBuildCommand":""}}' > "$logs/build-native.log" 2>&1 \
  || { grep -E '^error|-->' "$logs/build-native.log" | head -20; exit 1; }
echo "Built"
