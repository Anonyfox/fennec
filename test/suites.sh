#!/bin/sh
# Every suite of every example, as whoever writes that app runs it: `fennec test http`, `browser` and `system`. The gate has none of them, for each starts the app, and
# most of them a browser. Ten minutes. What a suite says is shown when it fails.

set -eu
cd "$(dirname "$0")/.."
dune build cli/fennec.exe
fennec=$PWD/_build/default/cli/fennec.exe
said=$(mktemp)
trap 'rm -f "$said"' EXIT
failed=0
for suite in $(git ls-files 'examples/*/test/*' | cut -d / -f 1-4 | sort -u); do
  cut=${suite##*/}
  case $cut in http | browser | system) ;; *) continue ;; esac
  app=${suite%/test/*}
  if (cd "$app" && "$fennec" test "$cut") > "$said" 2>&1; then echo "ok    $app $cut"; else cat "$said"; echo "FAIL  $app $cut"; failed=1; fi
done
exit $failed
