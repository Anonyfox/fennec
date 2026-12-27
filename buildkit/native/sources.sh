#!/usr/bin/env bash
# The sources of others that build.sh compiles, as one archive: esbuild for Go, and the crates of Cargo.lock for every system.
# opam fetches it with a release (extra-source in fennec.opam.template), and then neither Go nor Cargo asks a network.
#
#   buildkit/native/sources.sh DIR    writes DIR/fennec-native-sources.tar.gz and says what the template has to say about it
#
# The same go.sum and Cargo.lock give the same archive, byte for byte.
set -euo pipefail

to=$(cd "$1" && pwd)
cd "$(dirname "$0")"
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

mkdir "$work/go" "$work/rust"
cp go/* "$work/go"
cp -R rust/Cargo.toml rust/Cargo.lock rust/src "$work/rust"
(cd "$work/go" && go mod vendor)
(cd "$work/rust" && cargo vendor --locked --versioned-dirs vendor >/dev/null)

archive=$to/fennec-native-sources.tar.gz
python3 -I ../../prebuilt/pack.py "$work" "$archive" go/vendor rust/vendor
if command -v sha256sum >/dev/null; then sum=$(sha256sum "$archive"); else sum=$(shasum -a 256 "$archive"); fi
echo "checksum: \"sha256=${sum%% *}\""
