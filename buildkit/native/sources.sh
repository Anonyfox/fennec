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
python3 -I - "$work" "$archive" <<'PY'
import gzip, os, sys, tarfile
work, archive = sys.argv[1:]
names = sorted(os.path.relpath(os.path.join(d, f), work) for top in ("go/vendor", "rust/vendor") for d, _, fs in os.walk(os.path.join(work, top)) for f in fs)
with open(archive, "wb") as raw, gzip.GzipFile("", "wb", 9, raw, 0) as zipped, tarfile.open(fileobj=zipped, mode="w", format=tarfile.USTAR_FORMAT) as tar:
    for name in names:
        info = tar.gettarinfo(os.path.join(work, name), name)
        info.uid = info.gid = info.mtime = 0
        info.uname = info.gname = ""
        info.mode = 0o644
        with open(os.path.join(work, name), "rb") as file:
            tar.addfile(info, file)
PY
if command -v sha256sum >/dev/null; then sum=$(sha256sum "$archive"); else sum=$(shasum -a 256 "$archive"); fi
echo "checksum: \"sha256=${sum%% *}\""
