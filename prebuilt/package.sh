#!/bin/sh
# The source archive of a release, which opam compiles. It has the framework, and of the program `fennec` only the small one that fetches it: so an install takes
# no Go, no Rust and seconds instead of minutes.
#
#   prebuilt/package.sh VERSION DIR [ADDRESS]
#
# DIR has the fennec-<system>.checksum of every program of this version (cli/release/ship), and gets fennec-VERSION.tar.gz. ADDRESS is the folder on the web in which
# the programs lie, the GitHub release of the version if not said. The same commit and programs give the same archive.

set -eu
version=$1
to=$(cd "$2" && pwd)
address=${3:-https://github.com/Anonyfox/fennec/releases/download/v$version}
cd "$(dirname "$0")/.."
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
cat "$to"/fennec-*.checksum > "$work/programs" 2>/dev/null || true
[ -s "$work/programs" ] || echo "there is no program of this version in $to: whoever installs this is told to compile it" >&2

# with what is not committed yet, for whoever tries it
name=fennec-$version
state=$(git stash create)
git archive --prefix="$name/" "${state:-HEAD}" | tar xf - -C "$work"
python3 -I - "$work" "$name" "$version" "$address" <<'P'
import re, shutil, sys
work, name, version, address = sys.argv[1:]
there = f"{work}/{name}"
for folder in (".claude", ".github", "buildkit", "cli", "examples", "test"):
    shutil.rmtree(f"{there}/{folder}")

def change(file, *changes):
    text = open(f"{there}/{file}").read()
    for what, by in changes:
        text, times = re.subn(what, lambda _: by, text, flags=re.M)
        if times != 1:
            sys.exit(f"{file} has {times} of {what}")
    open(f"{there}/{file}", "w").write(text)

programs = "; ".join('("%s", "%s")' % tuple(line.split()) for line in open(f"{work}/programs"))
change("prebuilt/releases.ml", (r'^let version = .*', f'let version = "{version}"'), (r'^let address = .*', f'let address = "{address}"'), (r'= \[\]$', f"= [ {programs} ]"))
change("prebuilt/dune", (r"^ \(name main\)$", " (name main)\n (public_name fennec)\n (package fennec)"))
# what only the program needs
change("dune-project", (r"^\(name fennec\)$", f"(name fennec)\n(version {version})"), (r"^  \(cmdliner\n.*\n", ""), (r"^  \(conf-rust-2024 :build\)\n", ""))
change("fennec.opam.template", (r"^# Go, for esbuild\ndepexts: \[\n(.*\n)*?\]\n", ""), (r"^# Go and Cargo get no network(.*\n)*?(?=# the tests stand)", ""))
P
(cd "$work/$name" && dune build --root . --workspace release.workspace ./fennec.opam 2>/dev/null && rm -rf _build)
grep -q "^version: \"$version\"" "$work/$name/fennec.opam"
if grep -n "conf-rust\|cmdliner\|golang" "$work/$name/fennec.opam"; then echo "the package still wants what only the program needs" >&2; exit 1; fi
python3 -I prebuilt/pack.py "$work" "$to/$name.tar.gz" "$name"
echo "$name.tar.gz: $(($(wc -c < "$to/$name.tar.gz") / 1024)) KB, programs for $(cut -d ' ' -f 1 "$work/programs" | tr '\n' ' ')"
