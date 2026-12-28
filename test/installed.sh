#!/bin/sh
# Fennec as opam installs it, and a new app that stands on it: `fennec new`, the files of the README, its tests, `fennec release`, and
# the page that the one file serves. The libraries are built where hunt is not there, and `fennec release` refuses an app that has any of it. It takes two minutes.
#
#   sh test/installed.sh            with the program compiled, as from the repository
#   sh test/installed.sh prebuilt   as from a release: the program is compiled apart, and fetched when it is needed

set -eu
cd "$(dirname "$0")/.."
there=$(mktemp -d)
server=
trap '[ -z "$server" ] || kill "$server" 2>/dev/null || true; rm -rf "$there"' EXIT
fail() { echo "$1" >&2; exit 1; }

# as from the archive of a release, with what is not committed yet
cp README.md "$there"
if [ "${1:-}" = prebuilt ]; then
  mkdir "$there/web"
  dune exec cli/release/ship/ship.exe "$there/web"
  prebuilt/package.sh 9.9.9 "$there/web" "file://$there/web"
  tar xzf "$there/web/fennec-9.9.9.tar.gz" -C "$there"
  mv "$there/fennec-9.9.9" "$there/source"
  export XDG_CACHE_HOME="$there/cache"
else
  mkdir "$there/source"
  state=$(git stash create)
  git archive "${state:-HEAD}" | tar xf - -C "$there/source"
fi
cd "$there/source"
# on macOS the build cannot see hunt at all; elsewhere the META says whether somebody would need it
without_hunt=
if command -v sandbox-exec >/dev/null; then
  hunt=$(ocamlfind query hunt 2>/dev/null || true)
  if [ -n "$hunt" ]; then
    echo "(version 1)(allow default)(deny file-read* (subpath \"$(cd "$hunt" && pwd -P)\"))" > "$there/without_hunt"
    without_hunt="sandbox-exec -f $there/without_hunt"
  fi
fi
$without_hunt dune build -p fennec --workspace release.workspace @install
if grep -n "hunt" _build/default/META.fennec; then fail "whoever installs fennec would get hunt"; fi
dune install -p fennec --workspace release.workspace --prefix "$there/prefix" --display quiet
rm -rf "$there/source"
# what a switch of opam knows by itself
export PATH="$there/prefix/bin:$PATH"
export OCAMLPATH="$there/prefix/lib${OCAMLPATH:+:$OCAMLPATH}"
export CAML_LD_LIBRARY_PATH="$there/prefix/lib/stublibs${CAML_LD_LIBRARY_PATH:+:$CAML_LD_LIBRARY_PATH}"

cd "$there"
fennec new den
cd den
mkdir -p collections web/methods web/publications
# the README says at the top of each of its files where it goes
awk '/^```ocaml/ { first = 1; next } /^```/ { file = "" } first { first = 0; file = /^\(\* .*\/.* \*\)$/ ? $2 : "" } file { print > file }' ../README.md
# a page in another language, which has its address in that one
app=$(ls web/apps | head -n 1)
mkdir "web/apps/$app/lang_"
echo 'let view = <main><h1>{t "Hello {name}" ~name:(Fur.Time.long 86400.)}</h1></main>' > "web/apps/$app/lang_/hello.mlx"
fennec texts de
awk '/^msgid "Hello/ { print; getline; print "msgstr \"Hallo {name}\""; next } /^msgid "hello"/ { print; getline; print "msgstr \"hallo\""; next } { print }' texts/de.po > ../de.po
mv ../de.po texts/de.po
fennec test
fennec release
exe=$PWD/$(find dist -type f -perm -u+x | head -n 1)

port=${PORT:-4660}
cd "$there"
PORT=$port FENNEC_SECRET=0123456789abcdef0123456789abcdef MONGO_URL=:memory: "$exe" > log 2>&1 &
server=$!
page=$(curl -fs --retry 40 --retry-delay 1 --retry-connrefused "http://localhost:$port/notes") || { cat log >&2; exit 1; }
case $page in *'placeholder="A note"'*) ;; *) fail "it serves no notes: $page" ;; esac
page=$(curl -fs "http://localhost:$port/de/hallo")
case $page in *'<html lang="de"'*'Hallo 2. Januar 1970'*'/de.js"'*) ;; *) fail "it speaks no German: $page" ;; esac
case $(curl -fs -o /dev/null -w '%{http_code} %{redirect_url}' "http://localhost:$port/de/hello") in "301 "*/de/hallo) ;; *) fail "a page has two addresses" ;; esac
curl -fs "http://localhost:$port/_apps/$app/de.js" | grep -q 'Hallo {name}' || fail "a page has no German for its script"
kill "$server"
wait "$server" || true
# started in the folder where it was built it is as much in production, and has nothing in it that is only for whoever writes the app
PORT=$port MONGO_URL=:memory: "$(find den/_build -path '*release*' -name server.exe | head -n 1)" > log 2>&1 &
server=$!
mailbox=$(curl -s --retry 40 --retry-delay 1 --retry-connrefused -o /dev/null -w '%{http_code}' "http://localhost:$port/_fennec/mailbox")
[ "$mailbox" = 404 ] || { cat log >&2; fail "a release in its build folder is not in production"; }
echo "a new app builds, passes its tests, and serves its page from a file of $(($(wc -c < "$exe") / 1000000)) MB"
