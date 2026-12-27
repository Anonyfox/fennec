#!/bin/sh
# Fennec's own release for Linux, and one of an app that is made with it, from any machine with Docker. The program is compiled in a container, opam installs the source
# archive, which wants no Go and no Rust, and the small `fennec` in it fetches the program. With that a new app is built by `fennec release --target`, and runs in an image
# with nothing beside it. The first time this compiles every package, some ten minutes; Docker keeps them.
#
#   sh test/container.sh [linux/amd64|linux/arm64]      without it, for the kind of this machine

set -eu
cd "$(dirname "$0")/.."
source=$PWD
fennec=$source/_build/default/cli/fennec.exe
[ -x "$fennec" ] || { echo "dune build @install first" >&2; exit 1; }
platform=${1:-linux/$(docker version --format '{{.Server.Arch}}')}
there=$(mktemp -d)
trap 'docker rm -f fennec-proof >/dev/null 2>&1 || true; docker volume rm fennec-proof >/dev/null 2>&1 || true; docker rmi fennec-proof:app fennec-proof:base >/dev/null 2>&1 || true; rm -rf "$there"' EXIT
fail() { echo "$1" >&2; exit 1; }

mkdir "$there/image" "$there/image/web"
state=$(git stash create)
git archive --prefix=fennec/ "${state:-HEAD}" -o "$there/image/fennec.tar"
cp fennec.opam "$there/image/whole.opam"
# what opam reads of the archive says nothing of the programs, so the packages are compiled once for both
sh prebuilt/package.sh 9.9.9 "$there/image/web" file:///web
tar xzf "$there/image/web/fennec-9.9.9.tar.gz" -C "$there/image" --strip-components 1 fennec-9.9.9/fennec.opam
cat > "$there/image/Dockerfile" <<'D'
FROM ocaml/opam:debian-13-ocaml-5.4 AS packages
WORKDIR /home/opam/packages
COPY --chown=opam:opam fennec.opam ./
RUN sudo apt-get update -qq && opam update --yes && opam install . --deps-only --yes

FROM packages AS compiling
# --deps-only leaves out what the package itself wants of the system, which is Go
RUN opam install hunt --yes && sudo apt-get install -qq -y libzstd-dev golang
COPY --chown=opam:opam whole.opam ./fennec.opam
RUN opam install . --deps-only --yes
ADD --chown=opam:opam fennec.tar /home/opam
WORKDIR /home/opam/fennec
RUN mkdir ../web && opam exec -- dune exec cli/release/ship/ship.exe ../web

FROM scratch AS programs
COPY --from=compiling /home/opam/web /

FROM packages AS installed
RUN ! command -v go && ! command -v cargo
COPY web /web
RUN tar xzf /web/fennec-9.9.9.tar.gz -C /home/opam && opam install /home/opam/fennec-9.9.9 --yes
D
docker build --platform "$platform" --target programs -o "$there/image/web" "$there/image"
sh prebuilt/package.sh 9.9.9 "$there/image/web" file:///web
docker build --platform "$platform" --target installed -t fennec-proof:base "$there/image"

cd "$there"
"$fennec" new den
cd den
mkdir -p collections web/methods web/publications
awk '/^```ocaml/ { first = 1; next } /^```/ { file = "" } first { first = 0; file = /^\(\* .*\/.* \*\)$/ ? $2 : "" } file { print > file }' "$source/README.md"
"$fennec" release --target "$platform" --build-image fennec-proof:base
file=dist/$(echo "$platform" | tr / -)/server
[ -x "$file" ] || fail "there is no $file"
grep -q '^notes$' .fennec/collections.txt || fail "it does not say what the collections hold"
"$fennec" release --target "$platform" --build-image fennec-proof:base --image fennec-proof:app

# nothing is written but in the volumes, and what is there stays
docker run -d --name fennec-proof --platform "$platform" --read-only -p 127.0.0.1::8080 -v fennec-proof:/data -e MONGO_URL=burrow:///data/db -e FENNEC_SECRET=0123456789abcdef0123456789abcdef fennec-proof:app >/dev/null
answers() { curl -fs --retry 20 --retry-delay 1 --retry-all-errors "http://$(docker port fennec-proof 8080)/notes" | grep -q 'placeholder="A note"'; }
answers || { docker logs fennec-proof; fail "it serves no notes"; }
docker restart fennec-proof >/dev/null
answers || { docker logs fennec-proof; fail "it does not come back"; }

# names are looked up, and a certificate is trusted: this server speaks TLS, and nothing of a database
said=$(docker run --rm --platform "$platform" -e FENNEC_SECRET=0123456789abcdef0123456789abcdef -e "MONGO_URL=mongodb://example.com:443/x?tls=true&serverSelectionTimeoutMS=8000" fennec-proof:app /app/server migrate 2>&1 || true)
case $said in *"does not answer"*"invalid reply from server"*) ;; *) fail "it does not trust who is to be trusted: $said" ;; esac
# the same file where the C library is another one
docker run --rm --platform "$platform" -v "$PWD/$(dirname "$file"):/den" alpine:3 /usr/bin/env -i /den/server check
echo "a new app is released for $platform: one file of $(($(wc -c < "$file") / 1048576)) MB, and an image with nothing beside it"
