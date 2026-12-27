#!/bin/sh
# A release for Linux, from any machine with Docker: a new app is built by `fennec release --target`, and runs in an image with nothing beside it. For that Fennec is
# installed in a container as opam does it. The first time this compiles every package, some ten minutes; Docker keeps them.
#
#   sh test/container.sh [linux/amd64|linux/arm64]      without it, for the kind of this machine

set -eu
cd "$(dirname "$0")/.."
source=$PWD
fennec=$source/_build/default/cli/fennec.exe
[ -x "$fennec" ] || { echo "dune build @install first" >&2; exit 1; }
platform=${1:-linux/$(docker version --format '{{.Server.Arch}}')}
there=$(mktemp -d)
trap 'docker rm -f fennec-proof >/dev/null 2>&1 || true; docker volume rm fennec-proof >/dev/null 2>&1 || true; rm -rf "$there"' EXIT
fail() { echo "$1" >&2; exit 1; }

mkdir "$there/image"
state=$(git stash create)
git archive --prefix=fennec/ "${state:-HEAD}" -o "$there/image/fennec.tar"
tar xf "$there/image/fennec.tar" -C "$there/image" --strip-components 1 fennec/fennec.opam
cat > "$there/image/Dockerfile" <<'D'
FROM ocaml/opam:debian-13-ocaml-5.4
WORKDIR /home/opam/packages
COPY --chown=opam:opam fennec.opam ./
RUN sudo apt-get update -qq && opam update --yes && opam install . hunt --deps-only --yes && opam install hunt --yes
ADD --chown=opam:opam fennec.tar /home/opam
RUN opam install /home/opam/fennec --yes
D
docker build --platform "$platform" -t fennec-proof:base "$there/image"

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
