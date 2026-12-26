#!/usr/bin/env bash
# Compile the native bundler archives for the HOST platform. Run by the dune
# archive rule; cwd is the package build dir, where native/ has been copied.
# Outputs into cwd:  libfennec_esbuild.a  libfennec_esbuild.h  libfennec_css.a
#
# In a checkout Go and Cargo fetch what they need and keep it. opam builds without a network and without a home to write to: it has
# fetched the sources of others before, as one archive that sources.sh makes.
set -euo pipefail

out="$(pwd)"

# macOS: pin the deployment target the C parts (Go's cgo, the Rust crates' bundled C such as libwebp)
# compile for. Left unset, each toolchain picks the running OS's version, and every later link of the
# CLI (which targets the SDK's) prints one "built for newer macOS version" warning per object file.
if [ "$(uname -s)" = "Darwin" ] && [ -z "${MACOSX_DEPLOYMENT_TARGET:-}" ]; then
  export MACOSX_DEPLOYMENT_TARGET=11.0
fi

case "$out" in
  */_build/*) shared="${out%/_build/*}/_build/cargo.noindex" ;;
  *) shared="$out/cargo.noindex" ;;
esac

cargo_flags=()
dir=$out
while [ "$dir" != / ] && [ ! -f "$dir/fennec-native-sources.tar.gz" ]; do dir=$(dirname "$dir"); done
if [ "$dir" != / ]; then
  others="$shared/others"
  mkdir -p "$others"
  tar xzf "$dir/fennec-native-sources.tar.gz" -C "$others"
  rm -rf native/go/vendor
  mv "$others/go/vendor" native/go/vendor
  export GOCACHE="$shared/go" GOFLAGS=-mod=vendor GOTOOLCHAIN=local CARGO_HOME="$shared/home"
  cargo_flags=(--offline --config 'source.crates-io.replace-with="others"' --config "source.others.directory=\"$others/rust/vendor\"")
fi

# esbuild -> Go c-archive (produces .a + .h). -s -w drops the symbol table and
# DWARF debug info, ~halving the archive with no runtime effect.
( cd native/go && go build -buildmode=c-archive -ldflags="-s -w" -o "$out/libfennec_esbuild.a" . )

# css/scss -> Rust staticlib. Cargo takes minutes, and every build folder of a checkout runs this rule for itself: dune's own,
# the dev loop's, its describe's, the release's (cli/dev/build_dir.ml). They all compile in one folder beside them, where
# the second finds the work done and two at once wait for each other. Cargo knows a package by its path and a change by the
# times of files, so the sources go into a folder named after what is in them, which is written once.
cd native/rust
sources="$shared/$(cksum Cargo.toml Cargo.lock src/* | cksum | cut -d ' ' -f 1)"
if [ ! -d "$sources" ]; then
  own="$sources.$$"
  mkdir -p "$own"
  cp -R Cargo.toml Cargo.lock src "$own"
  mv "$own" "$sources"
  # another build that began at the same moment was faster: mv has put this one into its folder
  rm -rf "$sources/${own##*/}"
fi
cd "$sources"
CARGO_TARGET_DIR="$shared/target" cargo build --release --locked --quiet ${cargo_flags[@]+"${cargo_flags[@]}"}
cp "$shared/target/release/libfennec_css.a" "$out/libfennec_css.a"
