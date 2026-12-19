#!/usr/bin/env bash
# Compile the native bundler archives for the HOST platform. Run by the dune
# archive rule; cwd is the package build dir, where native/ has been copied.
# Outputs into cwd:  libfennec_esbuild.a  libfennec_esbuild.h  libfennec_css.a
set -euo pipefail

out="$(pwd)"

# macOS: pin the deployment target the C parts (Go's cgo, the Rust crates' bundled C such as libwebp)
# compile for. Left unset, each toolchain picks the running OS's version, and every later link of the
# CLI (which targets the SDK's) prints one "built for newer macOS version" warning per object file.
if [ "$(uname -s)" = "Darwin" ] && [ -z "${MACOSX_DEPLOYMENT_TARGET:-}" ]; then
  export MACOSX_DEPLOYMENT_TARGET=11.0
fi

# esbuild -> Go c-archive (produces .a + .h). -s -w drops the symbol table and
# DWARF debug info, ~halving the archive with no runtime effect.
( cd native/go && go build -buildmode=c-archive -ldflags="-s -w" -o "$out/libfennec_esbuild.a" . )

# css/scss -> Rust staticlib
( cd native/rust && cargo build --release --quiet )
cp native/rust/target/release/libfennec_css.a "$out/libfennec_css.a"

echo "[fennec-buildkit] native archives built"
