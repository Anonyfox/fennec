#!/usr/bin/env bash
# Emit (on stdout) the dune (c_library_flags ...) sexp listing the system
# libraries the esbuild (Go) and CSS (Rust) static archives need on THIS OS.
# These flags are passed straight to the C linker, so they are raw linker args
# (NO -cclib wrapping). Libraries the OCaml runtime already links (-lc/-lm) are
# omitted. The dune rule redirects this into link_flags.sexp.
set -euo pipefail

case "$(uname -s)" in
  Darwin)
    # Go: CoreFoundation + Security + resolv. Rust: iconv. notify (fs events):
    # CoreServices (FSEvents).
    # libmongoc needs -lresolv too, so a binary linking both names it twice — legitimately. ld64 from
    # Xcode 15 on warns about every such duplicate; silence that one notice where the linker knows the
    # switch (an older ld rejects it, so probe instead of assuming).
    quiet=""
    if printf 'int main(void){return 0;}\n' | cc -x c - -Wl,-no_warn_duplicate_libraries -o /dev/null >/dev/null 2>&1; then
      quiet=" -Wl,-no_warn_duplicate_libraries"
    fi
    printf '(-framework CoreFoundation -framework CoreServices -framework Security -lresolv -liconv%s)\n' "$quiet"
    ;;
  *)
    # Linux/glibc. Go: pthread + dl + resolv. Rust staticlib:
    # rt + util + pthread + dl; cc brings what unwinds, static or not. notify uses inotify (no extra lib).
    # The DWARF of all the C, Go and Rust in the program is a quarter of it. OCaml's own backtraces do not need it.
    printf '(-lpthread -ldl -lresolv -lrt -lutil -Wl,--strip-debug)\n'
    ;;
esac
