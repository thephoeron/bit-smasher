#!/bin/bash
# Clasp: built from the source archive of its GitHub release (the release
# has no binaries), with the Ubuntu packages and koga options that
# Clasp's own CI and Debian packaging use.  The build is cached between
# runs.
source "$(dirname "$0")/lib.sh"
V=3.0.1
SHA=ec7ac4f34a89d899388dc0ce721a9177c8252cc2b3ef501ff5fc0a6fe623b3ee
PREFIX="$LISP_HOME/clasp"
apt_install binutils-gold clang-18 libclang-18-dev libclang-cpp18-dev llvm-18 llvm-18-dev libelf-dev libgmp-dev libunwind-dev ninja-build sbcl libexpat1-dev libfmt-dev libboost-all-dev
if [ ! -x "$PREFIX/bin/clasp" ]; then
  gh release download "$V" -R clasp-developers/clasp -p "clasp-$V.tar.gz"
  check_sha "clasp-$V.tar.gz" "$SHA"
  mkdir clasp-src
  tar xzf "clasp-$V.tar.gz" -C clasp-src
  SRC=clasp-src
  if [ ! -e "$SRC/koga" ]; then SRC=$(dirname "$(find clasp-src -maxdepth 2 -name koga | head -1)"); fi
  cd "$SRC"
  SYNC=; [ -d dependencies ] && SYNC=--skip-sync
  ./koga $SYNC --build-mode=native --ldlibs=-ldl \
    --bin-path="$PREFIX/bin/" --share-path="$PREFIX/share/clasp/" \
    --lib-path="$PREFIX/lib/clasp/" --dylib-path="$PREFIX/lib/" \
    --pkgconfig-path="$PREFIX/lib/pkgconfig/" > koga.log 2>&1 || { tail -n 40 koga.log; exit 1; }
  ninja -C build > ninja.log 2>&1 || { tail -n 60 ninja.log; exit 1; }
  ninja -C build install > install.log 2>&1 || { tail -n 40 install.log; exit 1; }
fi
# The binary does not find libclasp.so by itself once the build tree is
# gone (as when the build comes from the cache), so name its directory.
LIBDIR=$(dirname "$(find "$PREFIX" -name 'libclasp.so*' | head -n 1)")
echo "libclasp.so in $LIBDIR"
make_runner env LD_LIBRARY_PATH="$LIBDIR" "$PREFIX/bin/clasp" --norc --non-interactive --load FILE
note "Clasp $V (built from its GitHub release source archive, tagged 2026-06-24)"
