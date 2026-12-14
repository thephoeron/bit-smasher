#!/bin/bash
# ECL: built from the release source archive on common-lisp.net (ECL
# ships no binaries).  The build is cached between runs.
source "$(dirname "$0")/lib.sh"
V=26.3.27
SHA=416d5707bf11d2b3d8d33d6791419a786e4cc59ac0cc3ec505ee59b51a9f5c9a
PREFIX="$LISP_HOME/ecl"
sudo apt-get install -y -qq libgmp-dev libffi-dev > /dev/null
if [ ! -x "$PREFIX/bin/ecl" ]; then
  fetch "https://common-lisp.net/project/ecl/static/files/release/ecl-$V.tgz" ecl.tgz
  check_sha ecl.tgz "$SHA"
  tar xzf ecl.tgz
  (cd "ecl-$V" && ./configure --prefix="$PREFIX" > /dev/null && make -j"$(nproc)" > /dev/null && make install > /dev/null)
fi
make_runner "$PREFIX/bin/ecl" --norc --load FILE --eval '(ext:quit 1)'
note "ECL $V (built from the common-lisp.net source release, released 2026-03-27)"
