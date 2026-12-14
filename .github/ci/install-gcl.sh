#!/bin/bash
# GCL: built from its newest source release on ftp.gnu.org.  The build
# is cached between runs.
source "$(dirname "$0")/lib.sh"
V=2.7.1
SHA=79d0bb65b82df81c078bc55c4cda3fe4d766d87e3bfe10fde0b2f728204e1015
PREFIX="$LISP_HOME/gcl"
sudo apt-get install -y -qq libgmp-dev libreadline-dev > /dev/null
if [ ! -x "$PREFIX/bin/gcl" ]; then
  fetch "https://ftp.gnu.org/gnu/gcl/gcl-$V.tar.gz" gcl.tar.gz
  check_sha gcl.tar.gz "$SHA"
  tar xzf gcl.tar.gz
  (cd "gcl-$V" && ./configure --prefix="$PREFIX" --disable-xgcl --disable-tkconfig > configure.log 2>&1 && make > make.log 2>&1 && make install > install.log 2>&1) || {
    for f in "gcl-$V"/*.log; do echo "== $f"; tail -n 40 "$f"; done; exit 1; }
fi
make_runner env GCL_ANSI=t "$PREFIX/bin/gcl" -batch -load FILE -eval '(si::bye 1)'
note "GCL $V (built from the ftp.gnu.org source release, released 2025-04-11)"
