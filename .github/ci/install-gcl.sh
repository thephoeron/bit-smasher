#!/bin/bash
# GCL: built from the newest source release on ftp.gnu.org.  The build
# is cached between runs.
source "$(dirname "$0")/lib.sh"
V=
SHA=
PREFIX="$LISP_HOME/gcl"
echo "GCL releases on ftp.gnu.org:"
curl -fsSL https://ftp.gnu.org/gnu/gcl/ | grep -o 'gcl-[0-9.]*\.tar\.gz">[^<]*</a> *[0-9-]* [0-9:]*' | tail -5
if [ -z "$V" ]; then
  V=$(curl -fsSL https://ftp.gnu.org/gnu/gcl/ | grep -o 'gcl-[0-9.]*[0-9]\.tar\.gz' | sed 's/^gcl-//; s/\.tar\.gz$//' | sort -uV | tail -1)
fi
sudo apt-get install -y -qq libgmp-dev libreadline-dev > /dev/null
if [ ! -x "$PREFIX/bin/gcl" ]; then
  fetch "https://ftp.gnu.org/gnu/gcl/gcl-$V.tar.gz" gcl.tar.gz
  check_sha gcl.tar.gz "$SHA"
  tar xzf gcl.tar.gz
  (cd "gcl-$V" && ./configure --prefix="$PREFIX" --disable-xgcl --disable-tkconfig > configure.log 2>&1 && make > make.log 2>&1 && make install > install.log 2>&1) || {
    tail -40 "gcl-$V"/*.log; exit 1; }
fi
make_runner env GCL_ANSI=t "$PREFIX/bin/gcl" -batch -load FILE -eval '(si::bye 1)'
note "GCL $V (built from the ftp.gnu.org source release)"
