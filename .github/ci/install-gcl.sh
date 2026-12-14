#!/bin/bash
# GCL: built from the newest source release on ftp.gnu.org.  The build
# is cached between runs.
source "$(dirname "$0")/lib.sh"
V=
SHA=
PREFIX="$LISP_HOME/gcl"
fetch https://ftp.gnu.org/gnu/gcl/ gcl-index.html
echo "GCL source releases on ftp.gnu.org:"
grep -o 'gcl-[0-9][0-9.]*[0-9]\.tar\.gz.\{0,80\}' gcl-index.html | sed 's/<[^>]*>//g' | sort -V | tail -5 || true
if [ -z "$V" ]; then
  V=$(grep -o 'gcl-[0-9][0-9.]*[0-9]\.tar\.gz' gcl-index.html | sed 's/^gcl-//; s/\.tar\.gz$//' | sort -uV | tail -1)
fi
echo "Using GCL $V"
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
