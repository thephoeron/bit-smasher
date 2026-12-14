#!/bin/bash
# GCL: Ubuntu's gcl27 package (GCL 2.7.0).  GCL's newest release, 2.7.1,
# has no Linux binary, and building it from source here did not finish.
source "$(dirname "$0")/lib.sh"
apt_install gcl27
GCL=$(command -v gcl27 || command -v gcl)
make_runner env GCL_ANSI=t "$GCL" -batch -load FILE -eval '(si::bye 1)'
note "GCL $(dpkg-query -W -f='${Version}' gcl27) (Ubuntu 24.04 gcl27 package)"
