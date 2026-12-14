#!/bin/bash
# Clasp: a Linux binary from its GitHub release, if the release has one.
source "$(dirname "$0")/lib.sh"
V=3.0.1
SHA=
echo "Assets of Clasp $V:"
gh release view "$V" -R clasp-developers/clasp --json assets -q '.assets[] | "\(.name) \(.size)"'
ASSET=$(gh release view "$V" -R clasp-developers/clasp --json assets -q '.assets[].name' | grep -E 'amd64\.deb$|x86[-_]64.*linux.*\.tar\.(gz|xz|bz2|zst)$' | head -1 || true)
if [ -z "$ASSET" ]; then
  echo "::error::Clasp $V has no Linux binary in its GitHub release"
  exit 1
fi
gh release download "$V" -R clasp-developers/clasp -p "$ASSET"
check_sha "$ASSET" "$SHA"
case "$ASSET" in
  *.deb) sudo apt-get install -y -qq "./$ASSET" > /dev/null; CLASP=$(command -v clasp) ;;
  *) mkdir -p "$LISP_HOME/clasp" && tar xf "$ASSET" -C "$LISP_HOME/clasp" --strip-components=1; CLASP="$LISP_HOME/clasp/bin/clasp" ;;
esac
make_runner "$CLASP" --norc --non-interactive --load FILE
note "Clasp $V (GitHub release $ASSET, tagged 2026-06-24)"
