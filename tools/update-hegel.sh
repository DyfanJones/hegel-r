#!/bin/sh
# Usage: tools/update-hegel.sh 0.53.10
# Pins a new hegeltest-c and copies its matching header. Review the header diff.
set -e
V="$1"; [ -n "$V" ] || { echo "usage: $0 <version>"; exit 1; }
cd "$(dirname "$0")/../src/rust"
sed -i.bak "s/^hegeltest-c = .*/hegeltest-c = \"=$V\"/" Cargo.toml && rm Cargo.toml.bak
cargo update -p hegeltest-c
SRC=$(cargo metadata --format-version 1 --locked | tr ',' '\n' | sed -n "s/.*\"manifest_path\":\"\(.*hegeltest-c-$V\)\/Cargo.toml\".*/\1/p" | head -1)
{ echo "/* Vendored from hegeltest-c $V (MIT, see inst/HEGEL_LICENSE). Do not edit; run tools/update-hegel.sh. */"
  cat "$SRC/include/hegel.h"; } > ../hegel.h
echo "Pinned hegeltest-c $V. Now check: git diff src/hegel.h"
