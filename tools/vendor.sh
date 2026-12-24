#!/bin/sh
# Bundle the Rust crates so the source package builds offline (needed for CRAN).
set -e
cd "$(dirname "$0")/../src/rust"
rm -rf vendor vendor.tar.xz
cargo vendor --locked vendor >/dev/null
XZ_OPT=-9e tar cJf vendor.tar.xz vendor
rm -rf vendor
ls -lh vendor.tar.xz
