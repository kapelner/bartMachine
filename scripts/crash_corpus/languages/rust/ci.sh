#!/usr/bin/env bash
# ci.sh CORPUS RESULTS: the crash corpus in Rust (see ../README.md)
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
python bindings/vendor.py rust/bartmachine-sys/engine
export CARGO_TARGET_DIR="${CARGO_TARGET_DIR:-$PWD/rust/target}"
cargo build --release --manifest-path "$here/Cargo.toml"
python "$here/../drive.py" "$1" "$2" -- "$CARGO_TARGET_DIR/release/crash-corpus"
