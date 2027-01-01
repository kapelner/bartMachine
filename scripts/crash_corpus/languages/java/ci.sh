#!/usr/bin/env bash
# ci.sh CORPUS RESULTS: the crash corpus in Java (see ../README.md)
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
python bindings/vendor.py java/engine
bash java/build_native.sh
(cd java && mvn -B -ntp -Dmaven.test.skip=true compile)
python "$here/../drive.py" "$1" "$2" -- java --enable-native-access=ALL-UNNAMED -cp java/target/classes "$here/Run.java"
