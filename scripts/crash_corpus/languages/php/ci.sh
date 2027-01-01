#!/usr/bin/env bash
# ci.sh CORPUS RESULTS: the crash corpus in PHP (see ../README.md)
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
python bindings/vendor.py php/engine
(cd php && composer install --no-dev --no-interaction --no-progress && bash bin/bartmachine-build)
python "$here/../drive.py" "$1" "$2" -- php -d ffi.enable=1 -d memory_limit=-1 "$here/run.php"
