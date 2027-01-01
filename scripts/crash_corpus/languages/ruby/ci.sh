#!/usr/bin/env bash
# ci.sh CORPUS RESULTS: the crash corpus in Ruby (see ../README.md)
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
python bindings/vendor.py ruby/ext/bartmachine/engine
(cd ruby && bundle install && bundle exec rake compile)
python "$here/../drive.py" "$1" "$2" -- ruby -I ruby/lib "$here/run.rb"
