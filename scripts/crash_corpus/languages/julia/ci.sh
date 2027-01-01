#!/usr/bin/env bash
# ci.sh CORPUS RESULTS: the crash corpus in Julia (see ../README.md)
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
julia julia/dev/build.jl    # copies the engine and compiles it
project=$(mktemp -d)
julia --project="$project" -e 'using Pkg; Pkg.develop([PackageSpec(path = "julia/dev/bartmachine_jll"), PackageSpec(path = "julia")]); Pkg.add("DataFrames")'
python3 "$here/../drive.py" "$1" "$2" -- julia --project="$project" "$here/run.jl"
