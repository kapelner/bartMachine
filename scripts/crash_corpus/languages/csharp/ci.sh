#!/usr/bin/env bash
# ci.sh CORPUS RESULTS: the crash corpus in C# (see ../README.md)
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
python bindings/vendor.py csharp/engine
bash csharp/build_native.sh
dotnet build "$here/Runner.csproj" -c Release --artifacts-path csharp/artifacts/crash_corpus --nologo
python "$here/../drive.py" "$1" "$2" -- dotnet csharp/artifacts/crash_corpus/bin/Runner/release/Runner.dll
