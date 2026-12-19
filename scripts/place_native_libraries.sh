#!/bin/sh
# Copies the five libraries that .github/workflows/native-libraries.yml makes (FROM/<platform>/<library>, the layout of java/native/) to where
# a package takes them, and fails if one is missing:
#
#   scripts/place_native_libraries.sh FROM java|csharp|php DEST
#
#   java    DEST/<platform>/<library>           DEST = java/native        (the files that `mvn -Prelease` requires)
#   csharp  DEST/<rid>/native/<library>         DEST = csharp/runtimes    (the files that `dotnet pack -p:AllPlatforms=true` requires)
#   php     DEST/<os>-<arch>/<library>          DEST = <split repository>/lib  (macOS is "darwin" there, as php/src/Library.php reads it)
set -eu
[ $# -eq 3 ] || { sed -n '2,10p' "$0"; exit 2; }
from=$1 layout=$2 dest=$3
for entry in linux-x86_64:libbart.so:linux-x64:linux-x86_64 linux-aarch64:libbart.so:linux-arm64:linux-aarch64 \
             macos-aarch64:libbart.dylib:osx-arm64:darwin-aarch64 macos-x86_64:libbart.dylib:osx-x64:darwin-x86_64 \
             windows-x86_64:bart.dll:win-x64:windows-x86_64; do
  IFS=: read -r platform file rid php <<EOF
$entry
EOF
  [ -f "$from/$platform/$file" ] || { echo "$from/$platform/$file is missing" >&2; exit 1; }
  case $layout in
    java) to=$dest/$platform ;;
    csharp) to=$dest/$rid/native ;;
    php) to=$dest/$php ;;
    *) echo "unknown layout $layout" >&2; exit 2 ;;
  esac
  mkdir -p "$to"
  cp "$from/$platform/$file" "$to/$file"
  echo "$to/$file"
done
