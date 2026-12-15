#!/usr/bin/env bash
# Fails if bartMachine/inst/java/bart_java.jar was not rebuilt (`ant`) after a change to bartMachine/java/.
# Compiles the sources and compares every class file against the committed jar. GpuForestPredictor*
# classes are skipped: they are compiled only where TornadoVM is installed, which CI is not.
set -euo pipefail
cd "$(dirname "$0")/../.."

work=$(mktemp -d)
trap 'rm -rf "$work" class_files' EXIT

ant -q compile
unzip -q bartMachine/inst/java/bart_java.jar -d "$work/jar"

list() { (cd "$1" && find . -name '*.class' ! -name 'GpuForestPredictor*' | sort); }
list class_files > "$work/built.txt"
list "$work/jar" > "$work/committed.txt"

status=0
if ! diff -u "$work/committed.txt" "$work/built.txt"; then
  echo "::error::The set of classes in bart_java.jar differs from the Java sources (lines above: - committed, + built)."
  status=1
fi
while read -r f; do
  if [ -f "$work/jar/$f" ] && ! cmp -s "class_files/$f" "$work/jar/$f"; then
    echo "::error::$f in bart_java.jar is stale."
    status=1
  fi
done < "$work/built.txt"

if [ "$status" -ne 0 ]; then
  echo "Rebuild the jar with 'ant' from the repository root and commit bartMachine/inst/java/bart_java.jar."
else
  echo "bart_java.jar matches the Java sources."
fi
exit "$status"
