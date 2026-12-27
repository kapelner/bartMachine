#!/bin/sh
# The folder that Stata's `net install` reads: stata.toc, bartmachine.pkg and every file that it names, from stata/ and a folder of plugins.
#
#   scripts/place_stata_package.sh PLUGINS OUT [--only NAME]
#
#   PLUGINS   holds bartmachine_<platform>.plugin, as scripts/build_stata_plugin.sh names them
#   --only    linux64, win64, macarm64 or macintel64: the plugin of this platform alone, to try the package on one computer
set -eu
[ $# -ge 2 ] || { sed -n '2,7p' "$0"; exit 2; }
plugins=$1 out=$2 only=${4:-}
stata=$(cd "$(dirname "$0")/.." && pwd)/stata
mkdir -p "$out"
[ -z "$(ls -A "$out")" ] || { echo "$out is not empty" >&2; exit 1; }
cp "$stata/stata.toc" "$stata/bartmachine.pkg" "$out/"
for f in $(awk '$1 == "f" || $1 == "F" { print $2 }' "$stata/bartmachine.pkg"); do cp "$stata/$f" "$out/"; done
for f in $(awk '$1 == "g" { print $3 }' "$stata/bartmachine.pkg" | sort -u); do
  if [ -z "$only" ] || [ "$f" = "bartmachine_$only.plugin" ]; then cp "$plugins/$f" "$out/"; fi
done
# the licenses of bartmachine and of what is compiled into the plugin must go with it. As a help file, because `net install` leaves other texts out:
# braces written the way of SMCL, lines of at most 78 characters, and none that starts with a dot, which Stata's translate takes for a command
{ printf '{smcl}\n'
  sed -e 's/[{]/\x01/g; s/[}]/{c )-}/g; s/\x01/{c -(}/g' "$stata/../bindings/LICENSES" | fold -s -w 78 | sed 's/^[.]/ ./'; } > "$out/bartmachine_licenses.sthlp"
awk '/^f / && !d { print "d License: MIT; that and those of the code of others in the plugin: help bartmachine_licenses\nd"; d = 1 }
     /^g / && !f { print "f bartmachine_licenses.sthlp"; f = 1 } { print }' "$stata/bartmachine.pkg" > "$out/bartmachine.pkg"
grep -q '^f bartmachine_licenses.sthlp$' "$out/bartmachine.pkg"
# Stata's net install takes at most 100 files, the lines f and the plugin of the computer; it refuses more with r(640) (stata/tests/test_static.py)
files=$(($(grep -c '^[fF] ' "$out/bartmachine.pkg") + 1))
[ "$files" -le 100 ] || { echo "the package installs $files files, and Stata's net install takes at most 100" >&2; exit 1; }
echo "$out: $(ls "$out" | wc -l) files, $(ls "$out" | grep -c '\.plugin$') plugin(s)"
