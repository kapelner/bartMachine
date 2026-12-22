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
# the plugin holds the glyphs of DejaVu Sans, whose license must go with it. As a help file, because `net install` leaves other texts out
{ printf '{smcl}\nThe plots of bartmachine draw text with glyphs of the font DejaVu Sans, which is under this license:\n\n'
  cat "$stata/../bindings/plot/LICENSE_DEJAVU"; } > "$out/bartmachine_font_license.sthlp"
awk '/^g / && !done { print "f bartmachine_font_license.sthlp"; done = 1 } { print }' "$stata/bartmachine.pkg" > "$out/bartmachine.pkg"
grep -q '^f bartmachine_font_license.sthlp$' "$out/bartmachine.pkg"
echo "$out: $(ls "$out" | wc -l) files, $(ls "$out" | grep -c '\.plugin$') plugin(s)"
