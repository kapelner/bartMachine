#!/usr/bin/env bash
# scripts/dev/run_recipes.sh LANG: runs the recipes of the Agent Skill of one of the 13 languages other than R, skills/bartmachine/references/recipes_LANG.md, with the
# package of LANG/ of this checkout, which must be built there already. All code blocks become one program (extract_recipes.py), which says after each that it
# is done. Fails if the file is missing or has no code, if the program fails, and if not every block said that it is done. Ends with a line
#   RECIPES LANG ok|fail <blocks that ran> of <blocks> blocks
# which also goes into the summary of a run on GitHub. .github/workflows/languages.yml calls it after the tests of a language, and test_lang.sh in its copy of the
# checkout (that holds a compute slot; this script does not).
#
#   run_recipes.sh extract LANG     only writes the program, and prints its path: for MATLAB on GitHub, which an action starts
#   run_recipes.sh check LANG LOG   only judges the output of a program that ran elsewhere
#   PYTHON                      the Python with the package (python, stata); default python3
#   BARTMACHINE_USE_MATLAB=1    run matlab with MATLAB instead of Octave
set -uo pipefail
root="$(cd "$(dirname "$0")/../.." && pwd)"
mode=run
case "${1:-}" in extract | check) mode=$1; shift ;; esac
[ $# -ge 1 ] || { sed -n '2,15p' "$0" >&2; exit 2; }
lang=$1
work="$(mktemp -d "${TMPDIR:-/tmp}/recipes-XXXXXX")"
trap 'rm -rf "$work"' EXIT
python="${PYTHON:-python3}"
file="$root/skills/bartmachine/references/recipes_$lang.md"

# the folder, in the checkout, where the program runs, its extension, and the command, which gets the program as its last argument
case $lang in
  python) dir=. ext=py; export MPLBACKEND=Agg; cmd=("$python") ;;
  julia) dir=. ext=jl cmd=(julia --project=julia) ;;
  javascript) dir=javascript ext=mjs cmd=(node) ;;   # inside the package, so that the program imports "bartmachine" by its name
  # --norc: ~/.octaverc may put another checkout's matlab/ on the path, whose functions would run instead. gnuplot: the only toolkit without a window system
  matlab) dir=matlab ext=m
    if [ "${BARTMACHINE_USE_MATLAB:-0}" = 1 ]; then cmd=(sh -c 'matlab -batch "run(\"$0\")"')
    else cmd=(octave --norc --no-gui --no-window-system); fi ;;
  java) dir=java ext=java cmd=("${JAVA_HOME:+$JAVA_HOME/bin/}java" -ea --enable-native-access=ALL-UNNAMED -cp target/classes) ;;
  csharp) dir=csharp/docs/GuideRunner ext=cs cmd=(dotnet run -c Release --) ;;   # the project compiles the program, which lies beside it
  ruby) dir=ruby ext=rb cmd=(bundle exec ruby -Ilib) ;;
  rust) dir=rust/bartmachine/examples ext=rs cmd=(sh -c 'cargo run -q --all-features --example "$(basename "$0" .rs)"') ;;
  go) dir=go/recipes ext=go cmd=(go run) ;;
  php) dir=php ext=php cmd=(php -d ffi.enable=1) ;;
  # -c release: with the engine compiled for debugging the recipes took 11 minutes on GitHub
  swift) dir=build/recipes-swift/Sources/Recipes ext=swift cmd=(sh -c "swift run -c release --package-path '$root/build/recipes-swift' Recipes") ;;
  erlang) dir=erlang ext=exprs
    cmd=(erl -noshell -pa _build/default/lib/bartmachine/ebin -eval
         'case file:eval(hd(init:get_plain_arguments())) of ok -> halt(0); Error -> io:format("~p~n", [Error]), halt(1) end.' -extra) ;;
  stata) dir=build/recipes-stata ext=do cmd=("$python" "$root/stata/tests/recipes_run.py") ;;   # the ado files and the plugin, with a stand-in for Stata
  *) echo "unknown language: $lang" >&2; exit 2 ;;
esac

result() {   # result ok|fail RAN BLOCKS
  echo "RECIPES $lang $1 $2 of $3 blocks"
  [ -z "${GITHUB_STEP_SUMMARY:-}" ] || echo "recipes_$lang.md: $1, $2 of $3 blocks ran" >> "$GITHUB_STEP_SUMMARY"
  [ "$1" = ok ]
}
judge() {   # judge LOG STATUS
  local ran
  ran=$(grep -c '^RECIPE BLOCK [0-9]* DONE' "$1")
  if [ "$2" = 0 ] && [ "$ran" = "$blocks" ]; then result ok "$ran" "$blocks"
  else
    [ "$2" = 0 ] || echo "the program of recipes_$lang.md failed (exit code $2)"
    result fail "$ran" "$blocks"
  fi
}

program="$root/$dir/recipes_$lang.$ext"
if [ "$mode" = check ]; then program="$work/program"; else mkdir -p "$root/$dir"; fi
"$python" "$root/scripts/dev/extract_recipes.py" "$lang" "$file" "$program" > "$work/extracted" || { cat "$work/extracted"; result fail 0 "an unknown number of"; exit 1; }
blocks=$(sed -n 's/^blocks //p' "$work/extracted")
case $mode in
  extract) echo "$program"; exit 0 ;;
  check) judge "$2" 0; exit ;;
esac
trap 'rm -rf "$work" "$program"' EXIT
if [ "$lang" = swift ]; then   # a package that uses this one, whose only source file is the program
  printf '%s\n' '// swift-tools-version: 5.9' 'import PackageDescription' \
    'let package = Package(name: "Recipes", platforms: [.macOS(.v12)], dependencies: [.package(name: "BartMachine", path: "../../swift")],' \
    '    targets: [.executableTarget(name: "Recipes", dependencies: [.product(name: "BartMachine", package: "BartMachine")])])' > "$root/build/recipes-swift/Package.swift"
fi
start=$SECONDS
(cd "$root/$dir" && "${cmd[@]}" "$program") 2>&1 | tee "$work/log"
status=${PIPESTATUS[0]}
echo "the recipes took $((SECONDS - start)) seconds"
judge "$work/log" "$status"
