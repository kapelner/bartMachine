#!/usr/bin/env bash
# scripts/dev/test_lang.sh LANG|all: the tests of one language's package (or of all 13), as .github/workflows/languages.yml runs them, from a
# copy of the checkout: the language's folder, bindings/, the engine's sources and the reference checks go to a new directory, the engine is
# copied into the package there (bindings/vendor.py), and the package is built and tested there, so nothing is written into the working tree.
# Compiles and test runs hold a compute slot. Ends with one line per language and a last one
#   RESULT test-lang ok|fail <language>=ok|fail|skip ...
# A language whose toolchain is missing is skipped, not failed. Called by scripts/dev/run test-lang.
#
#   LANG   python julia javascript matlab java csharp ruby rust go php swift erlang stata, or all
#   BARTMACHINE_USE_MATLAB=1   test matlab/ with MATLAB instead of Octave
#   KEEP=1                     keep the work directory (its path is printed)
{  # the whole script is one block, so bash reads all of it before running: editing the file during a run cannot change that run
set -uo pipefail
root="$(cd "$(dirname "$0")/../.." && pwd)"
slot="$root/scripts/dev/compute_slot.sh"
export PATH="$HOME/.juliaup/bin:$HOME/.local/bin:$HOME/.cargo/bin:$PATH"
# uv's cache, where the default one cannot be written (as in a sandbox)
if [ -z "${UV_CACHE_DIR:-}" ] && ! { mkdir -p "$HOME/.cache/uv" && [ -w "$HOME/.cache/uv" ]; } 2>/dev/null; then export UV_CACHE_DIR="${TMPDIR:-/tmp}/uv-cache"; fi
# Cargo's home, likewise (crates are then downloaded again into it)
if [ -z "${CARGO_HOME:-}" ] && ! [ -w "$HOME/.cargo" ]; then export CARGO_HOME="${TMPDIR:-/tmp}/cargo-home"; fi
# Julia's depot, likewise: a writable one in front of ~/.julia, whose packages and registry are then used offline
if [ -z "${JULIA_DEPOT_PATH:-}" ] && ! [ -w "$HOME/.julia" ]; then
  export JULIA_DEPOT_PATH="${TMPDIR:-/tmp}/julia-depot:$HOME/.julia:" JULIA_PKG_OFFLINE=true
fi
ALL=(python julia javascript matlab java csharp ruby rust go php swift erlang stata)
REF=bindings/reference/regression

have() { command -v "$1" > /dev/null 2>&1; }

# recipes W LANG EXT DIR COMMAND...: runs the recipes of skills/bartmachine/references/recipes_LANG.md, if there are any, as one program
# (scripts/dev/extract_recipes.py) written into W/DIR and run there with COMMAND PROGRAM
recipes() {
  local w=$1 lang=$2 ext=$3 dir=$1/$4; shift 4
  local md="$w/skills/bartmachine/references/recipes_$lang.md" program="$dir/recipes_$lang.$ext"
  [ -f "$md" ] || return 0
  python3 "$w/scripts/dev/extract_recipes.py" "$lang" "$md" "$program" || return 1
  (cd "$dir" && "$slot" "$@" "$program") > "$w/recipes_$lang.log" 2>&1 || { tail -30 "$w/recipes_$lang.log"; echo "recipes_$lang.md failed"; return 1; }
  echo "recipes_$lang.md ok"
}

# copy LANG...: the files git knows (or would add) of these folders, without build products, into a new work directory
copy() {
  local w; w="$(mktemp -d "${TMPDIR:-/tmp}/test-lang-XXXXXX")"
  (cd "$root" && git ls-files -co --exclude-standard -- "$@" bindings bartMachine/DESCRIPTION scripts/install_all_language_packages_checks \
     skills scripts/vignette/vignette_source.py scripts/dev/extract_recipes.py LICENSE \
     'bartMachine/src/bart_*' | tar -cf - -T -) | tar -C "$w" -xf -
  echo "$w"
}

python_() {
  have uv || { echo "no uv"; return 77; }
  local w=$1 env=$1/venv
  uv venv -q "$env" --python /usr/bin/python3 || return 1
  python3 "$w/bindings/vendor.py" "$w/python/engine" | tail -1 || return 1
  "$slot" uv pip install -q --python "$env/bin/python" "$w/python" pytest pandas scikit-learn matplotlib || return 1
  "$env/bin/python" "$w/scripts/install_all_language_packages_checks/check.py" "$w/$REF" || return 1
  (cd "$w" && "$slot" "$env/bin/python" -m pytest -q python/tests) || return 1
  recipes "$w" python py . "$env/bin/python"
}
stata_() {  # the plugin against a stand-in for Stata, as on CI (and in Stata where there is one); the Python package is what it is compared with
  have uv && have cmake || { echo "no uv or cmake"; return 77; }
  local w=$1 env=$1/venv
  uv venv -q "$env" --python /usr/bin/python3 || return 1
  python3 "$w/bindings/vendor.py" "$w/python/engine" | tail -1 || return 1
  "$slot" uv pip install -q --python "$env/bin/python" "$w/python" pytest pandas scipy || return 1
  cp "$root"/stata/plugin/stplugin.[ch] "$w/stata/plugin/" 2> /dev/null || true   # git-ignored; CMake downloads them where they are missing
  "$slot" sh -c "cmake -S '$w/stata/plugin' -B '$w/build/stata' -DBART_ENGINE='$w/python/engine' && cmake --build '$w/build/stata' --target plugin" > "$w/plugin.log" 2>&1 ||
    { tail -30 "$w/plugin.log"; return 1; }
  (cd "$w" && "$slot" "$env/bin/python" -m pytest -q stata/tests)
}
julia_() {
  have julia || { echo "no julia"; return 77; }
  local w=$1
  (cd "$w" && "$slot" julia julia/dev/build.jl) || return 1
  (cd "$w" && julia --project=julia -e 'using Pkg; Pkg.instantiate()') || return 1
  (cd "$w" && "$slot" julia --project=julia -e 'using Pkg; Pkg.test(; julia_args = ["-t2"])') || return 1
  recipes "$w" julia jl . julia --project=julia
}
javascript_() {
  have npm || { echo "no npm"; return 77; }
  local w=$1
  python3 "$w/bindings/vendor.py" "$w/javascript/engine" | tail -1 || return 1
  (cd "$w/javascript" && "$slot" npm install --no-audit --no-fund) || return 1
  (cd "$w/javascript" && "$slot" node --test test/node.test.js) || return 1
  recipes "$w" javascript mjs javascript node   # inside the package, so that the program imports "bartmachine" by its name
}
matlab_() {
  local w=$1
  python3 "$w/bindings/vendor.py" "$w/matlab/engine" | tail -1 || return 1
  if [ "${BARTMACHINE_USE_MATLAB:-0}" = 1 ]; then
    have matlab || { echo "no matlab"; return 77; }
    (cd "$w/matlab" && "$slot" matlab -batch "make") || return 1
    (cd "$w/matlab/tests" && "$slot" matlab -batch "addpath(fileparts(pwd)); runTests") || return 1   # first on the path, before a toolbox that is saved there
    recipes "$w" matlab m matlab sh -c 'matlab -batch "run(\"$0\")"'
  else
    have octave || { echo "no octave"; return 77; }
    # --norc: ~/.octaverc may put another checkout's matlab/ on the path (savepath does), whose functions would be tested instead of these
    (cd "$w/matlab" && "$slot" octave --norc --no-gui --no-window-system --eval "make") || return 1
    (cd "$w/matlab/tests" && "$slot" octave --norc --no-gui --no-window-system --eval "runTests") || return 1
    recipes "$w" matlab m matlab octave --norc --no-gui --no-window-system
  fi
}
java_() {
  have mvn || { echo "no mvn"; return 77; }
  local w=$1 jdk
  jdk=$(ls -d /usr/lib/jvm/java-2[2-9]-openjdk-* /usr/lib/jvm/java-[3-9][0-9]-openjdk-* 2>/dev/null | sort -V | tail -1)
  [ -n "$jdk" ] || { echo "no JDK 22 or later in /usr/lib/jvm"; return 77; }
  export JAVA_HOME=$jdk MAVEN_OPTS="--sun-misc-unsafe-memory-access=allow"
  python3 "$w/bindings/vendor.py" "$w/java/engine" | tail -1 || return 1
  "$slot" bash "$w/java/build_native.sh" || return 1
  (cd "$w/java" && "$slot" mvn -B -q -ntp test) || return 1
  recipes "$w" java java java "$jdk/bin/java" -ea --enable-native-access=ALL-UNNAMED -cp target/classes
}
csharp_() {
  have dotnet || { echo "no dotnet"; return 77; }
  local w=$1
  export DOTNET_NOLOGO=1
  python3 "$w/bindings/vendor.py" "$w/csharp/engine" | tail -1 || return 1
  "$slot" bash "$w/csharp/build_native.sh" || return 1
  (cd "$w" && "$slot" dotnet test csharp/tests/BartMachine.Tests -c Release --nologo) || return 1
  recipes "$w" csharp cs csharp/docs/GuideRunner dotnet run -c Release --   # the project compiles the program, which lies beside it
}
ruby_() {
  have bundle || { echo "no bundle"; return 77; }
  local w=$1
  python3 "$w/bindings/vendor.py" "$w/ruby/ext/bartmachine/engine" | tail -1 || return 1
  (cd "$w/ruby" && bundle install --quiet) || return 1
  (cd "$w/ruby" && "$slot" bundle exec rake compile) || return 1
  (cd "$w/ruby" && "$slot" bundle exec rake test) || return 1
  recipes "$w" ruby rb ruby bundle exec ruby -Ilib
}
rust_() {
  have cargo || { echo "no cargo"; return 77; }
  local w=$1
  python3 "$w/bindings/vendor.py" "$w/rust/bartmachine-sys/engine" | tail -1 || return 1
  (cd "$w/rust" && "$slot" cargo test -q --all-features --no-fail-fast) || return 1
  recipes "$w" rust rs rust/bartmachine/examples sh -c 'cargo run -q --all-features --example "$(basename "$0" .rs)"'
}
go_() {
  have go || { echo "no go"; return 77; }
  local w=$1
  python3 "$w/go/vendor_engine.py" | tail -1 || return 1
  (cd "$w/go" && "$slot" go test -count=1 .) || return 1
  mkdir -p "$w/go/recipes" && recipes "$w" go go go/recipes go run
}
php_() {
  have composer || { echo "no composer"; return 77; }
  local w=$1
  python3 "$w/bindings/vendor.py" "$w/php/engine" | tail -1 || return 1
  (cd "$w/php" && composer install --no-interaction --no-progress --quiet) || return 1
  (cd "$w/php" && "$slot" bash bin/bartmachine-build) || return 1
  (cd "$w/php" && "$slot" php vendor/bin/phpunit) || return 1
  recipes "$w" php php php php -d ffi.enable=1
}
swift_() {
  have swift || { echo "no swift"; return 77; }
  local w=$1
  python3 "$w/bindings/vendor.py" "$w/swift/Sources/CBartEngine" | tail -1 || return 1
  (cd "$w/swift" && "$slot" swift test) || return 1
  mkdir -p "$w/recipes/Sources/Recipes"   # a package that uses this one; its only source file is the program
  printf '%s\n' '// swift-tools-version: 5.9' 'import PackageDescription' \
    'let package = Package(name: "Recipes", platforms: [.macOS(.v12)], dependencies: [.package(name: "BartMachine", path: "../swift")],' \
    '    targets: [.executableTarget(name: "Recipes", dependencies: [.product(name: "BartMachine", package: "BartMachine")])])' > "$w/recipes/Package.swift"
  recipes "$w" swift swift recipes/Sources/Recipes swift run --package-path "$w/recipes" Recipes
}
erlang_() {
  have rebar3 || { echo "no rebar3"; return 77; }
  local w=$1
  python3 "$w/bindings/vendor.py" "$w/erlang/c_src/engine" | tail -1 || return 1
  (cd "$w/erlang" && "$slot" rebar3 compile) || return 1
  (cd "$w/erlang" && "$slot" rebar3 eunit) || return 1
  recipes "$w" erlang exprs erlang erl -noshell -pa _build/default/lib/bartmachine/ebin -eval \
    'case file:eval(hd(init:get_plain_arguments())) of ok -> halt(0); Error -> io:format("~p~n", [Error]), halt(1) end.' -extra
}

[ $# -ge 1 ] || { sed -n '2,13p' "$0"; exit 2; }
langs=("$@"); [ "$1" = all ] && langs=("${ALL[@]}")
summary=""; failed=0
for lang in "${langs[@]}"; do
  case " ${ALL[*]} " in *" $lang "*) ;; *) echo "unknown language: $lang (one of: ${ALL[*]}, all)" >&2; exit 2 ;; esac
  echo "=================== $lang ==================="
  folders=("$lang"); [ "$lang" = stata ] && folders=(stata python)
  w="$(copy "${folders[@]}")"
  "${lang}_" "$w"; rc=$?
  case $rc in 0) status=ok ;; 77) status=skip ;; *) status=fail; failed=1 ;; esac
  echo "LANG $lang $status $w"
  summary="$summary $lang=$status"
  if [ "${KEEP:-0}" = 1 ] || [ "$status" = fail ]; then echo "work directory kept: $w"; else rm -rf "$w"; fi
done
if [ $failed = 0 ]; then echo "RESULT test-lang ok$summary"; else echo "RESULT test-lang fail$summary"; exit 1; fi
}
