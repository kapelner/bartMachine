#!/usr/bin/env bash
# scripts/dev/vignettes.sh LANG...|all: each language's vignette run end to end, as the jobs of .github/workflows/language-vignettes.yml run
# them: the package is built against the engine of the working tree, every block of the vignette runs, from the first to the last, and every
# number it shows is compared with R's (bindings/vignette/r_outputs.txt). From a copy of the checkout (the language's folder, bindings/, the
# engine's sources), so nothing is written into the working tree; compiles and runs hold a compute slot, on 4 threads (R's vignette ran on 4
# cores, and the summaries say so). Ends with one line per language and a last one
#   RESULT vignettes ok|fail <language>=ok|fail|skip ...
# A language whose toolchain is missing is skipped, not failed. Also checks first that the generated vignettes equal their one source
# (scripts/vignette/vignette_source.py check). Called by scripts/dev/run vignettes.
#
#   LANG   python javascript matlab java ruby csharp rust go php stata erlang swift, or all (the languages of language-vignettes.yml; R's vignette
#          is checked by scripts/dev/run check, Julia's manual by .github/workflows/julia-docs.yml)
#   BARTMACHINE_USE_MATLAB=1   run MATLAB's vignette (it needs MATLAB and its licence; skipped otherwise)
#   KEEP=1                     keep the work directory (its path is printed), e.g. to see the vignette as it was run
# Go, Rust and Erlang: when the outputs shown in the vignette are not those its code prints (after a change of the engine), the first run writes
# them into the copy and a second run must pass, as on CI; the line of the language then says "outputs refreshed": the committed vignette's
# outputs are stale (the next CI run, or the language's own tool, refreshes them).
# All in one block, so that bash reads the whole file before running it: an edit while it runs cannot change what runs.
{
set -uo pipefail
root="$(cd "$(dirname "$0")/../.." && pwd)"
slot="$root/scripts/dev/compute_slot.sh"
export PATH="$HOME/.local/bin:$HOME/.cargo/bin:$PATH"
# caches that a sandbox cannot write, as in test_lang.sh
if [ -z "${UV_CACHE_DIR:-}" ] && ! { mkdir -p "$HOME/.cache/uv" && [ -w "$HOME/.cache/uv" ]; } 2>/dev/null; then export UV_CACHE_DIR="${TMPDIR:-/tmp}/uv-cache"; fi
if [ -z "${CARGO_HOME:-}" ] && ! [ -w "$HOME/.cargo" ]; then export CARGO_HOME="${TMPDIR:-/tmp}/cargo-home"; fi
# Bundler's gems, likewise (where the gem directory cannot be written)
if [ -z "${BUNDLE_PATH:-}" ] && ! [ -w "$(gem env gemdir 2>/dev/null || echo /nonexistent)" ]; then
  export BUNDLE_PATH="${TMPDIR:-/tmp}/bundle" BUNDLE_USER_HOME="${TMPDIR:-/tmp}/bundle-home"
fi
# Go's caches, likewise
if [ -z "${GOCACHE:-}" ] && ! { mkdir -p "$HOME/.cache/go-build" && [ -w "$HOME/.cache/go-build" ]; } 2>/dev/null; then export GOCACHE="${TMPDIR:-/tmp}/go-build"; fi
if [ -z "${GOMODCACHE:-}" ] && ! { mkdir -p "$HOME/go/pkg/mod" && [ -w "$HOME/go/pkg/mod" ]; } 2>/dev/null; then export GOMODCACHE="${TMPDIR:-/tmp}/go-mod"; fi
# npm takes a proxy from its own settings, not from https_proxy: pass it on where one is set (as in a sandbox)
proxy="${HTTPS_PROXY:-${https_proxy:-}}"
if [ -n "$proxy" ]; then export npm_config_https_proxy="$proxy" npm_config_proxy="${HTTP_PROXY:-${http_proxy:-$proxy}}"; fi
export BARTMACHINE_THREADS=4 OMP_NUM_THREADS=4 MPLBACKEND=Agg CI=true DOTNET_NOLOGO=1 CGO_ENABLED=1
ALL=(python javascript matlab java ruby csharp rust go php stata erlang swift)

have() { command -v "$1" > /dev/null 2>&1; }
run() { "$slot" --threads 4 "$@"; }   # a compute slot, 4 threads

# copy FOLDER...: the files git knows (or would add) of these folders, with what every vignette needs, into a new work directory
copy() {
  local w; w="$(mktemp -d "${TMPDIR:-/tmp}/vignettes-XXXXXX")"
  (cd "$root" && git ls-files -co --exclude-standard -- "$@" bindings bartMachine/DESCRIPTION LICENSE 'bartMachine/src/bart_*' \
     scripts/vignette scripts/install_all_language_packages_checks cmake | tar -cf - -T -) | tar -C "$w" -xf -
  # the data that the vignettes download (Pima.te, lung; bindings/vignette/README.md), once, where they look first: the working tree's copy,
  # else curl (which takes the proxy that some languages' own downloads ignore); each vignette checks their SHA-256 itself
  local d="$w/bindings/vignette/data/downloaded" f url
  mkdir -p "$d"
  for f in Pima.te.csv lung.csv; do
    if [ -s "$root/bindings/vignette/data/downloaded/$f" ]; then cp "$root/bindings/vignette/data/downloaded/$f" "$d/"; continue; fi
    url="https://vincentarelbundock.github.io/Rdatasets/csv/MASS/Pima.te.csv"; [ $f = lung.csv ] && url="https://vincentarelbundock.github.io/Rdatasets/csv/survival/cancer.csv"
    curl -fsSL -o "$d/$f" "$url" >&2 || rm -f "$d/$f"
  done
  echo "$w"
}

# venv W: a Python environment in W with the package built from W/python and what the Python and Stata vignettes use
venv() {
  local w=$1
  have uv || { echo "no uv"; return 77; }
  uv venv -q "$w/venv" --python /usr/bin/python3 || return 1
  python3 "$w/bindings/vendor.py" "$w/python/engine" | tail -1 || return 1
  run uv pip install -q --python "$w/venv/bin/python" "$w/python" pandas matplotlib scipy nbconvert ipykernel || return 1
}

# twice W DIR TOOL TEST...: Go, Rust and Erlang: run TEST with VIGNETTE_OUTPUTS; if it fails, put the outputs it wrote into the vignette with
# "python3 TOOL outputs" and run it again, which must pass
twice() {
  local w=$1 dir=$2 tool=$3; shift 3
  (cd "$dir" && VIGNETTE_OUTPUTS="$w/vignette_outputs.txt" run "$@") && return 0
  [ -s "$w/vignette_outputs.txt" ] || return 1
  echo "the outputs shown in the vignette differ from what its code prints: refreshing them in the copy and running again"
  (cd "$dir" && python3 "$tool" outputs "$w/vignette_outputs.txt") || return 1
  (cd "$dir" && run "$@") || return 1
  echo "outputs refreshed" > "$w/refreshed"
}

python_() {
  local w=$1 j=$1/jupyter; venv "$w" || return $?
  mkdir -p "$j"
  (cd "$w" && JUPYTER_CONFIG_DIR=$j/config JUPYTER_DATA_DIR=$j/data JUPYTER_RUNTIME_DIR=$j/runtime IPYTHONDIR=$j/ipython MPLCONFIGDIR=$j/mpl \
     PATH="$w/venv/bin:$PATH" run "$w/venv/bin/python" python/docs/check_vignette.py)
}
javascript_() {
  have npm || { echo "no npm"; return 77; }
  local w=$1
  python3 "$w/bindings/vendor.py" "$w/javascript/engine" | tail -1 || return 1
  (cd "$w/javascript" && run npm install --no-audit --no-fund) || return 1
  (cd "$w/javascript" && run python3 scripts/check_vignette.py)
}
matlab_() {
  [ "${BARTMACHINE_USE_MATLAB:-0}" = 1 ] || { echo "MATLAB's vignette needs MATLAB: BARTMACHINE_USE_MATLAB=1"; return 77; }
  have matlab || { echo "no matlab"; return 77; }
  local w=$1
  python3 "$w/bindings/vendor.py" "$w/matlab/engine" | tail -1 || return 1
  (cd "$w" && python3 matlab/doc/make_vignette.py) || return 1
  (cd "$w" && run matlab -batch "cd('matlab'); make") || return 1
  (cd "$w" && BARTMACHINE_VIGNETTE_NUMBERS="$w/matlab_vignette_numbers.json" run matlab -batch \
     "cd(fullfile('matlab', 'doc')); set(0, 'DefaultFigureVisible', 'off'); addpath(fileparts(pwd)); publish('Vignette.m', 'outputDir', fullfile(fileparts(pwd), 'html'), 'format', 'html');") || return 1
  (cd "$w" && python3 matlab/doc/check_vignette.py --numbers "$w/matlab_vignette_numbers.json")
}
java_() {
  have mvn || { echo "no mvn"; return 77; }
  local w=$1 jdk
  jdk=$(ls -d /usr/lib/jvm/java-2[2-9]-openjdk-* /usr/lib/jvm/java-[3-9][0-9]-openjdk-* 2>/dev/null | sort -V | tail -1)
  [ -n "$jdk" ] || { echo "no JDK 22 or later in /usr/lib/jvm"; return 77; }
  export JAVA_HOME=$jdk MAVEN_OPTS="--sun-misc-unsafe-memory-access=allow"
  python3 "$w/bindings/vendor.py" "$w/java/engine" | tail -1 || return 1
  run bash "$w/java/build_native.sh" || return 1
  (cd "$w/java" && run mvn -B -q -ntp -DskipTests compile) || return 1
  (cd "$w" && run python3 java/docs/run_vignette.py)
}
ruby_() {
  have bundle || { echo "no bundle"; return 77; }
  local w=$1
  python3 "$w/bindings/vendor.py" "$w/ruby/ext/bartmachine/engine" | tail -1 || return 1
  (cd "$w/ruby" && bundle install --quiet) || return 1
  (cd "$w/ruby" && run bundle exec rake compile) || return 1
  (cd "$w/ruby" && run python3 guide/check_vignette.py)
}
csharp_() {
  have dotnet || { echo "no dotnet"; return 77; }
  local w=$1
  python3 "$w/bindings/vendor.py" "$w/csharp/engine" | tail -1 || return 1
  run bash "$w/csharp/build_native.sh" || return 1
  (cd "$w" && run python3 csharp/docs/run_vignette.py)
}
rust_() {
  have cargo || { echo "no cargo"; return 77; }
  local w=$1
  python3 "$w/bindings/vendor.py" "$w/rust/bartmachine-sys/engine" | tail -1 || return 1
  (cd "$w/rust" && python3 docs/vignette_tool.py theory && python3 docs/vignette_tool.py test) || return 1
  twice "$w" "$w/rust" docs/vignette_tool.py cargo test --release --test vignette -- --ignored
}
go_() {
  have go || { echo "no go"; return 77; }
  local w=$1
  python3 "$w/go/vendor_engine.py" | tail -1 || return 1
  (cd "$w/go" && python3 docs/vignette_tool.py theory && python3 docs/vignette_tool.py test) || return 1
  twice "$w" "$w/go" docs/vignette_tool.py go test -tags vignette -run '^TestVignette$' -count=1 -timeout 0 .
}
php_() {
  have composer || { echo "no composer"; return 77; }
  local w=$1
  python3 "$w/bindings/vendor.py" "$w/php/engine" | tail -1 || return 1
  (cd "$w/php" && composer install --no-interaction --no-progress --quiet) || return 1
  (cd "$w/php" && run bash bin/bartmachine-build) || return 1
  (cd "$w" && run python3 php/docs/run_vignette.py)
}
stata_() {  # the do-file against the stand-in for Stata, as on CI: vignette_run.py builds the native plugin with cmake (BARTMACHINE_PLUGIN unset); needs numpy and scipy
  local w=$1; venv "$w" || return $?
  # StataCorp's plugin files are git-ignored (downloaded at build time where missing): the checkout's copies, if it has them
  mkdir -p "$w/stata/plugin" && cp "$root"/stata/plugin/stplugin.[ch] "$w/stata/plugin/" 2> /dev/null || true
  (cd "$w" && run "$w/venv/bin/python" stata/tests/vignette_run.py)
}
erlang_() {
  have rebar3 || { echo "no rebar3"; return 77; }
  local w=$1
  python3 "$w/bindings/vendor.py" "$w/erlang/c_src/engine" | tail -1 || return 1
  (cd "$w/erlang" && run rebar3 compile) || return 1
  (cd "$w" && python3 erlang/guides/vignette_tool.py theory) || return 1
  (export BARTMACHINE_VIGNETTE=1; twice "$w" "$w/erlang" guides/vignette_tool.py rebar3 eunit --module=bartmachine_vignette_tests)
}
swift_() {
  have swift || { echo "no swift"; return 77; }
  local w=$1
  python3 "$w/bindings/vendor.py" "$w/swift/Sources/CBartEngine" | tail -1 || return 1
  (cd "$w/swift" && run python3 Scripts/run_vignette.py -c release)   # as CI: a debug build runs the engine on one core, for over an hour
}

[ $# -ge 1 ] || { sed -n '2,19p' "$0"; exit 2; }
langs=("$@"); [ "$1" = all ] && langs=("${ALL[@]}")
for lang in "${langs[@]}"; do
  case " ${ALL[*]} " in *" $lang "*) ;; *) echo "unknown language: $lang (one of: ${ALL[*]}, all)" >&2; exit 2 ;; esac
done
summary=""; failed=0
if ! (cd "$root" && python3 scripts/vignette/vignette_source.py check); then
  echo "a generated vignette is not what bindings/vignette/vignette.src.md gives: run scripts/vignette/vignette_source.py assemble"
  summary=" source=fail"; failed=1
fi
for lang in "${langs[@]}"; do
  echo "=================== $lang ==================="
  folders=("$lang"); [ "$lang" = stata ] && folders=(stata python)
  w="$(copy "${folders[@]}")"
  log="$w/vignette.log"
  "${lang}_" "$w" > "$log" 2>&1; rc=$?
  case $rc in 0) status=ok ;; 77) status=skip ;; *) status=fail; failed=1 ;; esac
  if [ $status = fail ]; then tail -40 "$log"; else tail -3 "$log"; fi
  note=""; [ -f "$w/refreshed" ] && note=" (outputs refreshed)"
  echo "LANG $lang $status$note"
  summary="$summary $lang=$status"
  if [ "${KEEP:-0}" = 1 ] || [ "$status" = fail ]; then echo "work directory kept: $w (log: $log)"; else rm -rf "$w"; fi
done
if [ $failed = 0 ]; then echo "RESULT vignettes ok$summary"; else echo "RESULT vignettes fail$summary"; exit 1; fi
exit
}
