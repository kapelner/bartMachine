#!/usr/bin/env bash
# Builds, from this checkout's working tree, what each language's release uploads or publishes, and puts it in
# foreign_language_releases/temp_install/<lang>/ (git-ignored). Nothing is uploaded, tagged or pushed: these are the release candidates
# that the steps in foreign_language_releases/<lang>.md would publish, built and checked on this machine.
#
#   foreign_language_releases/ready_releases.sh [--check] [--clean] [LANGUAGE...]
#
#   LANGUAGE  R python javascript matlab octave java ruby csharp rust go php swift erlang stata julia (default: all)
#   --clean   also empty temp_install/.cache (the package managers' downloads) before building
#   --check   also run each package's tests and the slow checks (R CMD check --as-cran, npm publish --dry-run, cargo publish --dry-run,
#             twine check, ...). Without it, only what builds the artifacts and the quick checks of their contents.
#
# What each language gets (see the summary at the end for what was made):
#   R           bartMachine_X.Y.Z.tar.gz (R CMD build, portable, compacted vignettes); --check: R CMD check --as-cran
#   python      the sdist and a linux_x86_64 wheel (not manylinux: CI's cibuildwheel makes the uploadable ones)
#   javascript  the npm tarball, with the WebAssembly build and the linux-x64 Node prebuild
#   matlab      two toolboxes (matlab/package_toolbox.m): -sources-only.mltbx, as File Exchange requires, and -partial-glnxa64.mltbx, the full
#               build with the Linux MEX file only (CI's -full.mltbx has all four)
#   octave      the Octave package bartmachine-X.Y.Z.tar.gz (pkg install compiles the MEX into +bartmachine/+internal);
#               --check installs it into a scratch prefix and runs MATLAB's test suite against it
#   java        the jar, -sources.jar and -javadoc.jar, with the linux-x86_64 libbart only (CI adds the other four)
#   ruby        the source gem (the file gem push uploads); --check also runs bundle exec rake test
#   csharp      the .nupkg with the linux-x64 runtime only (CI's AllPlatforms build adds the other four)
#   rust        the bartmachine-sys .crate (cargo package); bartmachine's needs -sys on crates.io first
#   go          the content of the release branch: go/ with the engine's sources (go/vendor_engine.py)
#   php, swift  the content of the split repository (export-ignore applied), with lib/ and engine/ (PHP) or Sources/CBartEngine (Swift)
#   erlang      the Hex tarball (rebar3 hex build; fetches the rebar3_hex plugin from hex.pm the first time)
#   stata       the net-install folder (stata.toc, bartmachine.pkg and its files) and the SSC zip; --check also net-installs the folder
#               into a scratch ado folder of Stata (STATA, or stata-mp/-se on PATH or in ~/stata) and checks the reference predictions
#   julia       build_tarballs.jl, the Yggdrasil recipe with the hash of the checked out commit (which must be the release commit, pushed);
#               the General registry takes the package from the repository and Yggdrasil builds the binaries (julia.md)
#
# Every run starts over: each language's out/ folder is emptied, the engine is copied into the package again, libbart and the native
# parts are recompiled (Python's and the Java engine's build folders are removed first; the other build tools rebuild what changed), and
# the split repositories and the R source copy are made anew. So rerunning it after any change to the code replaces every artifact.
# Caches go to temp_install/.cache, so the script also runs where the home folder is read-only. Builds hold a compute slot
# (scripts/dev/compute_slot.sh). The packages are built from the working tree, uncommitted changes included: for a real release, run it
# on the commit being released with a clean `git status`. Each package's version is its manifest's (major.minor that of bartMachine/DESCRIPTION: scripts/sync_version.py).
# The whole script is one block: bash reads it all before running, so editing this file cannot break a run in progress.
{
set -u
REPO=$(cd "$(dirname "$0")/.." && pwd)
T=$REPO/foreign_language_releases/temp_install
C=$T/.cache
SLOT="$REPO/scripts/dev/compute_slot.sh"
export PATH="$HOME/.juliaup/bin:$HOME/.local/bin:$PATH"
CHECK=0
CLEAN=0
ONLY=()
for a in "$@"; do
    case "$a" in
        --check) CHECK=1 ;;
        --clean) CLEAN=1 ;;
        -h | --help) sed -n '2,40p' "$0"; exit 0 ;;
        -*) echo "unknown option $a" >&2; exit 2 ;;
        *) ONLY+=("$a") ;;
    esac
done
[ "$CLEAN" = 1 ] && rm -rf "$C"
mkdir -p "$C"
RESULTS=()
TIMES=$(mktemp)

want() { [ ${#ONLY[@]} -eq 0 ] && return 0; for l in "${ONLY[@]}"; do [ "$l" = "$1" ] && return 0; done; return 1; }
# copies the engine into a package; a failure stops the step (the pipe through tail would otherwise hide it)
vendor() { python3 "$REPO/bindings/vendor.py" "$1" | tail -1; return "${PIPESTATUS[0]}"; }
fresh() { rm -rf "$T/$1/out"; mkdir -p "$T/$1/out"; }   # temp_install/<lang>/out: this run's artifacts (other files there are kept)
# copy_tree SRC DEST: the files of SRC that git would commit (tracked and new, not ignored), as they are in the working tree
copy_tree() {
    rm -rf "$2"; mkdir -p "$2"
    (cd "$REPO" && git ls-files -co --exclude-standard -- "$1" | while read -r f; do [ -e "$f" ] && echo "$f"; done) |
        (cd "$REPO/$1" && sed "s#^$1/##" | tar -cf - -T -) | tar -xf - -C "$2"
}
# export_ignore DIR: removes what DIR/.gitattributes marks export-ignore (lines "/path export-ignore"), as git archive would
export_ignore() {
    [ -f "$1/.gitattributes" ] || return 0
    awk '$2 == "export-ignore" { sub(/^\//, "", $1); print $1 }' "$1/.gitattributes" | while read -r p; do rm -rf "${1:?}/$p"; done
}
step() {  # step LANGUAGE FUNCTION
    want "$1" || return 0
    echo; echo "=================== $1 ==================="
    local t0 rc
    t0=$(date +%s.%N)
    ( set -e; cd "$REPO"; "$2" )   # alone, not in an if or before && / ||, where bash ignores set -e
    rc=$?
    awk -v l="$1" -v a="$t0" -v b="$(date +%s.%N)" 'BEGIN { printf "%s %.0f\n", l, b - a }' >> "$TIMES"
    if [ $rc = 0 ]; then RESULTS+=("OK $1"); else RESULTS+=("FAIL $1"); fi
}

# libbart.so for Java, C# and PHP: java/build_native.sh, once per run
LIB=$REPO/java/native/linux-x86_64/libbart.so
native_lib() {
    if [ ! -e "$T/.native_built" ] || [ ! -e "$LIB" ]; then
        rm -rf "$REPO/java/engine" "$REPO/java/target/native"
        "$SLOT" bash "$REPO/java/build_native.sh"
        touch "$T/.native_built"
    fi
}
rm -f "$T/.native_built"

r_() {  # the R package: bartMachine/ now, R/bartMachine after the move planned at the end of 2.3.0
    local pkg=bartMachine
    [ -d "$REPO/R/bartMachine" ] && pkg=R/bartMachine
    fresh R
    # the checks of scripts/release_tarball.sh before its build: the version copies, the static checks of the engine, the unity build
    python3 "$REPO/scripts/sync_version.py" --check
    for check in check_core_no_rcpp.py check_cpp_safety.py check_thread_determinism.py check_interrupts.py; do python3 "$REPO/scripts/$check"; done
    "$REPO/scripts/check_unity_build_safety.sh"
    copy_tree "$pkg" "$T/R/out/src/bartMachine"   # never build in the working tree (AGENTS.md): configure writes into src/
    (cd "$T/R/out" && BARTMACHINE_PORTABLE=1 "$SLOT" R CMD build --compact-vignettes=gs+qpdf src/bartMachine)
    local tarball
    tarball=$(ls "$T/R/out"/bartMachine_*.tar.gz)
    if tar -tzf "$tarball" | grep -E '\.(o|so|dll)$|/src/(unity_|Makevars|bartmachine_build_flags)'; then
        echo "the tarball holds build products"; return 1
    fi
    rm -rf "$T/R/out/src"
    # the default build must be portable (no -march, -mtune or overrides in the Makevars that configure writes)
    mkdir -p "$T/R/out/unpacked" && tar -xzf "$tarball" -C "$T/R/out/unpacked"
    (cd "$T/R/out/unpacked/bartMachine" && R_HOME="$(R RHOME)" BARTMACHINE_PORTABLE='' sh ./configure > /dev/null &&
        ! grep -nE -- '-march|-mtune|override|\+=' src/Makevars) || { echo "the default build is not portable"; return 1; }
    rm -rf "$T/R/out/unpacked"
    if [ "$CHECK" = 1 ]; then
        : > "$T/R/out/Makevars"   # without ~/.R/Makevars, whose flags the check would report
        (cd "$T/R/out" && R_MAKEVARS_USER="$T/R/out/Makevars" BARTMACHINE_PORTABLE=1 NOT_CRAN=true "$SLOT" R CMD check --as-cran "$tarball")
        # the global state check of the package in the tarball, installed into a library of its own
        mkdir -p "$T/R/out/lib" && BARTMACHINE_PORTABLE=1 "$SLOT" R CMD INSTALL --library="$T/R/out/lib" "$tarball" > "$T/R/out/install.log" 2>&1
        Rscript "$REPO/scripts/check_global_state_for_cran.R" "$T/R/out/lib"
        rm -rf "$T/R/out/lib"
    fi
    echo "made $tarball"
}
python_() {
    fresh python
    export UV_CACHE_DIR=$C/uv
    vendor "$REPO/python/engine"
    rm -rf "$REPO/python/build"   # scikit-build-core's build folder, which would make the build incremental
    # one interpreter for the build and the check: uv build and uv venv each pick a Python of their own, which can differ (an activated
    # environment, .python-version files), and a wheel for one Python does not install into another
    local py
    py=$(uv python find) || { echo "uv finds no Python"; return 1; }
    echo "python: $py ($("$py" -c 'import sys; print(sys.version.split()[0])'))"
    "$SLOT" uv build --python "$py" --sdist --wheel --out-dir "$T/python/out" "$REPO/python"
    tar -tzf "$T/python/out"/bartmachine-*.tar.gz | grep -q /engine/ || { echo "the sdist has no engine"; return 1; }
    if [ "$CHECK" = 1 ]; then
        uvx twine check --strict "$T/python/out"/*
        uv venv -q --python "$py" "$T/python/out/venv" && uv pip install -q --python "$T/python/out/venv/bin/python" "$T/python/out"/bartmachine-*.whl
        "$T/python/out/venv/bin/python" -c 'import bartmachine; print("imports, version", bartmachine.__version__)'
        rm -rf "$T/python/out/venv"
    fi
}
javascript_() {
    fresh javascript
    export npm_config_cache=$C/npm
    # Emscripten's cache goes to temp_install/.cache too, unless the installation's is frozen (Debian's emscripten package: a prebuilt
    # read-only cache that may not be replaced, since building into the cache is not allowed there)
    [ "$(em-config FROZEN_CACHE 2>/dev/null)" = True ] || export EM_CACHE=$C/emscripten
    cd "$REPO/javascript"
    vendor engine
    npm install --no-audit --no-fund
    "$SLOT" npm run build
    rm -rf build/wasm && "$SLOT" npm run build:wasm
    rm -rf prebuilds && "$SLOT" npm run prebuild
    [ "$CHECK" = 1 ] && { "$SLOT" npm test; npm publish --dry-run; }
    npm pack --pack-destination "$T/javascript/out"
}
matlab_() {
    fresh matlab
    vendor "$REPO/matlab/engine"
    "$SLOT" matlab -batch "cd('$REPO/matlab'); make"
    # the sources-only build, and the full build with this machine's MEX file only, named -partial-glnxa64 (release-matlab.yml's has all four)
    matlab -batch "cd('$REPO/matlab'); package_toolbox('$T/matlab/out'); package_toolbox('$T/matlab/out', '$REPO/matlab/+bartmachine', 'partial')"
    if unzip -Z1 "$T/matlab/out"/*-sources-only.mltbx | grep -E '\.mex'; then echo "the sources-only toolbox holds MEX files"; return 1; fi
    unzip -Z1 "$T/matlab/out"/*-partial-glnxa64.mltbx | grep -q 'bartmex\.mexa64$' || { echo "the full toolbox lacks the MEX file"; return 1; }
    if [ "$CHECK" = 1 ]; then
        "$SLOT" matlab -batch "cd('$REPO/matlab'); addpath('tests'); exit(runTests() ~= 0)"
        # the toolboxes as users get them: unpacked (a .mltbx is a zip; its files are under fsroot/) into scratch rather than installed into this
        # MATLAB, and tested with their own tests, the checkout's matlab/ taken off the path (startup.m may add it). The sources-only one is
        # compiled with its own make, the other one is not
        local w=$T/matlab/out/try build compile
        for build in sources-only partial-glnxa64; do
            compile=''; if [ "$build" = sources-only ]; then compile='make;'; fi
            rm -rf "$w"; mkdir -p "$w" && unzip -q "$T/matlab/out"/bartmachine-*-"$build".mltbx 'fsroot/*' -d "$w"
            BARTMACHINE_REFERENCE="$REPO/bindings/reference" "$SLOT" matlab -batch "warning('off', 'MATLAB:rmpath:DirNotFound'); \
                rmpath('$REPO/matlab'); root = '$w/fsroot'; cd(root); addpath(root); $compile addpath(fullfile(root, 'tests')); \
                where = which('bartmachine.bartMachine'); assert(startsWith(where, root), 'bartmachine.bartMachine is %s, not the toolbox''s', where); \
                exit(runTests() ~= 0)"
        done
        rm -rf "$w"
    fi
    return 0
}
octave_() {  # the Octave package (pkg install) from the MATLAB sources: matlab/octave/DESCRIPTION and Makefile, the engine in src/
    fresh octave
    local version p
    version=$(sed -n 's/^Version: *//p' "$REPO/matlab/octave/DESCRIPTION")
    p=$T/octave/out/bartmachine
    mkdir -p "$p/inst" "$p/src"
    cp "$REPO/matlab/octave/DESCRIPTION" "$p/"
    cp "$REPO/matlab/LICENSE" "$p/COPYING"
    (cd "$REPO/matlab" && tar -cf - --exclude='*.mex' --exclude='*.mexa64' --exclude='*.mexw64' --exclude='*.mexmaci64' \
        --exclude='*.mexmaca64' +bartmachine Contents.m) | tar -xf - -C "$p/inst"
    cp "$REPO/matlab/src/bartmex.cpp" "$REPO/matlab/octave/Makefile" "$p/src/"
    vendor "$p/src/engine"
    (cd "$T/octave/out" && tar -czf "bartmachine-$version.tar.gz" bartmachine)
    rm -rf "$p"
    if [ "$CHECK" = 1 ]; then
        # pkg install into a scratch prefix (not the user's), pkg load, then MATLAB's test suite against the installed package
        local w=$T/octave/out/try
        mkdir -p "$w/prefix" "$w/arch"
        cp -r "$REPO/matlab/tests" "$w/tests"   # runTests puts the folder above it on the path: not matlab/, which would hide the package
        printf '%s\n' "pkg prefix $w/prefix $w/arch" "pkg local_list $w/octave_packages" \
            "pkg install $T/octave/out/bartmachine-$version.tar.gz" "pkg load bartmachine" \
            "addpath('$w/tests')" "exit(runTests() != 0)" > "$w/try.m"
        (cd "$w" && BARTMACHINE_REFERENCE="$REPO/bindings/reference" MKL_THREADING_LAYER=${MKL_THREADING_LAYER:-GNU} \
            "$SLOT" octave-cli --norc --no-gui --quiet try.m)
        rm -rf "$w"
    fi
}
java_() {
    fresh java
    export JAVA_HOME
    JAVA_HOME=$(ls -d /usr/lib/jvm/java-2[2-9]-openjdk-* /usr/lib/jvm/java-[3-9][0-9]-openjdk-* 2>/dev/null | sort -V | tail -1)
    [ -n "$JAVA_HOME" ] || { echo "the pom needs JDK 22 or later, none in /usr/lib/jvm"; return 1; }
    export MAVEN_OPTS="--sun-misc-unsafe-memory-access=allow"
    native_lib
    local skip=-DskipTests
    [ "$CHECK" = 1 ] && skip=
    (cd "$REPO/java" && "$SLOT" mvn -q -Dmaven.repo.local="$C/m2" clean package $skip)
    cp "$REPO"/java/target/bartmachine-*.jar "$T/java/out/"
}
ruby_() {
    fresh ruby
    export BUNDLE_USER_HOME=$C/bundle
    vendor "$REPO/ruby/ext/bartmachine/engine"
    (cd "$REPO/ruby" && gem build bartmachine.gemspec --strict --output "$T/ruby/out/bartmachine.gem")
    local version
    version=$(ruby -rrubygems/package -e 'puts Gem::Package.new(ARGV[0]).spec.version' "$T/ruby/out/bartmachine.gem")
    mv "$T/ruby/out/bartmachine.gem" "$T/ruby/out/bartmachine-$version.gem"
    if [ "$CHECK" = 1 ]; then
        (cd "$REPO/ruby" && BUNDLE_USER_HOME=$C/bundle "$SLOT" bundle exec rake test)   # compiles the extension, runs the package's tests
        # installs the gem into a scratch GEM_HOME, its dependency (rice) found among the gems installed already (--install-dir would look
        # for it only in the new folder); then loads it from there
        local gems=$T/ruby/out/gems
        GEM_HOME="$gems" GEM_PATH="$gems:$(gem env gempath)" "$SLOT" gem install --local --no-document "$T/ruby/out/bartmachine-$version.gem"
        GEM_HOME="$gems" GEM_PATH="$gems:$(gem env gempath)" ruby -e 'require "bartmachine"; puts "requires, version #{BartMachine::VERSION}"'
        rm -rf "$T/ruby/out/gems"
    fi
}
csharp_() {
    fresh csharp
    export DOTNET_NOLOGO=1 DOTNET_CLI_HOME=$C/dotnet NUGET_PACKAGES=$C/nuget
    native_lib
    mkdir -p "$REPO/csharp/runtimes/linux-x64/native" && cp "$LIB" "$REPO/csharp/runtimes/linux-x64/native/"
    [ "$CHECK" = 1 ] && "$SLOT" dotnet test "$REPO/csharp" --nologo -v quiet
    "$SLOT" dotnet pack "$REPO/csharp/src/BartMachine" -c Release -o "$T/csharp/out" --nologo -v quiet
    unzip -l "$T/csharp/out"/BartMachine.*.nupkg | grep -q 'runtimes/linux-x64/native/libbart.so' || { echo "no native library"; return 1; }
}
rust_() {
    fresh rust
    export CARGO_HOME=$C/cargo CARGO_TARGET_DIR=$T/rust/target
    vendor "$REPO/rust/bartmachine-sys/engine"
    cd "$REPO/rust"
    [ "$CHECK" = 1 ] && { "$SLOT" cargo test --all-features; "$SLOT" cargo publish --dry-run -p bartmachine-sys --allow-dirty; }
    "$SLOT" cargo package -p bartmachine-sys --allow-dirty
    cp "$CARGO_TARGET_DIR"/package/bartmachine-sys-*.crate "$T/rust/out/"
}
go_() {
    fresh go
    export GOPATH=$C/gopath GOCACHE=$C/gocache GOMODCACHE=$C/gomod
    python3 "$REPO/go/vendor_engine.py" | tail -1   # writes the engine into go/ (git-ignored there, committed on the release branch)
    (cd "$REPO/go" && "$SLOT" go vet . && { [ "$CHECK" = 0 ] || "$SLOT" go test .; })
    # the release branch's go/: everything go/ holds, the engine's sources included, without build output
    mkdir -p "$T/go/out/go" && (cd "$REPO/go" && tar -cf - --exclude='*.test' --exclude='*.o' .) | tar -xf - -C "$T/go/out/go"
}
php_() {
    fresh php
    export COMPOSER_HOME=$C/composer COMPOSER_CACHE_DIR=$C/composer-cache
    native_lib
    copy_tree php "$T/php/out/split"
    (cd "$REPO/php" && composer validate --strict)
    [ "$CHECK" = 1 ] && (cd "$REPO/php" && composer install -q --no-interaction && BARTMACHINE_LIBRARY="$LIB" "$SLOT" vendor/bin/phpunit)
    export_ignore "$T/php/out/split"
    vendor "$T/php/out/split/engine"
    mkdir -p "$T/php/out/split/lib/linux-x86_64" && cp "$LIB" "$T/php/out/split/lib/linux-x86_64/"
    echo "the split repository's content: $T/php/out/split (the other four libraries come from CI)"
}
swift_() {
    fresh swift
    copy_tree swift "$T/swift/out/split"
    export_ignore "$T/swift/out/split"
    vendor "$T/swift/out/split/Sources/CBartEngine"
    local s=$C/swift
    (cd "$T/swift/out/split" && "$SLOT" swift build --scratch-path "$s/build" --cache-path "$s/cache" --config-path "$s/config" &&
        swift package --scratch-path "$s/build" --cache-path "$s/cache" --config-path "$s/config" dump-package > /dev/null)
    # the split copy is outside the repository: its tests find bindings/reference through BARTMACHINE_REFERENCE
    [ "$CHECK" = 1 ] && (cd "$T/swift/out/split" && BARTMACHINE_REFERENCE="$REPO/bindings/reference" "$SLOT" swift test --scratch-path "$s/build" --cache-path "$s/cache" --config-path "$s/config")
    echo "the split repository's content: $T/swift/out/split"
}
erlang_() {
    fresh erlang
    export REBAR_CACHE_DIR=$C/rebar3
    vendor "$REPO/erlang/c_src/engine"
    cd "$REPO/erlang"
    rm -rf c_src/obj priv/bartmachine_nif.so   # the NIF's objects of an earlier engine (the Makefile goes by time stamps)
    [ "$CHECK" = 1 ] && "$SLOT" rebar3 eunit
    "$SLOT" rebar3 hex build
    cp _build/default/lib/bartmachine/hex/*.tar "$T/erlang/out/" 2>/dev/null || find _build -name 'bartmachine-*.tar' -exec cp {} "$T/erlang/out/" \;
    ls "$T/erlang/out"/*.tar > /dev/null
}
stata_() {
    fresh stata
    # the net-install folder: stata.toc, the .pkg, every file it lists and the plugin of this computer (release-stata.yml builds all four)
    vendor "$T/stata/engine"
    "$SLOT" sh -c "cmake -S '$REPO/stata/plugin' -B '$T/stata/build' -DBART_ENGINE='$T/stata/engine' && cmake --build '$T/stata/build' --target plugin --parallel 4"
    mkdir -p "$T/stata/plugins"
    cp "$T/stata/build/bartmachine.plugin" "$T/stata/plugins/bartmachine_linux64.plugin"
    "$REPO/scripts/place_stata_package.sh" "$T/stata/plugins" "$T/stata/out/net" --only linux64
    # the SSC zip: the files the .pkg lists, without stata.toc and the .pkg (SSC makes its own; stata.md, B.2)
    (cd "$T/stata/out/net" && zip -q "$T/stata/out/bartmachine.zip" ./*.ado ./*.sthlp ./*.do ./*.plugin)
    if [ "$CHECK" = 1 ]; then
        # the package's tests (the plugin against a stand-in for Stata; and in Stata when one is found, through stata/tests)
        # they compare with the Python package: python's wheel from this run (or an earlier one) if there is one, else built from python/ now
        local pkg
        pkg=$(ls "$T"/python/out/bartmachine-*.whl 2>/dev/null | head -1)
        [ -n "$pkg" ] || { vendor "$REPO/python/engine"; pkg=$REPO/python; }
        BARTMACHINE_PLUGIN=$T/stata/build/bartmachine.plugin UV_CACHE_DIR=$C/uv \
            "$SLOT" uv run --no-project --with pytest --with numpy --with scipy --with "$pkg" pytest -q "$REPO/stata/tests"
        # the bundle itself in Stata: net install from out/net into a scratch ado folder, then the reference model's predictions
        local stata=${STATA:-} s
        for s in stata-mp stata-se stata "$HOME"/stata/stata-mp "$HOME"/stata/stata-se "$HOME"/stata/stata; do
            [ -n "$stata" ] && break; command -v "$s" > /dev/null 2>&1 && stata=$(command -v "$s")
        done
        if [ -z "$stata" ]; then
            echo "no Stata found (set STATA=...): the bundle was not tried in Stata"
        else
            local w=$T/stata/out/try
            mkdir -p "$w/plus" "$w/personal"
            printf '%s\n' "sysdir set PLUS \"$w/plus\"" "sysdir set PERSONAL \"$w/personal\"" \
                "net install bartmachine, from(\"$T/stata/out/net\") replace" \
                "do \"$REPO/scripts/install_all_language_packages_checks/check_stata.do\" \"$REPO/bindings/reference/regression\"" > "$w/try.do"
            (cd "$w" && "$SLOT" "$stata" -b do try.do)
            grep -E '^stata equal' "$w/try.log"
            if grep -q '^r([0-9]*);' "$w/try.log"; then tail -20 "$w/try.log"; return 1; fi
            rm -rf "$w"
        fi
    fi
    return 0
}
julia_() {
    # nothing to build: the General registry takes BartMachine from the repository, and Yggdrasil builds bartmachine_jll (julia.md) from this
    # recipe. A commit cannot hold its own hash, so the released one is written into this copy, not into the file in the repository
    fresh julia
    local recipe=$T/julia/out/build_tarballs.jl hash version
    hash=$(git -C "$REPO" rev-parse HEAD)
    version=$(sed -n 's/^Version: *//p' "$REPO/bartMachine/DESCRIPTION")
    sed -E "/kapelner\/bartMachine\.git/s/\"[0-9a-f]{40}\"/\"$hash\"/; /^# pull request: put the hash/d; s/ Before the\$//" \
        "$REPO/julia/yggdrasil/build_tarballs.jl" > "$recipe"
    grep -q "bartMachine.git\", \"$hash\"" "$recipe" || { echo "the commit could not be written into the recipe"; return 1; }
    grep -qF "version = v\"$version\"" "$recipe" || { echo "the recipe's version is not the engine's, $version"; return 1; }
    echo "the Yggdrasil recipe builds commit $hash"
    [ -z "$(git -C "$REPO" status --short)" ] || echo "WARNING: uncommitted changes are not in that commit"
    [ -n "$(git -C "$REPO" branch -r --contains "$hash")" ] || echo "WARNING: that commit is on no remote branch known here: push it first"
    if [ "$CHECK" = 1 ]; then
        # the tests use the stand-in for bartmachine_jll in julia/dev, compiled from this checkout's engine first
        rm -rf "$REPO/julia/dev/engine" "$REPO/julia/dev/build" "$REPO/julia/dev/lib"
        JULIA_DEPOT_PATH=$C/julia "$SLOT" julia "$REPO/julia/dev/build.jl"
        JULIA_DEPOT_PATH=$C/julia "$SLOT" julia --project="$REPO/julia" -e 'using Pkg; Pkg.test()'
    fi
    return 0
}

step R r_; step python python_; step javascript javascript_; step matlab matlab_; step octave octave_; step java java_
step ruby ruby_; step csharp csharp_; step rust rust_; step go go_; step php php_; step swift swift_; step erlang erlang_
step stata stata_; step julia julia_
rm -f "$T/.native_built"

echo; echo "=================== summary$([ "$CHECK" = 1 ] && echo ' (--check)') ==================="
for r in "${RESULTS[@]}"; do
    set -- $r
    printf '%-5s %-11s %5ss  %s\n' "$1" "$2" "$(awk -v l="$2" '$1 == l { print $2 }' "$TIMES")" \
        "$(ls -d "$T/$(echo "$2")/out"/* 2>/dev/null | sed "s#$T/##" | tr '\n' ' ')"
done
rm -f "$TIMES"
exit
}
