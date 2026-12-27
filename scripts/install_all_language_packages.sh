#!/usr/bin/env bash
# Builds the bartMachine packages of R and the other languages from this checkout and installs them for this user (no sudo, nothing in system
# folders), then checks each from $HOME: it loads bindings/reference/regression/model.bart and compares all 60 predictions with
# predictions.csv exactly (==). Prints the time each language took to compile and to install.
#
#   scripts/install_all_language_packages.sh [--rebuild] [LANGUAGE...]
#
#   LANGUAGE   R python ruby js octave matlab stata java csharp php swift julia erlang rust go (default: all)
#   --rebuild  copy the engine into each package again and compile everything from scratch, with ccache, pip's and Cargo's caches off.
#              Without it, a package is compiled only if its built file is missing. R, Ruby's gem and the Node addon are compiled by
#              their install (R's every time), so their compile time is part of the install time either way.
#
# R: installs bartMachine into your default R library: from a copy of
# bartMachine/ (scripts/copy_package.sh; R CMD INSTALL in the working tree would write build products into bartMachine/src), and not
# while a run holds the default library's lock. Only a person runs this step (AGENTS.md: agents use private libraries).
#
# Compiles hold a compute slot (scripts/dev/compute_slot.sh), as every build on this machine does.
{  # the whole script is one block, so bash reads all of it before running: editing the file during a run cannot change that run
set -u
export PATH="$HOME/.juliaup/bin:$HOME/.local/bin:$PATH"   # juliaup, npm -g --prefix ~/.local
REPO=$(cd "$(dirname "$0")/.." && pwd)
REF=$REPO/bindings/reference/regression
CHECKS=$REPO/scripts/install_all_language_packages_checks   # the small program each language runs after installing
SLOT="$REPO/scripts/dev/compute_slot.sh"
WORK=$(mktemp -d)
TIMES=$WORK/times
REBUILD=0
ONLY=()
for a in "$@"; do
    case "$a" in
        --rebuild) REBUILD=1 ;;
        -h | --help) sed -n '2,17p' "$0"; exit 0 ;;
        -*) echo "unknown option $a" >&2; exit 2 ;;
        *) ONLY+=("$a") ;;
    esac
done
if [ "$REBUILD" = 1 ]; then export CCACHE_DISABLE=1 PIP_NO_CACHE_DIR=1; fi
RESULTS=()
# each package's own version, from its manifest (scripts/sync_version.py keeps their major.minor that of bartMachine/DESCRIPTION)
V_RUBY=$(sed -n 's/^ *VERSION = "\([^"]*\)".*/\1/p' "$REPO/ruby/lib/bartmachine/version.rb")
V_JS=$(sed -n 's/^  "version": "\([^"]*\)",/\1/p' "$REPO/javascript/package.json")
V_JAVA=$(sed -n 's#^  <version>\([^<]*\)</version>#\1#p' "$REPO/java/pom.xml")
V_CS=$(sed -n 's#^ *<Version>\([^<]*\)</Version>#\1#p' "$REPO/csharp/src/BartMachine/BartMachine.csproj")

want() { [ ${#ONLY[@]} -eq 0 ] && return 0; for l in "${ONLY[@]}"; do [ "$l" = "$1" ] && return 0; done; return 1; }
now() { date +%s.%N; }
timed() {  # timed LANGUAGE compile|install COMMAND...: runs it, adds its seconds to the language's total
    local lang=$1 what=$2 t0 rc; shift 2
    t0=$(now); "$@" && rc=0 || rc=$?   # also under set -e: the time is written before the failure returns
    awk -v l="$lang" -v w="$what" -v a="$t0" -v b="$(now)" 'BEGIN { print l, w, b - a }' >> "$TIMES"
    return $rc
}
seconds() { awk -v l="$1" -v w="$2" '$1 == l && $2 == w { s += $3; n++ } END { if (n) printf "%.1f s", s; else printf "-" }' "$TIMES"; }
step() {  # step LANGUAGE FUNCTION
    want "$1" || return 0
    echo; echo "=================== $1 ==================="
    ( set -e; cd "$HOME"; "$2" )   # not inside an if, where set -e would be ignored
    if [ $? = 0 ]; then RESULTS+=("OK $1"); else RESULTS+=("FAIL $1"); fi
}
needs_build() { [ "$REBUILD" = 1 ] || [ ! -e "$1" ]; }   # needs_build BUILT-FILE
native_new() { [ -e "$WORK/native_built" ]; }   # libbart.so was compiled in this run: the jar and the nupkg must take it
vendor() { python3 "$REPO/bindings/vendor.py" "$1" | tail -1; return "${PIPESTATUS[0]}"; }   # copies the engine into a package; fails if the copy did
bashrc_line() {  # adds a line to ~/.bashrc once
    grep -qxF "$1" ~/.bashrc 2>/dev/null || { echo "$1" >> ~/.bashrc; echo "added to ~/.bashrc: $1"; }
}

# libbart.so, the C library that Java, C#, PHP and Swift load: built once by java/build_native.sh, then copied to the others
LIB=$REPO/java/native/linux-x86_64/libbart.so
native_lib() {  # native_lib LANGUAGE
    if needs_build "$LIB" && [ ! -e "$WORK/native_built" ]; then
        rm -rf "$REPO/java/engine" "$REPO/java/target/native"
        timed "$1" compile "$SLOT" bash "$REPO/java/build_native.sh"
        touch "$WORK/native_built"
    fi
    mkdir -p "$REPO/csharp/runtimes/linux-x64/native" "$REPO/php/lib/linux-x86_64"
    cp "$LIB" "$REPO/csharp/runtimes/linux-x64/native/"; cp "$LIB" "$REPO/php/lib/linux-x86_64/"
}

r_() {  # R CMD INSTALL of a copy of bartMachine/ into the default library; it compiles and installs in one go (counted as install)
    local locks="${BARTMACHINE_SLOT_DIR:-/tmp/bartmachine-slots}" lock copy
    mkdir -p "$locks"
    exec {lock}>>"$locks/default-lib.lock"
    flock -n -x "$lock" || { echo "a run is using the default R library: not reinstalling (try again when it is done)"; return 1; }
    copy=$(mktemp -d)
    (cd "$REPO" && scripts/copy_package.sh "$copy")
    timed R install "$SLOT" R CMD INSTALL "$copy/bartMachine"
    rm -rf "$copy"
    exec {lock}>&-
    Rscript "$CHECKS/check.R" "$REF"
}
python_() {
    local env=~/.venvs/bartmachine
    [ -x $env/bin/python ] || uv venv --python /usr/bin/python3 $env
    if needs_build "$(ls "$REPO"/python/dist/bartmachine-*.whl 2>/dev/null | head -1)"; then
        # scikit-build-core keeps its CMake build in python/build/<wheel tag>, which would make a rebuild incremental
        rm -rf "$REPO"/python/dist/bartmachine-*.whl "$REPO/python/build"
        vendor "$REPO/python/engine"
        timed python compile "$SLOT" uv build --wheel --no-cache --python $env/bin/python --out-dir "$REPO/python/dist" "$REPO/python"
    fi
    timed python install uv pip install --python $env/bin/python --reinstall "$(ls "$REPO"/python/dist/bartmachine-*.whl | head -1)"
    # every new shell starts in this environment, so python3 finds bartmachine (the system Python is externally managed)
    bashrc_line 'source ~/.venvs/bartmachine/bin/activate'
    $env/bin/python "$CHECKS/check.py" "$REF"
}
ruby_() {  # rbenv's Ruby: gem install goes into ~/.rbenv; it compiles the extension (several minutes)
    if needs_build "$REPO/ruby/pkg/bartmachine-$V_RUBY.gem"; then
        vendor "$REPO/ruby/ext/bartmachine/engine"
        timed ruby compile bash -c "cd '$REPO/ruby' && mkdir -p pkg && gem build bartmachine.gemspec --output pkg/bartmachine-$V_RUBY.gem"
    fi
    timed ruby install "$SLOT" gem install --no-document "$REPO/ruby/pkg/bartmachine-$V_RUBY.gem"
    ruby "$CHECKS/check.rb" "$REF"
}
js() {  # the tarball holds the engine's sources and the WebAssembly build; npm install compiles the Node addon
    if needs_build "$REPO/javascript/bartmachine-$V_JS.tgz"; then
        vendor "$REPO/javascript/engine"
        rm -rf "$REPO/javascript/build/wasm"
        timed js compile "$SLOT" bash "$REPO/javascript/scripts/build_wasm.sh"
        timed js compile bash -c "cd '$REPO/javascript' && npm pack --silent >/dev/null"
    fi
    # from source: javascript/prebuilds (git-ignored) is packed too, and an addon of an older engine in it would be used instead of compiling
    # with the system's Python: Debian's node-gyp needs its gyp module, which the environment of python_ (activated in ~/.bashrc) hides
    NODE_GYP_FORCE_PYTHON=/usr/bin/python3 npm_config_build_from_source=true timed js install "$SLOT" npm install -g --prefix ~/.local "$REPO/javascript/bartmachine-$V_JS.tgz"
    bashrc_line 'export NODE_PATH="$HOME/.local/lib/node_modules${NODE_PATH:+:$NODE_PATH}"'
    NODE_PATH=~/.local/lib/node_modules node "$CHECKS/check.cjs" "$REF"
}
octave_() {
    if needs_build "$REPO/matlab/+bartmachine/+internal/bartmex.mex"; then
        vendor "$REPO/matlab/engine"
        timed octave compile "$SLOT" octave --no-gui --quiet --eval "cd('$REPO/matlab'); make"
    fi
    # one addpath line in ~/.octaverc (savepath would also write the rest of the path, and warns)
    timed octave install bash -c "grep -qF '$REPO/matlab' ~/.octaverc 2>/dev/null || echo \"addpath('$REPO/matlab');\" >> ~/.octaverc"
    BARTMACHINE_REF=$REF octave --no-gui --no-window-system "$CHECKS/check_matlab.m"
}
matlab_() {
    if needs_build "$REPO/matlab/+bartmachine/+internal/bartmex.mexa64"; then
        vendor "$REPO/matlab/engine"
        timed matlab compile "$SLOT" matlab -batch "cd('$REPO/matlab'); make"
    fi
    # the folder an earlier version of this script made from MATLAB's warning text, holding only its startup.m
    find ~ -maxdepth 1 -name '*In userpath (line 27)*' -type d -exec sh -c 'rm -f "$1/startup.m"; rmdir "$1"' _ {} \;
    # MATLAB's default userpath is ~/Documents/MATLAB, which does not exist here: make it and set it (a preference, kept)
    local up=~/Documents/MATLAB line="addpath('$REPO/matlab')"
    mkdir -p "$up"
    timed matlab install matlab -batch "userpath('$up')" >/dev/null
    grep -qxF "$line" "$up/startup.m" 2>/dev/null || echo "$line" >> "$up/startup.m"
    echo "startup.m: $up/startup.m"
    BARTMACHINE_REF=$REF matlab -batch "run('$CHECKS/check_matlab.m')"
}
stata_() {  # net install into your ado folder (PLUS), with the plugin built here
    local stata=${STATA:-}
    for s in stata-mp stata-se stata "$HOME"/stata/stata-mp "$HOME"/stata/stata-se "$HOME"/stata/stata; do
        [ -n "$stata" ] && break; command -v "$s" > /dev/null 2>&1 && stata=$(command -v "$s")
    done
    [ -n "$stata" ] || { echo "no Stata found (set STATA=/path/to/stata-mp)"; return 1; }
    local work plugin=$REPO/build/stata/bartmachine.plugin; work=$(mktemp -d)
    if needs_build "$plugin"; then
        timed stata compile "$SLOT" sh -c "cmake -S '$REPO/stata/plugin' -B '$REPO/build/stata' && cmake --build '$REPO/build/stata' --target plugin" || return 1
    fi
    mkdir "$work/plugins" && cp "$plugin" "$work/plugins/bartmachine_linux64.plugin"
    "$REPO/scripts/place_stata_package.sh" "$work/plugins" "$work/net" --only linux64
    cd "$work"
    echo "net install bartmachine, from(\"$work/net\") replace" > install.do
    timed stata install "$stata" -b do install.do
    grep -q '^r([0-9]*);' install.log && { cat install.log; return 1; }
    cp "$CHECKS/check_stata.do" .
    # through a do-file without arguments: Stata names the log of a batch run after the last word of its command line
    echo "do check_stata.do \"$REF\"" > run_check.do
    "$stata" -b do run_check.do
    grep -E '^stata equal|^r\([0-9]+\);' run_check.log
    ! grep -q '^r([0-9]*);' run_check.log
}
java_() {  # the pom needs JDK 22 or later; the jar carries libbart.so
    export JAVA_HOME
    JAVA_HOME=$(ls -d /usr/lib/jvm/java-2[2-9]-openjdk-* /usr/lib/jvm/java-[3-9][0-9]-openjdk-* 2>/dev/null | sort -V | tail -1)
    [ -n "$JAVA_HOME" ] || { echo "no JDK 22 or later in /usr/lib/jvm" >&2; return 1; }
    # Maven's own Guava calls sun.misc.Unsafe, which JDK 24+ warns about: allowed for Maven only
    export MAVEN_OPTS="--sun-misc-unsafe-memory-access=allow"
    native_lib java
    local jar=$REPO/java/target/bartmachine-$V_JAVA.jar
    if needs_build "$jar" || native_new; then timed java compile bash -c "cd '$REPO/java' && mvn -q clean package -DskipTests"; fi
    timed java install bash -c "cd '$REPO/java' && mvn -q install -DskipTests"
    "$JAVA_HOME/bin/java" --enable-native-access=ALL-UNNAMED \
        -cp ~/.m2/repository/io/github/kapelner/bartmachine/$V_JAVA/bartmachine-$V_JAVA.jar "$CHECKS/Consumer.java" "$REF"
}
csharp() {
    export DOTNET_NOLOGO=1   # the welcome banner of dotnet's first run
    native_lib csharp
    local pkg=$REPO/csharp/artifacts/BartMachine.$V_CS.nupkg
    if needs_build "$pkg" || native_new; then
        timed csharp compile "$SLOT" dotnet pack "$REPO/csharp/src/BartMachine" -c Release -o "$REPO/csharp/artifacts" --nologo -v quiet
    fi
    install_() {
        mkdir -p ~/.nuget/local-feed && cp "$pkg" ~/.nuget/local-feed/
        dotnet nuget list source | grep -q bartmachine-local || dotnet nuget add source ~/.nuget/local-feed --name bartmachine-local
        rm -rf ~/.nuget/packages/bartmachine   # a cached copy of an older build of the same version
    }
    timed csharp install install_
    mkdir -p "$WORK/csharp" && cp "$CHECKS/Program.cs" "$CHECKS/Consumer.csproj" "$WORK/csharp/"
    cd "$WORK/csharp" && dotnet run --property:BartMachineVersion="$V_CS" -- "$REF"
}
php_() {
    native_lib php
    mkdir -p "$WORK/php" && cd "$WORK/php"
    install_() {
        composer config --global repositories.bartmachine \
            '{"type": "path", "url": "'"$REPO"'/php", "options": {"symlink": false}}'
        echo '{"require": {"kapelner/bartmachine": "*@dev"}}' > composer.json
        composer install --no-dev --no-interaction --quiet
    }
    timed php install install_
    cp "$CHECKS/consumer.php" . && php consumer.php "$REF"
}
swift_() {  # SwiftPM has no install: a durable place for the library, for -Xlinker -L and LD_LIBRARY_PATH
    native_lib swift
    timed swift install bash -c "mkdir -p ~/.local/lib && cp '$LIB' ~/.local/lib/"
    echo 'Package.swift: .package(path: "'"$REPO"'/swift"), product "BartMachine"'
    echo 'build: swift build -Xlinker -L$HOME/.local/lib    run: LD_LIBRARY_PATH=$HOME/.local/lib'
}
julia_() {  # julia/dev/build.jl copies the engine and compiles the library the package finds by itself
    if needs_build "$REPO/julia/dev/lib/libbart.so"; then
        rm -rf "$REPO/julia/dev/engine" "$REPO/julia/dev/build" "$REPO/julia/dev/lib"
        timed julia compile "$SLOT" julia "$REPO/julia/dev/build.jl"
    fi
    timed julia install julia -e 'using Pkg; Pkg.develop([PackageSpec(path="'"$REPO"'/julia/dev/bartmachine_jll"), PackageSpec(path="'"$REPO"'/julia")]); Pkg.precompile()'
    julia "$CHECKS/check.jl" "$REF"
}
erlang_() {  # rebar3 compile builds the NIF from c_src/engine
    if needs_build "$REPO/erlang/priv/bartmachine_nif.so"; then
        vendor "$REPO/erlang/c_src/engine"
        timed erlang compile "$SLOT" bash -c "cd '$REPO/erlang' && rebar3 clean && rm -f priv/bartmachine_nif.so && rebar3 compile"
    fi
    timed erlang install bashrc_line "export ERL_LIBS=$REPO/erlang/_build/default/lib"
    ERL_LIBS=$REPO/erlang/_build/default/lib erl -noshell -eval '
        {ok, _} = application:ensure_all_started(bartmachine),
        {ok, M} = bartmachine:bart_machine_load("'"$REF"'/model.bart"),
        {ok, P} = bartmachine:predict(M, [{x1, [0.1191]}, {x2, [0.8868]}, {group, [<<"red">>]}]),
        io:format("row 1: ~p (want [5.582916751677976])~n", [P]),
        halt(case P of [5.582916751677976] -> 0; _ -> 1 end).'
}
rust_() {  # no install: a project depends on the crate by path, and its build compiles the engine. This compiles it once here.
    vendor "$REPO/rust/bartmachine-sys/engine"
    [ "$REBUILD" = 1 ] && (cd "$REPO/rust" && cargo clean -q)
    timed rust compile "$SLOT" bash -c "cd '$REPO/rust' && cargo build -q --release"
    echo "Cargo.toml:  bartmachine = { path = \"$REPO/rust/bartmachine\" }"
}
go_() {  # no install: a module requires it with a replace line, and go build compiles the engine with cgo
    python3 "$REPO/go/vendor_engine.py" | tail -1
    local flags=(); [ "$REBUILD" = 1 ] && flags=(-a)
    timed go compile "$SLOT" bash -c "cd '$REPO/go' && go build ${flags[*]} ."
    echo "go.mod:  require github.com/kapelner/bartMachine/go/v2 v2.3.0"
    echo "         replace github.com/kapelner/bartMachine/go/v2 => $REPO/go"
}

step R r_; step python python_; step ruby ruby_; step js js; step octave octave_; step matlab matlab_; step stata stata_; step java java_
step csharp csharp; step php php_; step swift swift_; step julia julia_; step erlang erlang_; step rust rust_; step go go_

echo; echo "=================== summary$([ "$REBUILD" = 1 ] && echo ' (--rebuild)') ==================="
printf '%-5s %-8s %10s %10s\n' "" language compile install
for r in "${RESULTS[@]}"; do
    set -- $r
    printf '%-5s %-8s %10s %10s\n' "$1" "$2" "$(seconds "$2" compile)" "$(seconds "$2" install)"
done
cat <<EOF

compile "-": nothing was compiled (the built file was there; --rebuild compiles it again). R, Ruby and JavaScript compile during install.
Java, C#, PHP and Swift share libbart.so: its compile time is under the first of them that ran.
Open a new shell (or: source ~/.bashrc) for the Python environment, NODE_PATH and ERL_LIBS.
EOF
rm -rf "$WORK"
exit
}
