#!/usr/bin/env python3
"""The version of bartMachine is written in one place, bartMachine/DESCRIPTION.

  scripts/sync_version.py           copies it to the files that cannot read it themselves
  scripts/sync_version.py --check   changes nothing; exit code 1 if one of them disagrees

bindings/c/CMakeLists.txt reads DESCRIPTION when CMake runs. The pre-push hook, the release script and the workflow cpp-checks run the check.

Three kinds of copies:
- the R package's metadata (CITATION.cff, codemeta.json): the whole version, X.Y.Z.
- every other language's package (ROADMAP.md, "Versions"): the packages of 2.3.x hold an engine of 2.3, which may only add to the ones before it, give the same bits for a seed and share
  its model file, so a package's major.minor is DESCRIPTION's; its patch number is its own (a fix to one language's layer alone is released in
  that language only). --check fails only on a different major.minor. When the major.minor differs, the copy becomes X.Y.0, keeping a suffix
  such as Stata's "-beta". Stata's commands check that the plugin in memory is of their version (_bartmachine_run.ado).
- what names the engine itself (the Julia binaries' recipe, their stand-in, MATLAB's Contents.m): the whole version; the Julia package's compat
  entry for the binaries: X.Y.

PHP, Swift and Go have no version in a file: theirs is the tag. Their release steps derive it from DESCRIPTION's major.minor
(php-vX.Y.Z and swift-vX.Y.Z here, X.Y.Z in the split repositories; go/vX.Y.Z on the release branch, the module path ending in /vX).
"""
import re
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent

# file or glob: (kind, the line with the version as a pattern of what comes before it, it, and after it). Each file must have it once.
WHOLE = {
    "CITATION.cff": r'^(version: )(.*)()$',
    "codemeta.json": r'^(  "version": ")([^"]*)(",)$',
}
PACKAGES = {
    "python/pyproject.toml": r'^(version = ")([^"]*)(")$',
    "javascript/package.json": r'^(  "version": ")([^"]*)(",)$',
    "java/pom.xml": r'^(  <version>)([^<$]*)(</version>)$',
    "rust/Cargo.toml": r'^(version = ")([^"]*)(")$',
    "rust/bartmachine/Cargo.toml": r'^(bartmachine-sys = \{ version = ")([^"]*)(".*)$',
    "csharp/src/BartMachine/BartMachine.csproj": r'^(\s*<Version>)([^<]*)(</Version>)$',
    "ruby/lib/bartmachine/version.rb": r'^(\s*VERSION = ")([^"]*)("\.freeze)$',
    "julia/Project.toml": r'^(version = ")([^"]*)(")$',
    "erlang/src/bartmachine.app.src": r'^(\s*\{vsn, ")([^"]*)("\},)$',
    "matlab/+bartmachine/version.m": r"^(v = ')([^']*)(';)$",
    "matlab/Contents.m": r'^(% Version )(\S+)( \(engine.*)$',
    "matlab/octave/DESCRIPTION": r'^(Version: )(\S+)()$',  # the Octave package (pkg install), built from matlab/
    "stata/_bartmachine_run.ado": r'^(    local wanted ")([^"]*)(")$',  # that of the plugin, which takes it from bartmachine.ado
    "stata/bartmachine.pkg": r'^(d bartmachine )(\S+)(:.*)$',
    "stata/stata.toc": r'^(d bartMachine for Stata )(\S+)(:.*)$',
    "stata/stata.toc ": r'^(p bartmachine .*\()([^)]*)(\))$',  # a second line of the same file (the trailing space keeps the key apart)
    "stata/*.ado": r'^(\*! version )(\S+)(  .*)$',
    "stata/*.sthlp": r'^(\{\* \*! version )(\S+)(  .*)$',
    "stata/tests/vignette_help.smcl": r'^(\{\* \*! version )(\S+)(  .*)$',  # the template of bartmachine_vignette.sthlp
}
ENGINE = {
    "julia/yggdrasil/build_tarballs.jl": r'^(version = v")([^"]*)(")$',
    "julia/dev/bartmachine_jll/Project.toml": r'^(version = ")([^"]*)(")$',
    "matlab/Contents.m": r'^(% Version \S+ \(engine of bartMachine )([^)]*)(\))$',
}
COMPAT = {
    "julia/Project.toml": r'^(bartmachine_jll = ")(\d+\.\d+[^"]*)(")$',  # in [compat]; the uuid line has no dot
}


def files(key):
    key = key.strip()
    return sorted(ROOT.glob(key)) if "*" in key else [ROOT / key]


def main(check):
    version = re.search(r"^Version: *(\S+)$", (ROOT / "bartMachine" / "DESCRIPTION").read_text(encoding="utf-8"), re.M).group(1)
    major_minor = ".".join(version.split(".")[:2])
    stale, updated = [], []

    def visit(table, wanted):  # wanted(old) -> the new version, or None if old is right
        for key, pattern in table.items():
            for path in files(key):
                name = str(path.relative_to(ROOT))
                text = path.read_text(encoding="utf-8")
                found = re.findall(pattern, text, re.M)
                if len(found) != 1:
                    sys.exit(f"sync_version: {name} must have one line matching {pattern}, found {len(found)}")
                new = wanted(found[0][1])
                if new is None:
                    continue
                stale.append(f"{name}: {found[0][1]}")
                if not check:
                    text = re.sub(pattern, lambda m: m.group(1) + new + m.group(3), text, count=1, flags=re.M)
                    path.write_text(text, encoding="utf-8")
                    updated.append(f"{name} -> {new}")

    def package(old):  # same major.minor, any patch; else X.Y.0 with the old suffix
        number, _, suffix = old.partition("-")
        if ".".join(number.split(".")[:2]) == major_minor:
            return None
        return f"{major_minor}.0" + (f"-{suffix}" if suffix else "")

    visit(WHOLE, lambda old: None if old == version else version)
    visit(PACKAGES, package)
    visit(ENGINE, lambda old: None if old == version else version)
    visit(COMPAT, lambda old: None if old == major_minor else major_minor)
    if stale and check:
        sys.exit(f"sync_version: bartMachine/DESCRIPTION has version {version}, but {', '.join(stale)}. Run scripts/sync_version.py")
    print(f"sync_version: {version}" + (f", updated {len(updated)}: {'; '.join(updated)}" if updated else ", all files agree"))


if __name__ == "__main__":
    main("--check" in sys.argv[1:])
