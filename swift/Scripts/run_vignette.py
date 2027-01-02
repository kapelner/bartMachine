#!/usr/bin/env python3
"""Builds the article Vignette.md, the counterpart of R's vignette, and docs/theory.md: python3 Scripts/run_vignette.py [--check | --compare]
[swift build arguments...]

- DocC shows no formulas, so the theory (bindings/vignette/theory.md, made from R's vignette) is copied to docs/theory.md, which GitHub renders,
  and the article links to it.
- Every block of Sources/BartMachine/BartMachine.docc/Vignette.md that starts with ```swift is a part of one program, in the order of the article;
  the ```text block right after it is what that part prints. The program is a small package beside this one, in $BART_VIGNETTE_DIR or a
  temporary directory, run from swift/; it saves the figures into the catalog's Resources.
- A block preceded by the line <!-- R: N --> prints numbers of R's vignette: those of the code block that starts at line N of
  R/vignettes/bartMachine.Rnw, as bindings/vignette/r_outputs.txt has them. Every number that the block prints must be one of them, printed
  with the same digits, in the same order (R may print more). Several lines N M ... stand for these blocks together. A
  block that prints no number must print R's names (the variables that a rule selects, the classes), all of them in R's order, or R's TRUE. A block that prints the summary of a model (from its line "bartMachine v")
  must print R's text exactly. How long a build took ("built in 0.1 secs") is left out of every comparison.

Without --check or --compare the program runs and its outputs are written into the article. Then, except on CI, the DocC archive is rebuilt (.build/documentation,
see rebuild_docs_site). --check runs it and fails if the article's outputs
are not the program's. --compare does not run it and only compares the outputs in the article with R's. All three fail if a number differs from
R's; blocks whose code R has not run yet (not in r_outputs.txt) are listed as not compared. Other arguments go to `swift build` and `swift run`,
such as -Xlinker -L<directory of libbart>. Needs, the first time, the internet (Pima.te is downloaded, see bindings/vignette/README.md). The
threads are BARTMACHINE_THREADS, else 4."""
import os
import re
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

HERE = Path(__file__).resolve().parent.parent  # swift/
ROOT = HERE.parent
VIGNETTE = HERE / "Sources" / "BartMachine" / "BartMachine.docc" / "Vignette.md"
FENCE = "swift"

MANIFEST = """// swift-tools-version: 5.9
import PackageDescription
let package = Package(name: "Vignette", platforms: [.macOS(.v12)], dependencies: [.package(name: "BartMachine", path: "%s")],
    targets: [.executableTarget(name: "Vignette", dependencies: [.product(name: "BartMachine", package: "BartMachine")])])
"""


def run_program(blocks):
    extra = [a for a in sys.argv[1:] if a not in ("--check", "--compare")]
    body = "".join(f"{b}\nprint(\"@@{i}@@\")\n" for i, b in enumerate(blocks))
    with tempfile.TemporaryDirectory() as temporary:
        work = Path(os.environ.get("BART_VIGNETTE_DIR", temporary))
        (work / "Sources" / "Vignette").mkdir(parents=True, exist_ok=True)
        (work / "Package.swift").write_text(MANIFEST % HERE)
        (work / "Sources" / "Vignette" / "main.swift").write_text("import BartMachine\nimport Foundation\n\n" + body)
        build = subprocess.run(["swift", "build", "--package-path", str(work), *extra], capture_output=True, text=True)
        if build.returncode != 0:
            sys.exit(build.stdout[-3000:] + build.stderr[-6000:])
        run = subprocess.run(["swift", "run", "--skip-build", "--package-path", str(work), *extra, "Vignette"], capture_output=True, text=True,
                             cwd=HERE)
    if run.returncode != 0:
        sys.exit(run.stdout[-3000:] + run.stderr[-6000:])
    return run.stdout


def write_theory():
    text = (ROOT / "bindings" / "vignette" / "theory.md").read_text()
    text = re.sub(r"^<!--.*?-->\n+", "", text, flags=re.S)
    head = ("<!-- Copied by Scripts/run_vignette.py from bindings/vignette/theory.md, which is made from R's vignette: do not edit. -->\n\n"
            "The theory of the Swift article *bartMachine: Machine Learning with Bayesian Additive Regression Trees, in Swift* (the DocC article "
            "`Vignette`), which DocC cannot show: its formulas. The first part is the article's section \"Overview of BART\", the second its "
            "appendix. Equation numbers are those of R's vignette.\n\n")
    target = HERE / "docs" / "theory.md"
    if "--check" in sys.argv:
        if not target.exists() or target.read_text() != head + text:
            sys.exit("docs/theory.md is not bindings/vignette/theory.md: run Scripts/run_vignette.py")
    elif "--compare" not in sys.argv:
        target.parent.mkdir(exist_ok=True)
        target.write_text(head + text)


def rebuild_docs_site():
    """The DocC catalog's archive (.build/documentation/BartMachine.doccarchive) shows the vignette: it is rebuilt with it, except on CI (CI set),
    from the catalog and the symbol graph of the module, by the toolchain's docc. Where docc cannot copy its HTML template (as in a sandbox), set
    DOCC_HTML_DIR to a copy of it (share/docc/render of the toolchain)."""
    if os.environ.get("CI"):
        return
    docc = shutil.which("docc") or shutil.which("docc", path=str(Path(os.path.realpath(shutil.which("swift") or "swift")).parent))
    if docc is None:
        print(".build/documentation NOT rebuilt: the toolchain has no docc, so the archive may show an older vignette", file=sys.stderr)
        return
    extra = [a for a in sys.argv[1:] if a not in ("--check", "--compare")]
    with tempfile.TemporaryDirectory() as graphs:
        build = subprocess.run(["swift", "build", "--package-path", str(HERE), *extra, "--target", "BartMachine", "-Xswiftc", "-emit-symbol-graph",
                                "-Xswiftc", "-emit-symbol-graph-dir", "-Xswiftc", graphs], capture_output=True, text=True)
        if build.returncode != 0:
            sys.exit("the symbol graph for docc failed:\n" + build.stdout[-3000:] + build.stderr[-3000:])
        out = HERE / ".build" / "documentation" / "BartMachine.doccarchive"
        out.parent.mkdir(parents=True, exist_ok=True)
        run = subprocess.run([docc, "convert", str(VIGNETTE.parent), "--additional-symbol-graph-dir", graphs, "--output-path", str(out),
                              "--fallback-display-name", "BartMachine", "--fallback-bundle-identifier", "io.github.kapelner.BartMachine"],
                             capture_output=True, text=True)
    if run.returncode != 0:
        sys.exit("docc failed:\n" + run.stdout[-3000:] + run.stderr[-3000:])
    print(f"{out.relative_to(HERE)} rebuilt by docc")


# ---- from here on the same in every package --------------------------------------------------------------------------------------------

BLOCK = re.compile(r"```" + FENCE + r"\n(.*?)```\n(?:\n```text\n(.*?)```\n)?", re.S)
NUMBER = re.compile(r"-?\d+(?:\.\d+)?(?:[eE][-+]?\d+)?")
# R's summary says how long the build took, which is never the same twice, and on how many cores, which is one for an engine without OpenMP (its
# number of chains is then shown too): both are left out of every comparison
BUILD_TIME = re.compile(r"built in [0-9.]+ (secs|mins)( on [0-9]+ cores?,( [0-9]+ chains?,)?)?")


def masked(text):
    return BUILD_TIME.sub("built in TIME", text)


def theory_parts():
    text = (ROOT / "bindings" / "vignette" / "theory.md").read_text()
    text = re.sub(r"^<!--.*?-->\n+", "", text, flags=re.S)
    at = text.index("\n# Sampling to Modify Tree Structure")
    parts = [text[:at], text[at:]]
    # one level lower: the vignette's sections are ##
    return [re.sub(r"^(#+) ", r"#\1 ", p.strip(), flags=re.M) + "\n" for p in parts]


def with_theory(text):
    for n, part in enumerate(theory_parts(), 1):
        text = re.sub(rf"(<!-- theory part {n} -->\n).*?(<!-- end theory part {n} -->)", lambda m: m.group(1) + "\n" + part + "\n" + m.group(2),
                      text, flags=re.S)
    return text


def r_outputs():
    text = (ROOT / "bindings" / "vignette" / "r_outputs.txt").read_text()
    out = {}
    for m in re.finditer(r"^##### line (\d+)[^\n]*\n(.*?)(?=^##### line |\Z)", text, re.S | re.M):
        now = m.group(2).split("----- now\n", 1)
        out[int(m.group(1))] = now[1] if len(now) == 2 else ""
    return out


def same_number(ours, r):
    """the same number as printed: R rounds as the vignette's code does, and drops trailing zeros where it does"""
    return float(ours) == float(r)


def r_words(text):
    """the names in an output of R: its strings (a rule of selection as the packages name it, "local"), or the values of a factor"""
    strings = re.findall(r'"([^"]+)"', text)
    factor = re.search(r"^\[1\] (.*)\nLevels:", text, re.M)
    return [re.sub(r"^important_vars_(\w+)_names$", r"\1", s) for s in strings] if strings else factor[1].split() if factor else []


def words(printed):
    """the names that a block prints; what stands before a colon is a label"""
    return re.findall(r"[A-Za-z_]\w*", re.sub(r"^[^:\n]*:", "", printed, flags=re.M))


def compare_with_r(text):
    """(compared, not yet in r_outputs.txt, failures)"""
    outputs = r_outputs()
    compared, missing, failures = 0, [], []
    for m in re.finditer(r"<!-- R: ([\d ]+) -->\n" + BLOCK.pattern, text, re.S):
        line, printed = m.group(1), m.group(3) or ""
        unknown = [n for n in map(int, line.split()) if n not in outputs]
        if unknown:
            missing += unknown
            continue
        r = "\n".join(outputs[int(n)] for n in line.split())
        if "bartMachine v" in printed:
            # a summary of a model: the whole text must be R's, from its first line on
            ours, theirs = (masked(t[t.find("bartMachine v"):]).rstrip() for t in (printed, r))
            if ours != theirs:
                failures.append(f"line {line}: the summary is not R's:\n{ours}\n----- R:\n{theirs}")
        ours, theirs = NUMBER.findall(masked(printed)), NUMBER.findall(masked(r))
        at = 0
        for number in ours:
            while at < len(theirs) and not same_number(number, theirs[at]):
                at += 1
            if at == len(theirs):
                failures.append(f"line {line}: {number} is not among R's numbers (in order) {' '.join(theirs)}")
                break
            at += 1
        if not ours and not (printed.strip().lower() in ("true", "bool(true)") and "TRUE" in r):  # R's identical(...)
            if not words(printed) or words(printed) != r_words(r):
                failures.append(f"line {line}: the block prints neither a number, nor R's names {' '.join(r_words(r))}, nor R's TRUE: {printed.strip()}")
        compared += 1
    return compared, missing, failures


def main():
    write_theory()
    text = with_theory(VIGNETTE.read_text())
    if "--compare" not in sys.argv:
        blocks = list(BLOCK.finditer(text))
        outputs = re.split(r"@@\d+@@\n", run_program([b.group(1) for b in blocks]))[:-1]
        assert len(outputs) == len(blocks), "the program did not print every marker"
        out, at = [], 0
        for b, printed in zip(blocks, outputs):
            out.append(text[at:b.start()])
            out.append(f"```{FENCE}\n{b.group(1)}```\n" + (f"\n```text\n{printed}```\n" if printed else ""))
            at = b.end()
        new = "".join(out) + text[at:]
        if masked(new) == masked(VIGNETTE.read_text()):
            new = VIGNETTE.read_text()
        if "--check" in sys.argv:
            if new != VIGNETTE.read_text():
                sys.exit(f"the outputs in {VIGNETTE.name} are not those of its code (or the theory changed): run {sys.argv[0]}")
            print(f"{VIGNETTE.name}: {len(blocks)} blocks ran, and their outputs are the vignette's")
        else:
            VIGNETTE.write_text(new)
            print(f"{VIGNETTE.name}: {len(blocks)} blocks ran, outputs written")
            rebuild_docs_site()
        text = new
    compared, missing, failures = compare_with_r(text)
    print(f"compared with R: {compared} blocks" + (f"; not yet in r_outputs.txt: lines {', '.join(map(str, missing))}" if missing else ""))
    if failures:
        sys.exit("numbers that differ from R's:\n" + "\n".join(failures))


if __name__ == "__main__":
    main()
