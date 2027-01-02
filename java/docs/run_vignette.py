#!/usr/bin/env python3
"""Builds vignette.md, the counterpart of R's vignette: python3 docs/run_vignette.py [--check | --compare]

- The theory (bindings/vignette/theory.md, made from R's vignette) is copied between the markers <!-- theory part N --> and <!-- end theory part N -->.
- Every block that starts with ```java is a part of one program, in the order of the vignette; the ```text block right after it is what that part
  prints. The program is run from docs/, and saves the figures into docs/vignette-figures/.
- A block preceded by the line <!-- R: N --> prints numbers of R's vignette: those of the code block that starts at line N of
  R/vignettes/bartMachine.Rnw, as bindings/vignette/r_outputs.txt has them. Every number that the block prints must be one of them, printed
  with the same digits, in the same order (R may print more). Several lines N M ... stand for these blocks together. A
  block that prints no number must print R's names (the variables that a rule selects, the classes), all of them in R's order, or R's TRUE. A block that prints the summary of a model (from its line "bartMachine v")
  must print R's text exactly. How long a build took ("built in 0.1 secs") is left out of every comparison.

Without arguments the program runs and its outputs are written into the vignette. --check runs it and fails if the vignette's outputs are not
the program's. --compare does not run it and only compares the outputs in the vignette with R's. All three fail if a number differs from R's;
blocks whose code R has not run yet (not in r_outputs.txt) are listed as not compared.

Needs `mvn compile` first, a JDK of version 22 or later as `java`, or as $JAVA_HOME/bin/java, the native library (BARTMACHINE_LIBRARY or in the
classes) and, the first time, the internet (Pima.te is downloaded, see bindings/vignette/README.md). The threads are BARTMACHINE_THREADS, else 4.
The models whose summary is shown have a chain per thread, as R's have one per core, and the summary names the cores: the outputs are R's with
4 threads only (compute_slot.sh sets BARTMACHINE_THREADS: set it to 4 after it)."""
import os
import re
import subprocess
import sys
import tempfile
from pathlib import Path

HERE = Path(__file__).resolve().parent
ROOT = HERE.parent.parent
VIGNETTE = HERE / "vignette.md"
FENCE = "java"

PROGRAM = """import io.github.kapelner.bartmachine.*;
import java.io.*;
import java.net.URI;
import java.net.http.*;
import java.nio.file.*;
import java.security.MessageDigest;
import java.util.*;
import java.util.function.*;
import java.util.stream.*;

public class Vignette {
    public static void main(String[] args) throws Exception {
        Locale.setDefault(Locale.ROOT);
%s
    }
}
"""


def run_program(blocks):
    body = "".join(f"{b}\nSystem.out.println(\"@@{i}@@\");\n" for i, b in enumerate(blocks))
    java = os.path.join(os.environ["JAVA_HOME"], "bin", "java") if "JAVA_HOME" in os.environ else "java"
    with tempfile.TemporaryDirectory() as work:
        source = Path(work) / "Vignette.java"
        source.write_text(PROGRAM % body)
        run = subprocess.run([java, "--enable-native-access=ALL-UNNAMED", "-cp", str(HERE.parent / "target" / "classes"), str(source)],
                             capture_output=True, text=True, cwd=HERE)
    if run.returncode != 0:
        sys.exit(run.stdout[-3000:] + run.stderr)
    return run.stdout


def rebuild_docs_site():
    """No docs site shows the vignette: the Javadoc is made from the sources only, and docs/vignette.md is read as it is."""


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
    # at the levels of theory.md: the vignette's sections are # too (bindings/vignette/vignette.src.md)
    return [p.strip() + "\n" for p in parts]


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
