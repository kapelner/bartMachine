#!/usr/bin/env python3
"""The vignettes of the other languages name R's code blocks by the line of R/vignettes/bartMachine.Rnw where they start, as
bindings/vignette/r_outputs.txt does. An edit of the .Rnw moves them. After it:

    Rscript scripts/vignette/run_examples.R bindings/vignette/r_outputs.txt [library]     what R prints, with the new lines
    python3 scripts/vignette/r_lines.py remap OLD     rewrites every reference, from the lines of the .Rnw at commit OLD to those of the working tree
    python3 scripts/vignette/r_lines.py check OLD     fails unless every reference of the files at commit OLD now names the block with the same R code

OLD is the commit whose .Rnw the references were written for: that of the last r_outputs.txt. A block is found again by its code (an output without
code, such as the names of the nine new features, by its text). A block whose code has changed stops remap, which names it: give its new line as
MOVED=<old>:<new>,... in the environment. New blocks of R are listed by remap; they need code in the vignettes.

Only the forms of a reference that the files use are rewritten (REFERENCES below), never a bare number of the text, such as a year."""
import difflib
import os
import re
import subprocess
import sys
from collections import Counter
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent.parent
RNW = "R/vignettes/bartMachine.Rnw"
NUMBERS = r"\d{3,5}(?:,? \d{3,5})*"
CALL = r"\b(?:check|r_check|endBlock|end_block)\(\s*(?:&?\[)?"  # check(683, ...), r_check([2255, 2264], ...), endBlock(2255, 2264), end_block(&[2255, 2264])
SUMMARY = r"\b(?:summary|showSummary)\(\w+, "                      # summary(bart_machine, 631)
REFERENCES = {
    "comment": rf"(<!-- R: )({NUMBERS})( -->)",
    "call": rf"({CALL})({NUMBERS})(?=[\],)])()",
    "summary": rf"({SUMMARY})(\d{{3,5}})(?=[,)])()",
    "spec": r'(^    ")(\d{3,5})(": \{)',                            # the tables of numbers of check_vignette.py
    "rules": rf"(\bruleLines = \[)({NUMBERS})(\])",                 # MATLAB
    "notebook": r'("r_line": )(\d{3,5})()',                         # Python's notebook
    "do": r"(^\* ==> )(\d{3,5})()\b",                               # Stata's do-file
    "smcl": r"(\{\* block )(\d{3,5})(\})",
    "host": r'(\b(?:block|name) (?:==|!=) ")(\d{3,5})(")',            # Stata's vignette_run.py and vignette_hook.py
    "keys": r'((?:\{|, |^ +)")(\d{3,5})(": \()',                      # a table by block within a line of vignette_run.py
    "hosts": r'(\bblock (?:not )?in \()("\d{3,5}"(?:, "\d{3,5}")*)(\))',
}
# which forms a file uses
SOURCES = ("comment", "call", "summary", "rules", "do")
FILES = {
    "bindings/vignette/vignette.src.md": SOURCES,
    "go/docs/vignette.md": SOURCES, "go/vignette_test.go": ("call",),
    "rust/docs/vignette.md": SOURCES, "rust/bartmachine/tests/vignette.rs": ("call",),
    "java/docs/vignette.md": SOURCES, "csharp/docs/vignette.md": SOURCES, "php/docs/vignette.md": SOURCES, "erlang/guides/vignette.md": SOURCES,
    "swift/Sources/BartMachine/BartMachine.docc/Vignette.md": SOURCES, "julia/docs/src/vignette.md": SOURCES,
    "ruby/guide/vignette.src.md": SOURCES, "ruby/guide/vignette.md": SOURCES, "ruby/guide/check_vignette.py": ("spec",),
    "javascript/docs/vignette.src.md": SOURCES, "javascript/docs/vignette.md": SOURCES, "javascript/scripts/check_vignette.py": ("spec",),
    "python/docs/vignette.src.md": SOURCES, "python/docs/vignette.ipynb": ("call", "summary", "notebook"), "python/docs/check_vignette.py": ("spec",),
    "matlab/doc/vignette.src.md": SOURCES, "matlab/doc/Vignette.m": SOURCES, "matlab/doc/check_vignette.py": ("spec",),
    "stata/tests/vignette.src.md": SOURCES, "stata/bartmachine_vignette.do": ("do",), "stata/tests/vignette_help.smcl": ("smcl",),
    "stata/tests/vignette_run.py": ("spec", "host", "hosts", "keys", "call"),
    "stata/tests/vignette_hook.py": ("host",),
}


def git_show(ref, path):
    return subprocess.run(["git", "-C", ROOT, "show", f"{ref}:{path}"], capture_output=True, text=True, check=True).stdout


def r_blocks(text):
    """[(line, "in" or "out", its lines)]: every CodeInput, and every CodeOutput without one before it, which is named by its first
    line of text"""
    lines, blocks = text.split("\n"), []
    for i, line in enumerate(lines):
        m = re.match(r"\s*\\begin\{Code(Input|Output)\}", line)
        if not m or (m[1] == "Output" and i and "\\end{CodeInput}" in lines[i - 1]):
            continue
        end = next(k for k in range(i, len(lines)) if re.match(r"\s*\\end\{Code", lines[k]))
        blocks.append((i + 1 + (m[1] == "Output"), m[1], tuple(l.rstrip() for l in lines[i + 1:end])))
    return blocks


def line_map(old, new):
    """{old line: new line} of the blocks with the same code, and the new blocks"""
    found, added = {}, []
    match = difflib.SequenceMatcher(None, [b[1:] for b in old], [b[1:] for b in new], autojunk=False)
    for tag, i, j, k, l in match.get_opcodes():
        if tag == "equal":
            found.update((a[0], b[0]) for a, b in zip(old[i:j], new[k:l]))
        else:
            added += new[k:l]
    for pair in filter(None, os.environ.get("MOVED", "").split(",")):
        a, b = map(int, pair.split(":"))
        found[a] = b
        added = [x for x in added if x[0] != b]
    return found, added


def rewrite(text, forms, value):
    """text with value(n) for every line n that a reference of these forms names"""
    for form in forms:
        text = re.sub(REFERENCES[form], lambda m: m[1] + re.sub(r"\d+", lambda n: str(value(int(n[0]))), m[2]) + m[3], text, flags=re.M)
    return text


def references(text, forms):
    """[(form, line)] in the order of the text, form by form"""
    found = []
    for form in forms:
        for m in re.finditer(REFERENCES[form], text, flags=re.M):
            found += [(form, int(n)) for n in re.findall(r"\d+", m[2])]
    return found


def main(command, ref):
    old, new = r_blocks(git_show(ref, RNW)), r_blocks((ROOT / RNW).read_text())
    lines, added = line_map(old, new)
    if command == "remap":
        texts, lost = {}, set()
        for path, forms in FILES.items():
            text = (ROOT / path).read_text()
            lost |= {(path, n) for _, n in references(text, forms) if n not in lines}
            if not lost:
                texts[path] = rewrite(text, forms, lines.__getitem__)
        if lost:
            sys.exit("no block with the code of these lines (see MOVED): " + ", ".join(f"{p} {n}" for p, n in sorted(lost)))
        for path, text in texts.items():
            (ROOT / path).write_text(text)
        print(f"{len(texts)} files: {sum(len(references(t, FILES[p])) for p, t in texts.items())} references")
        for line, _, code in added:
            print(f"new in R: line {line}: {code[0] if code else ''}")
        return
    # check: the code of the block that every old reference named is that of a reference now, in every file as often and in the same order; new
    # references may stand between them (a block of R that the vignettes did not have), and another order is told, but is no failure
    code_old, code_new = {b[0]: b[1:] for b in old}, {b[0]: b[1:] for b in new}
    moved = {b: a for a, b in lines.items()}
    failures = total = more = 0
    for path, forms in FILES.items():
        before = references(git_show(ref, path), forms)
        now = references((ROOT / path).read_text(), forms)
        for form, n in now:
            if n not in code_new:
                print(f"{path}: {n} is not a block of R")
                failures += 1
        kept = [(form, code_old[moved[n]]) for form, n in now if n in moved]
        more += len(now) - len(before)
        rest = iter(kept)
        if not all(any(reference == k for k in rest) for reference in ((form, code_old.get(n)) for form, n in before)):
            if Counter((form, code_old.get(n)) for form, n in before) <= Counter(kept):
                print(f"{path}: every reference of commit {ref} names the same code, but in another order (a section was moved?)")
            else:
                print(f"{path}: the references of commit {ref} do not all name the same code now")
                failures += 1
        total += len(before)
    print(f"{total} references of {len(FILES)} files at {ref}" + (f", {more} more now" if more else "") + ": " + (f"{failures} failures" if failures else "each names the block with the same R code"))
    sys.exit(bool(failures))


if __name__ == "__main__":
    if len(sys.argv) != 3 or sys.argv[1] not in ("remap", "check"):
        sys.exit(__doc__)
    main(sys.argv[1], sys.argv[2])
