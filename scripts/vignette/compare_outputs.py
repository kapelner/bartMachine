#!/usr/bin/env python3
"""What R prints for the examples of its vignette, now and in bindings/vignette/r_outputs.txt, example by example.

    Rscript scripts/vignette/run_examples.R NEW [library]
    python3 scripts/vignette/compare_outputs.py NEW

prints which examples are new, gone or print something else (Markdown), without the times of builds, and adds to NEW the examples that were left out of the
run (SKIP), as they are in r_outputs.txt: NEW can then replace it. Examples are matched by their code, as an edit of the vignette moves their lines. The exit
code is 1 only if an example ended in an error: some show times or how far a background build is, so a difference is for a person to judge."""
import difflib
import re
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent.parent
STORED = ROOT / "bindings" / "vignette" / "r_outputs.txt"
HEADER = re.compile(r"^##### line (\d+) \([\d.]+ s\)(?: same)?\n", re.M)


def blocks(text):
    """[(line, code, what it printed, the whole block)]"""
    starts = list(HEADER.finditer(text))
    out = []
    for m, following in zip(starts, starts[1:] + [None]):
        body = text[m.end():following.start() if following else len(text)]
        code, rest = body.split("----- vignette\n", 1)
        now = rest.split("----- now\n", 1)[1] if "----- now\n" in rest else ""
        out.append((int(m[1]), code.strip(), now.rstrip(), m[0] + body))
    return out


def without_times(text):
    return re.sub(r"built in [\d.]+ \w+", "built in TIME", text)


def main(path):
    lines = (ROOT / "R" / "vignettes" / "bartMachine.Rnw").read_text(encoding="utf-8").split("\n")
    stored, new = blocks(STORED.read_text(encoding="utf-8")), blocks(Path(path).read_text(encoding="utf-8"))
    by_code = {}
    for block in stored:
        by_code.setdefault(block[1], []).append(block)
    added, differ, same = [], [], 0
    for line, code, now, _ in new:
        if not by_code.get(code):
            added.append(f"- new: line {line}, `{code.splitlines()[0]}`")
            continue
        before = by_code[code].pop(0)
        if without_times(before[2]) == without_times(now):
            same += 1
            continue
        change = list(difflib.unified_diff(before[2].split("\n"), now.split("\n"), "stored", "now", lineterm="", n=0))[2:]
        differ.append(f"Line {line}, `{code.splitlines()[0]}`:\n\n```\n" + "\n".join(change[:40]) + "\n```\n")
    gone, kept = [], []
    for block in (b for left in by_code.values() for b in left):
        # still in the vignette: it was left out of this run. Its line may have moved
        code = block[1].split("\n")
        at = [i for i, text in enumerate(lines) if text == "\\begin{CodeInput}" and [re.sub(r"^(R> |\+)", "", t) for t in lines[i + 1:i + 1 + len(code)]] == code]
        if at:
            kept.append((at[0] + 1, HEADER.sub(lambda m: m[0].replace(f"line {m[1]} ", f"line {at[0] + 1} ", 1), block[3], count=1)))
        else:
            gone.append(f"- gone: line {block[0]}, `{code[0]}`")
    if kept:
        whole = sorted([(b[0], b[3]) for b in new] + kept)
        Path(path).write_text("".join(text for _, text in whole), encoding="utf-8")
    print(f"{same} examples print the same as in r_outputs.txt, {len(differ)} something else, {len(added)} are new, {len(gone)} gone, "
          f"{len(kept)} left out of the run and kept as they were (lines {', '.join(str(k[0]) for k in kept) or 'none'}).\n")
    print("\n".join(added + gone + [""] + differ))
    errors = [b[0] for b in new if re.search(r"^ERROR:", b[2], re.M)]
    if errors:
        sys.exit(f"examples that ended in an error: lines {', '.join(map(str, errors))}")


if __name__ == "__main__":
    if len(sys.argv) != 2:
        sys.exit(__doc__)
    main(sys.argv[1])
