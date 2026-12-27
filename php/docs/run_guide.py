#!/usr/bin/env python3
"""Runs the code of guide.md and writes what it prints into the guide: python3 docs/run_guide.py [--check]

Every block that starts with ```php is a part of one script, in the order of the guide; the ```text block right after it is what that part
prints. With --check nothing is written, and the script fails if the guide's outputs are not the script's. Needs `composer install` and the
native library (BARTMACHINE_LIBRARY or lib/)."""
import re
import subprocess
import sys
import tempfile
from pathlib import Path

HERE = Path(__file__).resolve().parent
GUIDE = HERE / "guide.md"
BLOCK = re.compile(r"```php\n(.*?)```\n(?:\n```text\n(.*?)```\n)?", re.S)


def main():
    text = GUIDE.read_text()
    blocks = list(BLOCK.finditer(text))
    start = ("<?php\nrequire %r;\nuse Kapelner\\BartMachine\\{Bart, CountType, CvOptions, DataTable, Model, Options, Plots, Response, WrapperModel, WrapperOptions, MulticlassModel, MulticlassOptions};\n"
             % str(HERE.parent / "vendor" / "autoload.php"))
    body = "".join(f"{b.group(1)}\necho \"@@{i}@@\\n\";\n" for i, b in enumerate(blocks))
    with tempfile.TemporaryDirectory() as work:
        script = Path(work) / "guide.php"
        script.write_text(start + body)
        run = subprocess.run(["php", "-d", "ffi.enable=1", str(script)], capture_output=True, text=True, cwd=work)
    if run.returncode != 0:
        sys.exit(run.stdout[-3000:] + run.stderr)
    outputs = re.split(r"@@\d+@@\n", run.stdout)[:-1]
    assert len(outputs) == len(blocks), "the program did not print every marker:\n" + run.stdout
    out, at = [], 0
    for b, printed in zip(blocks, outputs):
        out.append(text[at:b.start()])
        out.append(f"```php\n{b.group(1)}```\n" + (f"\n```text\n{printed}```\n" if printed else ""))
        at = b.end()
    new = "".join(out) + text[at:]
    if "--check" in sys.argv:
        if new != text:
            sys.exit("the outputs in guide.md are not those of its code: run docs/run_guide.py")
        print(f"guide.md: {len(blocks)} blocks ran, and their outputs are the guide's")
    else:
        GUIDE.write_text(new)
        print(f"guide.md: {len(blocks)} blocks ran, outputs written")


if __name__ == "__main__":
    main()
