#!/usr/bin/env python3
"""Runs the code of the guide and writes what it prints into it: python3 Scripts/run_guide.py [--check] [swift build arguments...]

Every block of Guide.md that starts with ```swift is a part of one program, in the order of the guide; the ```text block right after it is what
that part prints. The program is a small package beside this one, in $BART_GUIDE_DIR or a temporary directory. With --check nothing is
written, and the script fails if the guide's outputs are not the program's. Arguments after that go to `swift build` and `swift run`, such as
-Xlinker -L<directory of libbart> when the engine's sources are not in Sources/CBartEngine."""
import os
import re
import subprocess
import sys
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
GUIDE = ROOT / "Sources" / "BartMachine" / "BartMachine.docc" / "Guide.md"
BLOCK = re.compile(r"```swift\n(.*?)```\n(?:\n```text\n(.*?)```\n)?", re.S)

MANIFEST = """// swift-tools-version: 5.9
import PackageDescription
let package = Package(name: "Guide", platforms: [.macOS(.v12)], dependencies: [.package(name: "BartMachine", path: "%s")],
    targets: [.executableTarget(name: "Guide", dependencies: [.product(name: "BartMachine", package: "BartMachine")])])
"""


def main():
    check = "--check" in sys.argv
    extra = [a for a in sys.argv[1:] if a != "--check"]
    text = GUIDE.read_text()
    blocks = list(BLOCK.finditer(text))
    body = "".join(f"{b.group(1)}\nprint(\"@@{i}@@\")\n" for i, b in enumerate(blocks))
    with tempfile.TemporaryDirectory() as temporary:
        work = Path(os.environ.get("BART_GUIDE_DIR", temporary))
        (work / "Sources" / "Guide").mkdir(parents=True, exist_ok=True)
        (work / "Package.swift").write_text(MANIFEST % ROOT)
        (work / "Sources" / "Guide" / "main.swift").write_text("import BartMachine\nimport Foundation\n\n" + body)
        run = subprocess.run(["swift", "run", "--package-path", str(work), *extra, "Guide"], capture_output=True, text=True)
    if run.returncode != 0:
        sys.exit(run.stdout[-3000:] + run.stderr[-6000:])
    outputs = re.split(r"@@\d+@@\n", run.stdout)[:-1]
    assert len(outputs) == len(blocks), "the program did not print every marker:\n" + run.stdout
    out, at = [], 0
    for b, printed in zip(blocks, outputs):
        out.append(text[at:b.start()])
        out.append(f"```swift\n{b.group(1)}```\n" + (f"\n```text\n{printed}```\n" if printed else ""))
        at = b.end()
    new = "".join(out) + text[at:]
    if check:
        if new != text:
            sys.exit("the outputs in Guide.md are not those of its code: run Scripts/run_guide.py")
        print(f"Guide.md: {len(blocks)} blocks ran, and their outputs are the guide's")
    else:
        GUIDE.write_text(new)
        print(f"Guide.md: {len(blocks)} blocks ran, outputs written")


if __name__ == "__main__":
    main()
