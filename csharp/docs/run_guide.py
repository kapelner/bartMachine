#!/usr/bin/env python3
"""Runs the code of guide.md and writes what it prints into the guide: python3 docs/run_guide.py [--check]

Every block that starts with ```csharp is a part of one program, in the order of the guide; the ```text block right after it is what that
part prints. With --check nothing is written, and the script fails if the guide's outputs are not the program's. Needs the .NET SDK and the
native library (BARTMACHINE_LIBRARY or runtimes/)."""
import re
import subprocess
import sys
from pathlib import Path

HERE = Path(__file__).resolve().parent
GUIDE = HERE / "guide.md"
BLOCK = re.compile(r"```csharp\n(.*?)```\n(?:\n```text\n(.*?)```\n)?", re.S)


def main():
    text = GUIDE.read_text()
    blocks = list(BLOCK.finditer(text))
    usings = "using System.Globalization;\nusing BartMachine;\n\nCultureInfo.CurrentCulture = CultureInfo.InvariantCulture;\n"
    body = "".join(f"{b.group(1)}\nConsole.WriteLine(\"@@{i}@@\");\n" for i, b in enumerate(blocks))
    (HERE / "GuideRunner" / "Program.cs").write_text(usings + body)
    # built by a command of its own, so that no message of the build (a NuGet warning, with its local paths) gets into the outputs
    project = str(HERE / "GuideRunner")
    build = subprocess.run(["dotnet", "build", project, "-c", "Release", "-v", "q", "--nologo", "-maxcpucount:1"], capture_output=True, text=True)
    if build.returncode != 0:
        sys.exit(build.stdout + build.stderr)
    run = subprocess.run(["dotnet", "run", "--no-build", "--project", project, "-c", "Release"], capture_output=True, text=True)
    if run.returncode != 0:
        sys.exit(run.stdout + run.stderr)
    outputs = re.split(r"@@\d+@@\n", run.stdout)[:-1]
    assert len(outputs) == len(blocks), "the program did not print every marker:\n" + run.stdout
    out, at = [], 0
    for b, printed in zip(blocks, outputs):
        out.append(text[at:b.start()])
        out.append(f"```csharp\n{b.group(1)}```\n" + (f"\n```text\n{printed}```\n" if printed else ""))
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
