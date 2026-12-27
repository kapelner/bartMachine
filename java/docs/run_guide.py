#!/usr/bin/env python3
"""Runs the code of guide.md and writes what it prints into the guide: python3 docs/run_guide.py [--check]

Every block that starts with ```java is a part of one program, in the order of the guide; the ```text block right after it is what that part
prints. With --check nothing is written, and the script fails if the guide's outputs are not the program's. Needs `mvn compile` first, a JDK
of version 22 or later as `java`, or as $JAVA_HOME/bin/java, and the native library (BARTMACHINE_LIBRARY or in the classes)."""
import os
import re
import subprocess
import sys
import tempfile
from pathlib import Path

HERE = Path(__file__).resolve().parent
GUIDE = HERE / "guide.md"
BLOCK = re.compile(r"```java\n(.*?)```\n(?:\n```text\n(.*?)```\n)?", re.S)

PROGRAM = """import io.github.kapelner.bartmachine.*;
import java.nio.file.*;
import java.util.*;
import java.util.stream.*;

public class Guide {
    public static void main(String[] args) throws Exception {
        Locale.setDefault(Locale.ROOT);
%s
    }
}
"""


def main():
    text = GUIDE.read_text()
    blocks = list(BLOCK.finditer(text))
    body = "".join(f"{b.group(1)}\nSystem.out.println(\"@@{i}@@\");\n" for i, b in enumerate(blocks))
    java = os.path.join(os.environ["JAVA_HOME"], "bin", "java") if "JAVA_HOME" in os.environ else "java"
    with tempfile.TemporaryDirectory() as work:
        source = Path(work) / "Guide.java"
        source.write_text(PROGRAM % body)
        run = subprocess.run([java, "--enable-native-access=ALL-UNNAMED", "-cp", str(HERE.parent / "target" / "classes"), str(source)],
                             capture_output=True, text=True, cwd=work)
    if run.returncode != 0:
        sys.exit(run.stderr)
    outputs = re.split(r"@@\d+@@\n", run.stdout)[:-1]
    assert len(outputs) == len(blocks), "the program did not print every marker"
    out, at = [], 0
    for b, printed in zip(blocks, outputs):
        out.append(text[at:b.start()])
        out.append(f"```java\n{b.group(1)}```\n" + (f"\n```text\n{printed}```\n" if printed else ""))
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
