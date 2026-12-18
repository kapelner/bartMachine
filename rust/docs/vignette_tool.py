#!/usr/bin/env python3
"""Keeps the vignette (docs/vignette.md) and its test (bartmachine/tests/vignette.rs) together:

    python3 docs/vignette_tool.py theory          copies the parts of bindings/vignette/theory.md between the markers of the vignette
    python3 docs/vignette_tool.py test            writes the blocks of Rust of the vignette into the test, each followed by end_block() with the
                                                  lines of R's vignette named in the comment <!-- R: ... --> after the block
    python3 docs/vignette_tool.py outputs FILE    puts the outputs that the test wrote (VIGNETTE_OUTPUTS=FILE) under the blocks
    python3 docs/vignette_tool.py figures DIR     copies the figures that the test drew (in DIR: target/tmp/vignette) beside the vignette,
                                                  compressed (the engine writes PNG files without compression); the pixels are the same

The test checks that its blocks are those of the vignette and that the outputs are those shown, so a change of either fails it until this is run."""
import re
import sys
from pathlib import Path

HERE = Path(__file__).resolve().parent
PAGE = HERE / "vignette.md"
TEST = HERE.parent / "bartmachine" / "tests" / "vignette.rs"
THEORY = HERE.parent.parent / "bindings" / "vignette" / "theory.md"
FENCE = "```rust\n"


def theory():
    text = THEORY.read_text()
    appendix = text.index("\n# Sampling to Modify Tree Structure")
    overview = text[text.index("# Overview of BART"):appendix]
    overview = overview.split("\nThe package **bartMachine** provides")[0]
    parts = {"overview": overview.strip(), "appendix": text[appendix:].strip()}
    page = PAGE.read_text()
    page = re.sub(r"(<!-- theory.md: (\w+) .*?-->\n).*?(<!-- end of theory.md -->)", lambda m: m[1] + parts[m[2]] + "\n" + m[3], page, flags=re.S)
    PAGE.write_text(page)


def blocks():
    """(code, start, end of the code and its output, R's lines) of every block of Rust"""
    page = PAGE.read_text()
    out = []
    for m in re.finditer(r"^```rust\n(.*?)^```\n(?:```text\n.*?^```\n)?(?:<!-- R: ([\d ]+) -->\n)?", page, flags=re.S | re.M):
        out.append((m[1], m.start(), m.end(), [int(l) for l in (m[2] or "").split()]))
    return page, out


def test():
    _, found = blocks()
    body = []
    for code, _, _, lines in found:
        body += ["    " + l if l else "" for l in code.rstrip("\n").split("\n")]
        body.append(f"    end_block(&[{', '.join(map(str, lines))}]);")
        body.append("")
    source = TEST.read_text()
    source = re.sub(r"(    // BLOCKS\n).*?(    // END OF BLOCKS\n)", lambda m: m[1] + "\n".join(body) + "\n" + m[2], source, flags=re.S)
    TEST.write_text(source)


def outputs(file):
    printed = re.split(r"^----- block \d+\n", Path(file).read_text(), flags=re.M)[1:]
    page, found = blocks()
    assert len(printed) == len(found), (len(printed), len(found))
    pieces, last = [], 0
    for (code, start, end, lines), text in zip(found, printed):
        pieces.append(page[last:start])
        pieces.append("```rust\n" + code + "```\n" + (f"```text\n{text}```\n" if text else "") + (f"<!-- R: {' '.join(map(str, lines))} -->\n" if lines else ""))
        last = end
    pieces.append(page[last:])
    PAGE.write_text("".join(pieces))


def figures(directory):
    import zlib
    out = HERE / "vignette"
    out.mkdir(exist_ok=True)
    for png in sorted(Path(directory).glob("*.png")):
        data = png.read_bytes()
        assert data[:8] == b"\x89PNG\r\n\x1a\n"
        chunks, i, idat = [], 8, b""
        while i < len(data):
            n = int.from_bytes(data[i:i + 4], "big")
            kind, body = data[i + 4:i + 8], data[i + 8:i + 8 + n]
            if kind == b"IDAT":
                idat += body
            else:
                chunks.append((kind, body))
            i += 12 + n
        def chunk(kind, body):
            return len(body).to_bytes(4, "big") + kind + body + zlib.crc32(kind + body).to_bytes(4, "big")
        packed = zlib.compress(zlib.decompress(idat), 9)
        result = data[:8] + b"".join(chunk(k, b) for k, b in chunks if k != b"IEND") + chunk(b"IDAT", packed) + chunk(b"IEND", b"")
        (out / png.name).write_bytes(result)


if __name__ == "__main__":
    {"theory": lambda: theory(), "test": lambda: test(), "outputs": lambda: outputs(sys.argv[2]), "figures": lambda: figures(sys.argv[2])}[sys.argv[1]]()
