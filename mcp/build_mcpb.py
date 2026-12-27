#!/usr/bin/env python3
"""Builds the one-click extensions for Claude Desktop (.mcpb: a zip file with a manifest.json) from the servers in Python and JavaScript.

  python3 mcp/build_mcpb.py OUTDIR [python|javascript...]

bartmachine-javascript-<version>.mcpb holds everything, the WebAssembly engine included (mcp/javascript/vendor/: npm run vendor), and runs on the Node of
Claude Desktop. bartmachine-python-<version>.mcpb holds the server's code; Claude Desktop installs Python, bartmachine and NumPy with uv when the extension is
added, so it works only once bartmachine is on PyPI. The tools of the manifests are those of tools.json. The files are the same bytes for the same sources."""
import json
import sys
import zipfile
from pathlib import Path

HERE = Path(__file__).resolve().parent
CONTENTS = {
    "python": ["pyproject.toml", "README.md", "LICENSE", "src/bartmachine_mcp/*.py", "src/bartmachine_mcp/tools.json"],
    "javascript": ["package.json", "README.md", "LICENSE", "bin/*.js", "lib/*.js", "lib/tools.json", "vendor/**/*"],
}


def build(language, out):
    folder = HERE / language
    manifest = json.loads((folder / "manifest.json").read_text(encoding="utf-8"))
    tools = json.loads((HERE / "python/src/bartmachine_mcp/tools.json").read_text(encoding="utf-8"))
    manifest["tools"] = [{"name": t["name"], "description": t["description"]} for t in tools]
    contents = {"manifest.json": (json.dumps(manifest, indent=2, ensure_ascii=False) + "\n").encode()}
    for pattern in CONTENTS[language]:
        files = sorted(p for p in folder.glob(pattern) if p.is_file())
        if not files:
            sys.exit(f"build_mcpb: nothing matches mcp/{language}/{pattern}" + (" (npm run vendor makes it)" if "vendor" in pattern else ""))
        contents |= {p.relative_to(folder).as_posix(): p.read_bytes() for p in files}
    path = out / f"bartmachine-{language}-{manifest['version']}.mcpb"
    with zipfile.ZipFile(path, "w", zipfile.ZIP_DEFLATED) as bundle:
        for name, content in contents.items():
            entry = zipfile.ZipInfo(name, (1980, 1, 1, 0, 0, 0))
            entry.external_attr = (0o755 if name.startswith("bin/") else 0o644) << 16
            entry.compress_type = zipfile.ZIP_DEFLATED
            bundle.writestr(entry, content)
    print(f"{path}: {len(contents)} files, {path.stat().st_size / 1e6:.2f} MB")


if len(sys.argv) < 2 or set(sys.argv[2:]) - set(CONTENTS):
    sys.exit(__doc__)
target = Path(sys.argv[1])
target.mkdir(parents=True, exist_ok=True)
for name in sys.argv[2:] or CONTENTS:
    build(name, target)
