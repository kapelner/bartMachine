#!/usr/bin/env python3
"""The version of bartMachine is written in one place, bartMachine/DESCRIPTION.

  scripts/sync_version.py           copies it to the files that cannot read it themselves
  scripts/sync_version.py --check   changes nothing; exit code 1 if one of them has another version

bindings/c/CMakeLists.txt reads DESCRIPTION when CMake runs. The pre-push hook, the release script and the workflow cpp-checks run the check.
"""
import re
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
# file: the line with the version, as a pattern with what comes before and after it. It must occur once.
COPIES = {
    "CITATION.cff": r'^(version: )(.*)()$',
    "codemeta.json": r'^(  "version": ")([^"]*)(",)$',
}


def main(check):
    version = re.search(r"^Version: *(\S+)$", (ROOT / "bartMachine" / "DESCRIPTION").read_text(encoding="utf-8"), re.M).group(1)
    stale = []
    for name, pattern in COPIES.items():
        text = (ROOT / name).read_text(encoding="utf-8")
        found = re.findall(pattern, text, re.M)
        if len(found) != 1:
            sys.exit(f"sync_version: {name} must have one line with the version, found {len(found)}")
        if found[0][1] != version:
            stale.append(f"{name}: {found[0][1]}")
            if not check:
                new = re.sub(pattern, lambda m: m.group(1) + version + m.group(3), text, flags=re.M)
                (ROOT / name).write_text(new, encoding="utf-8")
    if stale and check:
        sys.exit(f"sync_version: bartMachine/DESCRIPTION has version {version}, but {', '.join(stale)}. Run scripts/sync_version.py")
    print(f"sync_version: {version}" + (f", updated {', '.join(stale)}" if stale else ", all files agree"))


if __name__ == "__main__":
    main("--check" in sys.argv[1:])
