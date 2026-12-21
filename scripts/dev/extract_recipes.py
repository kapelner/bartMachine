#!/usr/bin/env python3
"""Writes the fenced code blocks of one language in a recipes file, in order, as one program: extract_recipes.py LANG RECIPES.md OUT
LANG is the fence's info string (python, julia, javascript, ...). Each block is preceded by a comment naming its section, so that an error points to
the recipe. scripts/dev/test_lang.sh runs the program in the environment where it built the package."""
import re
import sys

COMMENT = {"python": "#", "julia": "#", "ruby": "#", "r": "#", "javascript": "//", "go": "//", "rust": "//", "java": "//", "csharp": "//",
           "swift": "//", "php": "//", "matlab": "%", "erlang": "%"}

def main():
    if len(sys.argv) != 4:
        sys.exit(__doc__)
    lang, recipes, out = sys.argv[1:]
    mark = COMMENT.get(lang, "#")
    section, blocks, inside, current = "", [], False, []
    for line in open(recipes, encoding="utf-8"):
        if not inside and line.startswith("## "):
            section = line[3:].strip()
        if not inside and re.match(r"^```" + re.escape(lang) + r"\s*$", line):
            inside, current = True, [f"{mark} ---- {section}\n"]
        elif inside and line.startswith("```"):
            inside = False
            blocks.append("".join(current))
        elif inside:
            current.append(line)
    if not blocks:
        sys.exit(f"no ```{lang} blocks in {recipes}")
    with open(out, "w", encoding="utf-8") as f:
        f.write("\n".join(blocks))
    print(f"{len(blocks)} blocks of {lang} from {recipes}")

main()
