#!/usr/bin/env python3
"""Writes the fenced code blocks of one language in a recipes file, in order, as one program: extract_recipes.py LANG RECIPES.md OUT
LANG is the fence's info string (python, julia, javascript, ...). Each block is preceded by a comment naming its section, so that an error points to
the recipe. Of a language in MAIN, whose statements must be in a function, the first block (imports, helper functions) stays in front of it and the
others go in it. scripts/dev/test_lang.sh runs the program in the environment where it built the package."""
import re
import sys

COMMENT = {"python": "#", "julia": "#", "ruby": "#", "r": "#", "javascript": "//", "go": "//", "rust": "//", "java": "//", "csharp": "//",
           "swift": "//", "php": "//", "stata": "*", "matlab": "%", "erlang": "%"}
# the line that opens the function of the program, and those that end it
MAIN = {"rust": ("fn main() -> std::result::Result<(), Box<dyn std::error::Error>> {\n", "Ok(())\n}\n"), "go": ("func main() {\n", "}\n")}

def program(lang, blocks):
    """What Java and PHP want around the blocks; the other languages run them as they are."""
    text = "\n".join(blocks)
    if lang == "php":
        return "<?php\n\nrequire __DIR__ . '/vendor/autoload.php';\n\n" + text
    if lang == "java":
        lines = text.splitlines(keepends=True)
        imports = [line for line in lines if line.startswith("import ")]
        body = [line for line in lines if not line.startswith("import ")]
        return "".join(imports) + "\npublic class Recipes {\n    public static void main(String[] args) throws Exception {\n" + "".join(body) + "    }\n}\n"
    return text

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
    count = len(blocks)
    if lang in MAIN:
        start, end = MAIN[lang]
        blocks = [blocks[0], start, *blocks[1:], end]
    with open(out, "w", encoding="utf-8") as f:
        f.write(program(lang, blocks))
    print(f"{count} blocks of {lang} from {recipes}")

main()
