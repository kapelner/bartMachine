#!/usr/bin/env python3
"""Writes the fenced code blocks of one language in a recipes file, in order, as one program: extract_recipes.py LANG RECIPES.md OUT
LANG is the fence's info string (python, julia, javascript, ...). Each block is preceded by a comment naming its section, so that an error points to
the recipe. Of a language in MAIN, whose statements must be in a function, the first block (imports, helper functions) stays in front of it and the
others go in it. After each block the program prints "RECIPE BLOCK <number> DONE", so that scripts/dev/run_recipes.sh, which runs it, sees whether all of them ran.
It is an error if the file has no blocks of LANG, a numbered section without one, a fence that is never closed, or a block of another language (a misspelled fence
would be left out in silence). The last line printed is "blocks <count>"."""
import os
import re
import sys

COMMENT = {"python": "#", "julia": "#", "ruby": "#", "r": "#", "javascript": "//", "go": "//", "rust": "//", "java": "//", "csharp": "//",
           "swift": "//", "php": "//", "stata": "*", "matlab": "%", "erlang": "%"}
# the line that opens the function of the program, and those that end it
DONE = {"python": 'print("{}", flush=True)', "julia": 'println("{}")', "ruby": 'puts "{}"', "javascript": 'console.log("{}");', "go": 'fmt.Println("{}")',
        "rust": 'println!("{}");', "java": 'System.out.println("{}");', "csharp": 'Console.WriteLine("{}");', "swift": 'print("{}")', "php": 'echo "{}\\n";',
        "stata": 'display "{}"', "matlab": "disp('{}')", "erlang": 'io:format("{}~n").'}
TEXT = {"text"}  # fences that are not code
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
    section, blocks, inside, current, without = "", [], False, [], []
    if not os.path.exists(recipes):
        sys.exit(f"there is no {recipes}")
    for line in open(recipes, encoding="utf-8"):
        if not inside and line.startswith("## "):
            section = line[3:].strip()
            if re.match(r"\d", section):
                without.append(section)
        if not inside and re.match(r"^```" + re.escape(lang) + r"\s*$", line):
            inside, current = True, [f"{mark} ---- {section}\n"]
            without = [s for s in without if s != section]
        elif not inside and line.startswith("```") and line[3:].strip() not in TEXT:
            sys.exit(f"{recipes}: a block that is not {lang}, in the section {section}: {line.strip()}")
        elif inside and line.startswith("```"):
            inside = False
            blocks.append("".join(current))
        elif inside:
            current.append(line)
    if not blocks:
        sys.exit(f"no ```{lang} blocks in {recipes}")
    if inside:
        sys.exit(f"{recipes}: the last block, in the section {section}, has no end")
    if without:
        sys.exit(f"{recipes}: no {lang} block in the section {without[0]}")
    count = len(blocks)
    done = [DONE[lang].format(f"RECIPE BLOCK {i + 1} DONE") + "\n" for i in range(count)]
    if lang in MAIN:
        start, end = MAIN[lang]
        blocks = [blocks[0], start, done[0], *(text for pair in zip(blocks[1:], done[1:]) for text in pair), end]
    else:
        blocks = [text for pair in zip(blocks, done) for text in pair]
    with open(out, "w", encoding="utf-8") as f:
        f.write(program(lang, blocks))
    print(f"{count} blocks of {lang} from {recipes}")
    print(f"blocks {count}")

main()
