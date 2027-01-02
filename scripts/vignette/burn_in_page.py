#!/usr/bin/env python3
"""The page "Can bartMachine tell when its burn-in is over?", one for all 14 languages, made from bindings/vignette/burn-in.src.md.

    python3 scripts/vignette/burn_in_page.py assemble    write R/vignettes/burn-in.Rmd from the source and the languages' vignettes
    python3 scripts/vignette/burn_in_page.py check       fail if that file is not what they give (edited by hand, or assemble not run)

The source has the text and two lines that this script fills in:

    <!-- examples -->    the example in every language, a collapsed block (<details>, which needs no JavaScript) for each, in the order of the
                         site's menu (R/_pkgdown.yml): R's vignette, then those of the menu "Other languages"
    <!-- output -->      what it prints, from R's vignette: once, as the run of every other vignette checks that its numbers are R's

No code is in the source. The example is the block of code of each language's vignette that reads burn_in.csv (R's: that draws X_burn), so the page shows only
code that runs. Left out are the lines that compare the numbers with R's (check(...), # hide).

R/vignettes/burn-in.Rmd is generated: never edit it. Two pages are made from it: articles/burn-in.html of the website, the one address for all languages
(pkgdown), and the vignette R/vignettes/burn-in.html of R's package (build_web_vignette.R). build_web_vignette.R runs assemble first;
`vignette_source.py check` runs check.
"""
import re
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SOURCE = ROOT / "bindings/vignette/burn-in.src.md"
PAGE = ROOT / "R/vignettes/burn-in.Rmd"
SITE = "https://kapelner.github.io/bartMachine/"
NOTE = "<!-- Generated from bindings/vignette/burn-in.src.md by scripts/vignette/burn_in_page.py: edit the source, not this file. -->"
# the folder of a language on the site (R: its article): the file with its code, and how the code is fenced there
VIGNETTES = {
    "articles": ("R/vignettes/bartMachine.Rnw", "r"),
    "python": ("python/docs/vignette.src.md", "python"),
    "javascript": ("javascript/docs/vignette.src.md", "js"),
    "matlab": ("matlab/doc/vignette.src.md", "matlab"),
    "julia": ("julia/docs/src/vignette.md", "@example vignette"),
    "java": ("java/docs/vignette.md", "java"),
    "ruby": ("ruby/guide/vignette.src.md", "ruby"),
    "csharp": ("csharp/docs/vignette.md", "csharp"),
    "rust": ("rust/docs/vignette.md", "rust"),
    "go": ("go/docs/vignette.md", "go"),
    "php": ("php/docs/vignette.md", "php"),
    "stata": ("stata/tests/vignette.src.md", "stata"),
    "erlang": ("erlang/guides/vignette.md", "erlang"),
    "swift": ("swift/Sources/BartMachine/BartMachine.docc/Vignette.md", "swift"),
}
# what pandoc calls a language, where that is not its fence
HIGHLIGHT = {"js": "javascript", "@example vignette": "julia", "csharp": "cs"}


def languages():
    """[(name, folder on the site, address of its vignette)], in the order of the site's menu"""
    menu = (ROOT / "R/_pkgdown.yml").read_text(encoding="utf-8")
    menu = menu[menu.index("    languages:\n"):menu.index("    try:\n")]
    found = [("R", "articles", "articles/bartMachine.html")]
    for name, href in re.findall(r"- text: (.+)\n\s+href: (\S+)", menu):
        found.append((name.strip('"'), href.split("/")[0], href))
    if sorted(folder for _, folder, _ in found) != sorted(VIGNETTES):
        sys.exit("the languages of the site's menu (R/_pkgdown.yml) are not those of VIGNETTES in scripts/vignette/burn_in_page.py")
    return found


def r_example():
    """The code of the example in R's vignette, without the prompts, and its output"""
    text = (ROOT / VIGNETTES["articles"][0]).read_text(encoding="utf-8")
    chunks = re.findall(r"\\begin\{CodeInput\}\n(.*?)\\end\{CodeInput\}\n\\begin\{CodeOutput\}\n(.*?)\\end\{CodeOutput\}", text, re.S)
    chunks = [c for c in chunks if "X_burn <- " in c[0]]
    if len(chunks) != 1:
        sys.exit(f"{VIGNETTES['articles'][0]}: {len(chunks)} blocks draw X_burn, not 1")
    code, output = chunks[0]
    return [re.sub(r"^(R> |\+)", "", line) for line in code.rstrip("\n").split("\n")], output.rstrip("\n").split("\n")


def example(folder):
    """The lines of the example in a language's vignette"""
    if folder == "articles":
        return r_example()[0]
    path, fence = VIGNETTES[folder]
    blocks = re.findall(rf"^```{re.escape(fence)}\n(.*?)^```$", (ROOT / path).read_text(encoding="utf-8"), re.S | re.M)
    blocks = [b for b in blocks if "burn_in.csv" in b]
    if len(blocks) != 1:
        sys.exit(f"{path}: {len(blocks)} blocks of code read burn_in.csv, not 1")
    return [line for line in blocks[0].rstrip("\n").split("\n") if not re.match(r"\s*check\(", line) and not line.endswith("# hide")]


def details(name, folder, href):
    fence = VIGNETTES[folder][1]
    return ["<details>", f"<summary>{name}</summary>", "", "``` " + HIGHLIGHT.get(fence, fence), *example(folder), "```", "",
            f"From [the vignette of {name}]({SITE}{href}).", "", "</details>", ""]


def page():
    lines = []
    source = SOURCE.read_text(encoding="utf-8").rstrip("\n").split("\n")
    for marker in ("<!-- examples -->", "<!-- output -->"):
        if source.count(marker) != 1:
            sys.exit(f"{SOURCE.name} must have the line {marker} once")
    for line in source:
        if line == "<!-- examples -->":
            for language in languages():
                lines += details(*language)
            lines.pop()
        elif line == "<!-- output -->":
            lines += ["```", *r_example()[1], "```"]
        else:
            lines.append(line)
    end = lines.index("---", 1) + 1  # after the YAML header
    return "\n".join(lines[:end] + ["", NOTE] + lines[end:]) + "\n"


def main():
    if sys.argv[1:] not in (["assemble"], ["check"]):
        sys.exit(__doc__)
    text = page()
    same = PAGE.exists() and PAGE.read_text(encoding="utf-8") == text
    if sys.argv[1] == "check":
        if not same:
            sys.exit(f"RESULT burn-in-page fail: {PAGE.relative_to(ROOT)} is not what {SOURCE.relative_to(ROOT)} and the vignettes give "
                     "(edited by hand, or scripts/vignette/burn_in_page.py assemble not run)")
        print("RESULT burn-in-page ok")
    elif not same:
        PAGE.write_text(text, encoding="utf-8")
        print(f"wrote {PAGE.relative_to(ROOT)}")


if __name__ == "__main__":
    main()
