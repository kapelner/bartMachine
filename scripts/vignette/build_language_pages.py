#!/usr/bin/env python3
"""Puts the vignette of every language's package on the pkgdown site, next to R's.

    python3 scripts/vignette/build_language_pages.py [--sources DIR] [SITE]     (SITE defaults to bartMachine/docs)

With --sources DIR, every page source and its figures are read from DIR, at their paths in the repository, instead of from the checkout:
on GitHub, DIR holds the vignettes that .github/workflows/language-vignettes.yml has just run again, so a page is never older than the
code; a language whose vignette did not run (no files in DIR) gets no page, never the committed one.

Each language gets SITE/<language>/index.html (and theory.html where its formulas are in a page of their own), made with pandoc from the
language's own vignette, inside the frame of the site's own page of R's vignette (SITE/articles/bartMachine.html, which pkgdown must have built
first): the same style sheets, menu, table of contents, MathJax and footer, so that every vignette looks alike. The pages
are generated: never edit them; edit the language's vignette. Figures are copied next to the pages; links to other files of the repository
point to GitHub. Julia's page is its Documenter manual, which julia-docs.yml deploys and pkgdown.yaml copies into SITE/julia/ on GitHub;
locally it is left out. The "Languages" menu of the site (bartMachine/_pkgdown.yml) links these pages.

Run by pkgdown.yaml after building the site (build_site empties SITE first), and locally at the end of build_web_vignette.R, so that the
local site never lags behind the vignettes. Needs pandoc (3 or later).
"""
import html
import os
import re
import shutil
import subprocess
import sys
from pathlib import Path
from urllib.parse import urlsplit

ROOT = Path(__file__).resolve().parents[2]
SOURCES = ROOT  # where the page sources are read: the checkout, or with --sources DIR the vignettes just built (on GitHub)
GITHUB = "https://github.com/kapelner/bartMachine/blob/HEAD/"

# language folder on the site, its name, and its pages: (source in the repository, page on the site)
LANGUAGES = [
    ("python", "Python", [("python/docs/vignette.ipynb", "index.html")]),
    ("javascript", "JavaScript", [("javascript/docs/vignette.md", "index.html"), ("javascript/docs/vignette_theory.md", "theory.html")]),
    ("matlab", "MATLAB and Octave", [("matlab/html/Vignette.html", "index.html")]),
    ("java", "Java", [("java/docs/vignette.md", "index.html")]),
    ("ruby", "Ruby", [("ruby/guide/vignette.md", "index.html"), ("ruby/guide/vignette_theory.md", "theory.html")]),
    ("csharp", "C#", [("csharp/docs/vignette.md", "index.html")]),
    ("rust", "Rust", [("rust/docs/vignette.md", "index.html")]),
    ("go", "Go", [("go/docs/vignette.md", "index.html")]),
    ("php", "PHP", [("php/docs/vignette.md", "index.html")]),
    # Stata's vignette is the help file bartmachine_vignette.sthlp (SMCL, which pandoc cannot read): the page is its theory, which links it
    ("stata", "Stata", [("stata/bartmachine_vignette_theory.md", "index.html")]),
    ("erlang", "Erlang and Elixir", [("erlang/guides/vignette.md", "index.html")]),
    # Swift's theory: the tracked original (bindings/vignette/make_theory.py) of the git-ignored copy swift/docs/theory.md that it links
    ("swift", "Swift", [("swift/Sources/BartMachine/BartMachine.docc/Vignette.md", "index.html"), ("bindings/vignette/theory.md", "theory.html")]),
]
# other names of a page's source that the vignettes link to (absolute links to GitHub, or copies of the source)
ALIASES = {
    "swift": {"swift/docs/theory.md": "bindings/vignette/theory.md"},
}

HREF = re.compile(r'(<a\s[^>]*?href=")([^"]*)(")', re.I)
SRC = re.compile(r'(<img\s[^>]*?src=")([^"]*)(")', re.I)


def is_relative(url):
    parts = urlsplit(url)
    return not parts.scheme and not parts.netloc and not url.startswith(("#", "/", "data:", "mailto:"))


def rewrite(page_html, source, folder, pages, out_dir):
    """Points links to the language's other pages, or to GitHub, and copies the figures next to the page."""
    source_dir = (SOURCES / source).parent
    page_of = {(SOURCES / s).resolve(): p for s, p in pages}
    for alias, original in ALIASES.get(folder, {}).items():
        if (SOURCES / original).resolve() in page_of:
            page_of[(SOURCES / alias).resolve()] = page_of[(SOURCES / original).resolve()]

    def href(m):
        if 'class="site"' in m.group(1):  # the banner's links to the site's own pages
            return m.group(0)
        url = html.unescape(m.group(2))
        github = re.match(r"https://github\.com/kapelner/bartMachine/blob/[^/]+/(.*)$", url)
        if github:  # a link to a file of the repository on GitHub: to the page made of it, if there is one
            path, _, fragment = github.group(1).partition("#")
            target = (SOURCES / path).resolve()
            if target not in page_of:
                return m.group(0)
            return m.group(1) + html.escape(page_of[target] + ("#" + fragment if fragment else "")) + m.group(3)
        if not is_relative(url):
            return m.group(0)
        path, _, fragment = url.partition("#")
        target = (source_dir / path).resolve()
        if target in page_of:
            new = page_of[target]
        else:
            for base in (SOURCES, ROOT):
                try:
                    new = GITHUB + target.relative_to(base.resolve()).as_posix()
                    break
                except ValueError:
                    continue
            else:  # outside the repository: leave it
                return m.group(0)
        return m.group(1) + html.escape(new + ("#" + fragment if fragment else "")) + m.group(3)

    def src(m):
        url = html.unescape(m.group(2))
        if not is_relative(url) or (out_dir / url).is_file():  # (already next to the page: the notebook's extracted figures)
            return m.group(0)
        figure = (source_dir / url).resolve()
        if not figure.is_file() and (source_dir / "Resources" / url).is_file():  # a DocC catalog (Swift) keeps them in Resources/
            figure = (source_dir / "Resources" / url).resolve()
        if not figure.is_file():  # left as it is, with a warning: one figure must not stop the site
            print(f"warning: {source}: figure {url} not found", file=sys.stderr)
            return m.group(0)
        copy = (out_dir / url).resolve()
        if out_dir.resolve() not in copy.parents:  # a figure outside the language's folder: keep its name only
            url = "figures/" + figure.name
            copy = out_dir / url
        copy.parent.mkdir(parents=True, exist_ok=True)
        shutil.copyfile(figure, copy)
        shrink(copy)
        return m.group(1) + html.escape(url) + m.group(3)

    return SRC.sub(src, HREF.sub(href, page_html))


def shrink(png):
    """A large PNG becomes a 256-colour palette PNG on the site (as R's figures are, scripts/vignette/quantize_png.py); the source keeps its own."""
    if png.suffix.lower() != ".png" or png.stat().st_size < 300_000:
        return
    try:
        from PIL import Image
    except ImportError:
        return
    with Image.open(png) as im:
        if im.mode == "P":
            return
        quantized = im.convert("RGB").quantize(colors=256, method=Image.Quantize.MEDIANCUT, dither=Image.Dither.NONE)
    quantized.save(png, optimize=True)


def banner(name, source, other_pages):
    links = "".join(f' · <a class="site" href="{p}">{"formulas" if p == "theory.html" else "vignette"}</a>' for p in other_pages)
    return (f'<p>The vignette of the {name} package of bartMachine; '
            f'<a class="site" href="../articles/bartMachine.html">R\'s vignette</a> is the original{links}.</p>\n')


def frame(site):
    """The site's page of R's vignette without its content: (what comes before the content, what comes after), with __TITLE__ and __SOURCE__."""
    article = site / "articles" / "bartMachine.html"
    if not article.is_file():
        sys.exit(f"{article} is missing: build the pkgdown site first (scripts/vignette/build_web_vignette.R), whose frame the pages use")
    page = article.read_text(encoding="utf-8")
    start, content, end = page.index("<body>"), re.search(r'<main id="main"[^>]*>', page).end(), page.index("</main>")
    head = re.sub(r"<title>.*?</title>", "<title>__TITLE__ • bartMachine</title>", page[:start], count=1, flags=re.S)
    head = re.sub(r'<meta (?:property="og:|name="(?:description|twitter:))[^>]*>', "", head)  # what describes R's vignette
    # pkgdown sets window.MathJax after MathJax's script, which replaces the running MathJax by its settings: the extensions that MathJax loads when
    # a formula needs them (\\boldsymbol, in the theory) then fail. The settings go before the script
    head, moved = re.subn(r'(<script src="[^"]*mathjax[^>]*></script>)(<script>\s*window\.MathJax = .*?</script>)', r"\2\1", head, count=1, flags=re.S)
    if not moved and "mathjax" in head.lower():
        print("warning: MathJax's settings were not found in pkgdown's page: check that \\boldsymbol shows", file=sys.stderr)
    menu = page[start:content].replace('<li class="active nav-item">', '<li class="nav-item">')
    menu = re.sub(r'<li class="nav-item dropdown">(?=\s*<button[^>]*id="dropdown-other-languages")', '<li class="active nav-item dropdown">', menu)
    header = ('<div class="page-header">\n      <img src="../logo.png" class="logo" alt=""><h1>__TITLE__</h1>\n'
              '      <small class="dont-index">Source: <a href="' + GITHUB + '__SOURCE__" class="external-link"><code>__SOURCE__</code></a></small>\n    </div>\n')
    return head + menu + header, page[end:]


def published_by_matlab(page_html):
    """The title and the content of a page of MATLAB's publish(), with its colours of code as pandoc's classes, which the site's style knows."""
    body = page_html[page_html.index("<body>") + len("<body>"):page_html.index("</body>")]
    body = re.sub(r"<!--\s*##### SOURCE BEGIN #####.*?-->", "", body, flags=re.S)
    title = re.search(r"<h1>(.*?)</h1>", body, re.S)
    body = body[:title.start()] + body[title.end():]
    body = re.sub(r"<!--introduction-->|<!--/introduction-->", "", body)
    body = re.sub(r"<h2>Contents</h2>\s*<div>\s*<ul>.*?</ul>\s*</div>", "", body, count=1, flags=re.S)  # the site has its own table of contents
    for matlab, pandoc in (("keyword", "kw"), ("comment", "co"), ("string", "st")):
        body = body.replace(f'<span class="{matlab}">', f'<span class="{pandoc}">')
    body = re.sub(r'<pre class="codeinput">(.*?)</pre>', r'<pre class="sourceCode matlab"><code class="sourceCode matlab">\1</code></pre>', body, flags=re.S)
    return re.sub(r"<[^>]+>", "", title.group(1)).strip(), body


def level_1_headings(path):
    if path.suffix == ".ipynb":
        import json
        cells = json.loads(path.read_text(encoding="utf-8"))["cells"]
        lines = [line for c in cells if c["cell_type"] == "markdown" for line in "".join(c["source"]).splitlines()]
    else:
        lines = path.read_text(encoding="utf-8").splitlines()
    headings, fenced = [], False
    for line in lines:
        if line.startswith("```"):
            fenced = not fenced
        elif not fenced and line.startswith("# "):
            headings.append(line[2:].strip())
    return headings


# after the comment line of a Markdown vignette, or in a notebook's code cell tagged "helper" (python/docs/make_vignette.py tags it): the block
HELPER = re.compile(r'(<!-- helper -->|<div[^>]*class="cell code"[^>]*data-tags="[^"]*helper[^"]*"[^>]*>)\s*'
                    r'(<div class="sourceCode".*?</pre>\s*</div>|<pre.*?</pre>)', re.S)


def collapse_helpers(page_html):
    """A code block after a line <!-- helper --> of the vignette (code a reader needs only to run the program: reading the data, printing as R
    does) is shown collapsed, under "Show helpers"; the vignette's source and its test keep it."""
    def wrap(m):
        lines = m.group(2).count("\n") + 1
        return ((m.group(1) if m.group(1).startswith("<div") else "") + '<details class="helpers"><summary>Show helpers (' + str(lines)
                + " lines: reading the data, printing as R does)</summary>\n" + m.group(2) + "\n</details>")
    return HELPER.sub(wrap, page_html)


def render(source, out_page, folder, name, pages, site):
    out_dir = site / folder
    src_path = SOURCES / source
    before = banner(name, source, [p for s, p in pages if p != out_page])
    if src_path.suffix == ".html":  # MATLAB's published vignette is already a page
        title, content = published_by_matlab(src_path.read_text(encoding="utf-8"))
    else:
        # R's page has its title as the only level-1 heading and its sections at level 2. A vignette with one level-1 heading is like that; with
        # several (the first being its title, or none for the formulas) its headings move down a level
        first_level_1 = level_1_headings(src_path)
        has_title = len(first_level_1) == 1 or (first_level_1 and "vignette" in first_level_1[0].lower())
        title = first_level_1[0] if has_title else f"bartMachine in {name}: the vignette's formulas"
        command = ["pandoc", str(src_path), "--from", "ipynb" if src_path.suffix == ".ipynb" else "gfm+tex_math_dollars", "--to", "html5", "--mathjax"]
        if len(first_level_1) > 1:
            command.append("--shift-heading-level-by=1")
        if src_path.suffix == ".ipynb":  # the notebook's figures are inside it: write them to files next to the page
            command += ["--extract-media", str(out_dir / "media")]
        content = subprocess.run(command, check=True, cwd=src_path.parent, capture_output=True, text=True, encoding="utf-8").stdout
        content = content.replace(str(out_dir) + "/", "")  # pandoc wrote absolute paths of the extracted figures
        if has_title:  # the title is in the frame
            level = 2 if len(first_level_1) > 1 else 1
            heading = re.search(rf"<h{level}[^>]*>(.*?)</h{level}>", content, re.S)
            title, content = heading.group(1), content[:heading.start()] + content[heading.end():]
        content = re.sub(r"<table(?![^>]*class=)", '<table class="table"', content)
    content = collapse_helpers(rewrite(before + content, source, folder, pages, out_dir))
    top, bottom = frame(site)
    plain_title = re.sub(r"<[^>]+>", "", title)
    top = top.replace("<title>__TITLE__", "<title>" + plain_title, 1).replace("__TITLE__", title)
    top = top.replace("__SOURCE__", "matlab/doc/Vignette.m" if src_path.suffix == ".html" else source)  # (what publish() made its page from)
    page_html = top + content + bottom
    page_html = page_html.replace("<head>", "<head>\n<!-- Generated from " + source + " by scripts/vignette/build_language_pages.py. Do not edit. -->", 1)
    (out_dir / out_page).write_text(page_html, encoding="utf-8")


def main():
    global SOURCES
    args = sys.argv[1:]
    if "--sources" in args:  # read the vignettes from DIR (the artifacts of language-vignettes.yml, at their repository paths) only
        i = args.index("--sources")
        SOURCES = Path(args[i + 1]).resolve()
        del args[i : i + 2]
    site = Path(args[0]).resolve() if args else ROOT / "bartMachine" / "docs"
    if shutil.which("pandoc") is None:
        sys.exit("pandoc is not installed")
    for folder, name, pages in LANGUAGES:
        out_dir = site / folder
        shutil.rmtree(out_dir, ignore_errors=True)
        out_dir.mkdir(parents=True)
        # a source that is missing (a generated file not in this checkout) is skipped with a warning: one language must not stop the site
        present = [(s, p) for s, p in pages if (SOURCES / s).is_file()]
        for s, p in pages:
            if (SOURCES / s).is_file():
                continue
            note = f"{s} is missing: no {folder}/{p}"
            # on GitHub, an annotation on the run's page (its vignette job failed, or uploaded nothing)
            print(f"::warning title=No {name} vignette page::{note}" if os.environ.get("GITHUB_ACTIONS") else f"warning: {note}", file=sys.stderr)
        for source, out_page in present:
            render(source, out_page, folder, name, present, site)
        if present:
            print(f"wrote {os.path.relpath(out_dir, ROOT)}/ ({', '.join(p for _, p in present)})")
        else:
            shutil.rmtree(out_dir)


if __name__ == "__main__":
    main()
