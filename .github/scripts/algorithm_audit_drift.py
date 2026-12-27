#!/usr/bin/env python3
"""Algorithm-audit drift check (stdlib only; read-only; never builds the package).

Ported from the EDI package (github.com/kapelner/EDI, 2026-12-17). Dates, owner decisions and run
numbers in the comments of the algorithm_audit_*.py scripts are EDI's: they say why the code is so.

Four checks, one markdown report:
  1. comparator versions  -- CRAN version vs metadata/algorithms/comparator_versions.json
  2. kernel drift         -- git log per audit row since the row's `reviewed` date
  3. roadmap              -- every research finding has a decision, and every finding that ROADMAP.md or
                             FINISHED.md cites exists and was not rejected
  4. algorithm inventory  -- metadata/algorithms/algorithm_inventory.csv, the single source of truth for
                             which algorithms bartMachine implements and where: every bartMachine/src and
                             bartMachine/R file is inventoried or exempt, every entry's file and symbol still
                             exist, and every entry cites reference URLs that still resolve

Usage:
  algorithm_audit_drift.py [--out report.md] [--offline]   # run the checks
  algorithm_audit_drift.py --release-gate                  # pre-release: exit 1 if a row is past its max age
  algorithm_audit_drift.py --snapshot                      # rewrite comparator_versions.json from CRAN now
  algorithm_audit_drift.py --currency-context 60 --out ctx.json
      # JSON for the research workflow: functions added in the last N days that the inventory
      # lacks, and inventory entries whose file changed in that window

Exit code is always 0 on a completed run; the report's first line is `FLAGGED` or `CLEAN`.
See metadata/algorithms/README.md.
"""
import argparse
import csv
import datetime
import fnmatch
import html
import time
import json
import re
import subprocess
import sys
import urllib.error
import urllib.parse
import urllib.request
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
META = ROOT / "metadata" / "algorithms"
PLANS = [ROOT / "ROADMAP.md", ROOT / "FINISHED.md"]
ROW_MAP = META / "algorithm_audit_row_map.json"
PINS = META / "comparator_versions.json"
INVENTORY = META / "algorithm_inventory.csv"
RESEARCH_LOG = META / "research_log.json"
TAXONOMY = META / "algorithm_taxonomy.json"
TRIAGE = META / "research_triage.csv"
TRIAGE_COLS = ["finding_id", "run", "problem_id", "finding", "decision", "status", "reason",
               "todo", "revisit", "decided"]
TRIAGE_DECISIONS = {"reject", "defer", "investigate", "adopt"}
TODO_REF = re.compile(r"^v\d+\.\d+\.\d+$")  # the release whose section of ROADMAP.md has the item, e.g. v2.2.0
FINDING_CITED = re.compile(r"`([a-z0-9-]+#[A-Za-z0-9-]+\.\d+)`")  # how ROADMAP.md and FINISHED.md cite a finding
REFERENCES = META / "algorithm_references.csv"
SRC_DIR = ROOT / "bartMachine" / "src"
R_DIR = ROOT / "bartMachine" / "R"
DESCRIPTION = ROOT / "bartMachine" / "DESCRIPTION"

# Comparators the audit's verdicts lean on, whether or not DESCRIPTION lists them.
EXTRA_COMPARATORS = ["BART", "dbarts", "flexBART", "stochtree", "SoftBart", "BayesTree", "bartCause",
                     "stan4bart", "ranger", "xgboost", "lightgbm", "RcppZiggurat"]
BASE_PKGS = {"R", "base", "methods", "stats", "utils", "parallel", "tools", "graphics",
             "grDevices", "datasets", "grid", "splines", "stats4", "compiler", "tcltk"}
NEWS_KEYWORDS = re.compile(
    r"default|algorithm|\btie|quadrature|convergen|optimi[sz]|starting value|"
    r"deprecat|breaking|incompatible|behaviou?r|numerical|accuracy|bug", re.I)
MAX_NEWS_LINES = 8
MAX_COMMITS = 8
MAX_FETCH_ERRORS = 3  # more network failures than this and check 1 is not trustworthy


CRAN = "https://cran.r-project.org"


def canonical_cran_url(url):
    """CRAN material at its canonical host, cran.r-project.org (owner, 2026-11-16).

    Mirrors serve CRAN's own paths (`.../web/packages/<pkg>/...`, `.../src/contrib/...`) under
    another host, so those paths move to cran.r-project.org unchanged. rdrr.io and CRAN's
    read-only GitHub mirror (github.com/cran/<pkg>) have no path equivalent and map to the
    package page. Anything else is returned unchanged."""
    parsed = urllib.parse.urlsplit(url.strip())
    host, path = parsed.netloc.lower(), parsed.path
    if host == "cran.r-project.org":
        return urllib.parse.urlunsplit(("https", host) + tuple(parsed)[2:])
    for marker in ("/web/packages/", "/src/contrib/", "/web/views/"):
        if marker in path:
            return CRAN + marker + path.split(marker, 1)[1] + (f"#{parsed.fragment}" if parsed.fragment else "")
    if host == "rdrr.io" and path.startswith("/cran/") and len(path.split("/")) > 2:
        return f"{CRAN}/package={path.split('/')[2]}"
    if host == "github.com" and path.startswith("/cran/") and len(path.split("/")) > 2:
        return f"{CRAN}/package={path.split('/')[2]}"
    if parsed.query.startswith("package=") or "/package=" in path:
        pkg = (parsed.query or path).split("package=", 1)[1].split("&")[0].strip("/")
        if host.endswith("r-project.org") or "cran" in host:
            return f"{CRAN}/package={pkg}"
    return url


DOI_RE = re.compile(r"\b(10\.\d{4,9}/[^\s\"<>?#]+)", re.I)


def doi_of(url):
    """The DOI in a URL (doi.org links, and publisher URLs that embed it), else None."""
    m = DOI_RE.search(urllib.parse.unquote(url))
    if not m:
        return None
    doi = m.group(1).rstrip(".,;)")
    # publisher URL suffixes that are not part of the DOI (Project Euclid ".full", "/abstract", ...)
    doi = re.sub(r"(\.full|\.short|\.pdf|/full|/abstract|/pdf|/epdf|/meta)+$", "", doi, flags=re.I)
    return doi.lower()


def pick_open_copies(work):
    """Open copies of a paper from an OpenAlex work record, best first: arXiv, then bioRxiv /
    medRxiv, then PubMed Central / Europe PMC. Publisher pages are never returned: they are what
    blocks automated access (owner, 2026-11-16: prefer preprint servers)."""
    ranked = []
    for loc in work.get("locations", []):
        url = loc.get("landing_page_url") or ""
        if not (loc.get("is_oa") and url):
            continue
        host = urllib.parse.urlsplit(url).netloc.lower()
        d = doi_of(url) or ""
        if "arxiv.org" in host or d.startswith("10.48550/arxiv."):
            arxiv_id = (d.split("arxiv.", 1)[1] if d.startswith("10.48550/")
                        else urllib.parse.urlsplit(url).path.split("/", 2)[-1])  # abs/<id> or pdf/<id>
            arxiv_id = re.sub(r"\.pdf$", "", arxiv_id, flags=re.I)
            ranked.append((0, f"https://arxiv.org/abs/{arxiv_id}"))
        elif d.startswith("10.1101/") or "biorxiv.org" in host or "medrxiv.org" in host:
            ranked.append((1, url))
        elif "ncbi.nlm.nih.gov/pmc" in url or "pmc.ncbi.nlm.nih.gov" in host or "europepmc.org" in host:
            ranked.append((2, url))
    seen, out = set(), []
    for _, url in sorted(ranked):
        if url not in seen:
            seen.add(url)
            out.append(url)
    return out


class LookupFailed(Exception):
    """A lookup could not be completed (network, rate limit); not the same as 'not found'."""


def _get_with_retry(url, tries=4, pause=2.0):
    """http_get, retrying 429 / 5xx / network errors with backoff (2, 4, 8 s). Raises
    urllib.error.HTTPError for a definitive 4xx answer, LookupFailed if it never gets one."""
    for k in range(tries):
        try:
            return http_get(url)
        except urllib.error.HTTPError as e:
            if e.code != 429 and e.code < 500:
                raise
        except (urllib.error.URLError, OSError):
            pass
        time.sleep(pause * 2 ** k)
    raise LookupFailed(url)


def openalex_work(doi):
    """OpenAlex's record for a DOI (no key needed); None if OpenAlex has no record (404).
    Raises LookupFailed when OpenAlex could not be reached (seen in run 43925959437: about 100
    lookups in one job were rate-limited and silently looked like 'no open copy')."""
    time.sleep(0.2)  # stay well under OpenAlex's request rate
    try:
        return json.loads(_get_with_retry("https://api.openalex.org/works/doi:"
                                          + urllib.parse.quote(doi, safe="/")))
    except urllib.error.HTTPError as e:
        if e.code == 404:
            return None
        raise LookupFailed(f"OpenAlex HTTP {e.code}")
    except ValueError as e:
        raise LookupFailed(f"OpenAlex bad JSON: {e}")


def publisher_reachable(doi):
    """True if the DOI's publisher page loads for an automated client (follows doi.org's
    redirect); False on 401/403/451, other HTTP errors, or network failure."""
    try:
        _get_with_retry(f"https://doi.org/{urllib.parse.quote(doi, safe='/')}", tries=2)
        return True
    except (urllib.error.URLError, OSError, ValueError, LookupFailed):
        return False


def doi_access(doi, reachable=publisher_reachable, work_of=openalex_work):
    """Publisher first, OpenAlex as the fallback (owner, 2026-11-16).

    Returns (status, open_copies). status is "publisher" when the publisher page loads and the
    published version is open (OpenAlex marks it open, or has no record); then no copies are
    needed. Otherwise it is "blocked" (the page did not load) or "closed" (it loads but OpenAlex
    marks the published version closed, i.e. a paywall), and open_copies lists preprint / PMC
    copies from OpenAlex, best first (possibly empty)."""
    if doi.lower().startswith("10.48550/arxiv."):
        return "publisher", []  # an arXiv DOI is itself the open copy; never fetch arXiv for it
    ok = reachable(doi)
    try:
        work = work_of(doi)
    except LookupFailed:
        if ok:
            return "publisher", []  # page loads; openness unconfirmed, keep the DOI link
        return "lookup_failed", []
    primary = (work or {}).get("primary_location") or {}
    if ok and (work is None or primary.get("is_oa", True)):
        return "publisher", []
    return ("blocked" if not ok else "closed"), (pick_open_copies(work) if work else [])


def open_copies(doi):
    """Open copies for a DOI whose publisher version is not usable; [] when the publisher is."""
    return doi_access(doi)[1]


def http_get(url, timeout=20):
    req = urllib.request.Request(url, headers={"User-Agent": "algorithm-audit-drift"})
    with urllib.request.urlopen(req, timeout=timeout) as r:
        return r.read().decode("utf-8", "replace")


def description_packages():
    text = DESCRIPTION.read_text()
    pkgs = set()
    for field in ("Imports", "Suggests", "Depends", "LinkingTo"):
        m = re.search(rf"^{field}:\s*((?:.+\n?)(?:[ \t]+.+\n?)*)", text, re.M)
        if not m:
            continue
        for item in m.group(1).split(","):
            name = re.split(r"[\s(]", item.strip(), maxsplit=1)[0]
            if name and name not in BASE_PKGS:
                pkgs.add(name)
    return pkgs


def cran_version(pkg):
    """CRAN version, None if the package is not on CRAN (404); raises on any other failure."""
    last = None
    for _ in range(2):  # one retry for transient errors
        try:
            return json.loads(http_get(f"https://crandb.r-pkg.org/{pkg}"))["Version"]
        except urllib.error.HTTPError as e:
            if e.code == 404:
                return None
            last = e
        except (urllib.error.URLError, OSError, KeyError, ValueError) as e:
            last = e
    raise last


def news_items(page):
    """CRAN's rendered NEWS HTML -> list of (kind, text): "head" for a heading, "item" for a
    bullet or paragraph. Wrapped lines are joined, so each item is one whole entry."""
    page = re.sub(r"<(script|style|head)\b.*?</\1>", "", page, flags=re.S | re.I)
    out = []
    for m in re.finditer(r"<(h[1-6]|li|p)\b[^>]*>(.*?)(?=<(?:/?h[1-6]|li|/li|p|/p|/ul|/ol|ul|ol)\b)",
                         page, flags=re.S | re.I):
        text = " ".join(html.unescape(re.sub(r"<[^>]+>", " ", m.group(2))).split())
        if text:
            out.append(("head" if m.group(1).lower().startswith("h") else "item", text))
    return out


def news_since(pkg, pinned):
    """Keyword-matching NEWS entries newer than the pinned version's heading; None if CRAN
    publishes no NEWS for the package. CRAN renders NEWS as HTML at news/news.html (NEWS.md
    packages) or news.html (NEWS.Rd packages); the raw NEWS/NEWS.md files are not served."""
    page = None
    for name in ("news/news.html", "news.html"):
        try:
            page = http_get(f"https://cran.r-project.org/web/packages/{pkg}/{name}")
            break
        except (urllib.error.URLError, OSError):
            continue
    if page is None:
        return None
    return filter_news(news_items(page), pinned)


def filter_news(items, pinned):
    """Entries above the first heading naming `pinned` (as a whole version token) that match
    NEWS_KEYWORDS, each capped at 300 characters."""
    token = re.compile(rf"(?<![\w.-]){re.escape(pinned)}(?![\w-]|\.\d)")
    cut = next((i for i, (kind, t) in enumerate(items) if kind == "head" and token.search(t)), None)
    note = []
    if cut is None:  # pinned heading not found: say so instead of dumping the whole history
        note, cut = [f"(no NEWS heading for the pinned {pinned}; newest entries shown)"], 40
    hits = [t if len(t) <= 300 else t[:297] + "..."
            for kind, t in items[:cut] if kind == "item" and NEWS_KEYWORDS.search(t)]
    return note + hits[:MAX_NEWS_LINES]


def check_versions(offline):
    out = {"changed": [], "unpinned": [], "not_on_cran": [], "errors": [], "skipped": offline}
    if offline:
        return out
    pins = json.loads(PINS.read_text()).get("packages", {}) if PINS.exists() else {}
    for pkg in sorted(description_packages() | set(EXTRA_COMPARATORS)):
        try:
            now = cran_version(pkg)
        except (urllib.error.URLError, OSError, KeyError, ValueError):
            out["errors"].append(pkg)  # network/server failure, not "absent"
            continue
        if now is None:
            out["not_on_cran"].append(pkg)
            continue
        pinned = pins.get(pkg)
        if pinned is None:
            out["unpinned"].append((pkg, now))
        elif pinned != now:
            out["changed"].append((pkg, pinned, now, news_since(pkg, pinned)))
    return out


def git(*args):
    return subprocess.run(["git", "-C", str(ROOT), *args], capture_output=True,
                          text=True, check=False).stdout


def load_inventory():
    with INVENTORY.open(newline="") as fh:
        return list(csv.DictReader(fh))


def load_references():
    with REFERENCES.open(newline="") as fh:
        return list(csv.DictReader(fh))


def entry_rows(entry):
    """Audit-row letters of an inventory entry: "A + Z" -> ["A", "Z"]."""
    return [r.strip() for r in entry["audit_row"].split("+") if r.strip()]


def row_files(inventory):
    """Audit row -> files whose change re-opens it (the inventory's `watch` column)."""
    out = {}
    for e in inventory:
        for r in e.get("watch", "").split():
            out.setdefault(r, set()).add(e["file"])
    return {r: sorted(f) for r, f in out.items()}


def source_files():
    """Every algorithm-bearing source file: git-tracked bartMachine/src/*.cpp|*.h and bartMachine/R/*.R.
    Build outputs are untracked,
    so a local build and CI's fresh checkout see the same set."""
    tracked = git("ls-files", "--", str(SRC_DIR.relative_to(ROOT)),
                  str(R_DIR.relative_to(ROOT))).split()
    if not tracked:  # not a git checkout (e.g. the planted-fixture tests): use the directory
        tracked = [str(p.relative_to(ROOT)) for d in (SRC_DIR, R_DIR) for p in d.iterdir()]
    return sorted(f for f in tracked
                  if (f.startswith(str(SRC_DIR.relative_to(ROOT)) + "/") and f.endswith((".cpp", ".h")))
                  or (f.startswith(str(R_DIR.relative_to(ROOT)) + "/") and f.endswith(".R")))


def check_kernels():
    cfg = json.loads(ROW_MAP.read_text())
    rows = cfg["rows"]
    watched = row_files(load_inventory())
    max_age = cfg.get("max_age_days", 180)
    out = {"drifted": [], "stale": [], "max_age": max_age}
    today = datetime.date.today()
    for key, row in rows.items():
        age = (today - datetime.date.fromisoformat(row["reviewed"])).days
        if age > max_age:
            out["stale"].append((key, row["title"], row["reviewed"], age))
        existing = [f for f in watched.get(key, []) if (ROOT / f).exists()]
        if not existing:
            continue
        # `reviewed` covers that whole day: commits made earlier that day were part of the review
        log = git("log", f"--since={row['reviewed']} 23:59:59", "--format=%h %ad %s",
                  "--date=short", "--", *existing).strip().splitlines()
        if log:
            out["drifted"].append((key, row["title"], row["reviewed"], log))
    return out


def check_inventory(offline):
    """Check 4: the inventory is complete, current, and every entry is referenced."""
    cfg = json.loads(ROW_MAP.read_text())
    inv, refs = load_inventory(), load_references()
    out = {"uncovered": [], "stale_exempt": [], "exempt_inventoried": [], "unwatched_row": [],
           "bad_file": [], "bad_symbol": [], "bad_row": [], "bad_taxonomy_id": [], "bad_triage": [],
           "triage_due": [],
           "unused_taxonomy": [], "taxonomy_terms": [],
           "no_refs": [], "unknown_ref": [], "orphan_ref": [], "dead_ref": [], "ref_errors": [],
           "entries": len(inv), "refs": len(refs), "skipped": offline}
    # Coverage: every source file is inventoried or matches an exempt pattern.
    files = source_files()
    patterns = list(cfg.get("exempt", {}))  # {path or glob: reason}
    inventoried = {e["file"] for e in inv}
    out["uncovered"] = [f for f in files if f not in inventoried
                        and not any(fnmatch.fnmatch(f, pat) for pat in patterns)]
    out["stale_exempt"] = [pat for pat in patterns
                           if not any(fnmatch.fnmatch(f, pat) for f in files)]
    out["exempt_inventoried"] = sorted(f for f in inventoried
                                       if any(fnmatch.fnmatch(f, pat) for pat in patterns))
    watched = row_files(inv)
    out["unwatched_row"] = [r for r in cfg["rows"] if r not in watched]
    # Each entry: file exists, symbol still in it, rows exist, refs present and known.
    known = {r["url"] for r in refs}
    used = set()
    taxonomy = load_taxonomy()
    probs, meths = taxonomy.get("problems", {}), taxonomy.get("methods", {})
    used_p, used_m = set(), set()
    text_cache = {}
    for i, e in enumerate(inv, start=2):  # line 1 is the header
        where = f"line {i}: `{e['file']}` `{e['symbol']}`"
        path = ROOT / e["file"]
        if not path.is_file():
            out["bad_file"].append(where)
            continue
        if e["symbol"]:
            text = text_cache.setdefault(e["file"], path.read_text(errors="replace"))
            if e["symbol"] not in text:
                out["bad_symbol"].append(where)
        bad = [r for r in entry_rows(e) + e.get("watch", "").split() if r not in cfg["rows"]]
        if bad or not entry_rows(e):
            out["bad_row"].append(f"{where}: audit_row `{e['audit_row']}` watch `{e['watch']}`")
        pid, mid = e.get("problem_id", ""), e.get("method_id", "")
        if pid not in probs or mid not in meths:
            out["bad_taxonomy_id"].append(f"{where}: problem_id `{pid}` method_id `{mid}`")
        used_p.add(pid)
        used_m.add(mid)
        urls = e["refs"].split()
        if not urls:
            out["no_refs"].append(where)
        for u in urls:
            used.add(u)
            if u not in known:
                out["unknown_ref"].append(f"{where}: {u}")
    out["orphan_ref"] = sorted(known - used)
    # research triage: valid decisions, roadmap items that exist, findings that exist, defers that are due
    log_ids = {f.get("id") for p in load_research_log().values() for f in p.get("findings", [])}
    today = datetime.date.today().isoformat()
    for i, t in enumerate(load_triage(), start=2):
        where = f"research_triage.csv line {i} (`{t.get('finding_id')}`)"
        dec, todo = t.get("decision", ""), t.get("todo", "")
        if dec not in TRIAGE_DECISIONS:
            out["bad_triage"].append(f"{where}: decision `{dec}` is not one of {sorted(TRIAGE_DECISIONS)}")
        if t.get("status") not in ("proposed", "approved"):
            out["bad_triage"].append(f"{where}: status `{t.get('status')}` is not proposed / approved")
        if t.get("finding_id") not in log_ids:
            out["bad_triage"].append(f"{where}: finding id not in research_log.json")
        # an approved investigate / adopt needs its roadmap item; so does a proposed one that names a release
        if dec in ("investigate", "adopt") and (t.get("status") == "approved" or todo):
            if not TODO_REF.match(todo):
                out["bad_triage"].append(f"{where}: {t.get('status')} {dec} needs the release of its roadmap item (v2.2.0), got `{todo}`")
            elif not todo_exists(t.get("finding_id")):
                out["bad_triage"].append(f"{where}: no item of ROADMAP.md or FINISHED.md cites `{t.get('finding_id')}`")
        if dec == "defer":
            if not re.match(r"^\d{4}-\d{2}-\d{2}$", t.get("revisit", "")):
                out["bad_triage"].append(f"{where}: defer needs a revisit date (YYYY-MM-DD)")
            elif t["revisit"] <= today:
                out["triage_due"].append(f"{where}: deferred until {t['revisit']}; revisit now")
    collecting = {p for p, d in probs.items() if d.get("collects_methods")}
    out["unused_taxonomy"] = ([f"problem `{p}`" for p in sorted(set(probs) - used_p - collecting)]
                              + [f"method `{m}`" for m in sorted(set(meths) - used_m)])
    for p, d in sorted(probs.items()):
        if d.get("skip_research"):
            continue
        if not d.get("search_terms"):
            out["taxonomy_terms"].append(f"problem `{p}` has no search_terms")
    for m, d in sorted(meths.items()):
        missing = [k for k in ("synonyms", "broader", "narrower", "software") if k not in d]
        if missing:
            out["taxonomy_terms"].append(f"method `{m}` lacks {', '.join(missing)}")
        home = d.get("researched_in")
        if home and m not in probs.get(home, {}).get("collects_methods", []):
            out["taxonomy_terms"].append(f"method `{m}` is researched_in `{home}`, which does not collect it")
    if not offline:
        out["dead_ref"], out["ref_errors"] = check_reference_urls(sorted(known))
    return out


def check_reference_urls(urls):
    """(dead, errors): dead = resolved to 'does not exist'; errors = could not be checked."""
    dead, errors = [], []
    wiki = {}
    for u in urls:
        if u.startswith("https://en.wikipedia.org/wiki/"):
            title = urllib.parse.unquote(u.rsplit("/wiki/", 1)[1].split("#", 1)[0])
            wiki[title.replace("_", " ")] = u
            continue
        try:
            if u.startswith("https://doi.org/"):
                doi = urllib.parse.quote(u[len("https://doi.org/"):], safe="/")
                code = json.loads(http_get(f"https://doi.org/api/handles/{doi}"))["responseCode"]
                if code != 1:
                    dead.append(u)
            else:
                http_get(u)
        except urllib.error.HTTPError as e:
            (dead if e.code in (404, 410) else errors).append(u)
        except (urllib.error.URLError, OSError, KeyError, ValueError):
            errors.append(u)
    titles = sorted(wiki)
    for k in range(0, len(titles), 50):  # the API takes 50 titles per query
        batch = titles[k:k + 50]
        q = urllib.parse.urlencode({"action": "query", "format": "json", "redirects": 1,
                                    "titles": "|".join(batch)})
        try:
            pages = json.loads(http_get(f"https://en.wikipedia.org/w/api.php?{q}"))
        except (urllib.error.URLError, OSError, ValueError):
            errors += [wiki[t] for t in batch]
            continue
        q = pages.get("query", {})
        rename = {n["from"]: n["to"] for n in q.get("normalized", []) + q.get("redirects", [])}
        missing = {p["title"] for p in q.get("pages", {}).values() if "missing" in p}
        for t in batch:
            final = rename.get(rename.get(t, t), rename.get(t, t))
            if final in missing:
                dead.append(wiki[t])
    return dead, errors


R_DEF = re.compile(r"^\+\s*([A-Za-z.][\w.]*)\s*(?:<-|=)\s*function\s*\(")
CPP_DEF = re.compile(r"^\+\s*(?:template\s*<[^>]*>\s*)?(?:[\w:<>,*&]+\s+)+[*&]?([A-Za-z_]\w*)\s*\([^;]*$")
CPP_NOT_DEF = {"if", "for", "while", "switch", "return", "else", "catch", "sizeof", "do",
               "new", "delete", "case", "throw", "using", "typedef", "operator"}


def added_definitions(diff_text):
    """(file, symbol) for function definitions on added lines of a unified diff."""
    out, path = [], None
    for line in diff_text.splitlines():
        if line.startswith("+++ "):
            path = line[6:] if line.startswith("+++ b/") else None
            continue
        if not path or not line.startswith("+"):
            continue
        if path.endswith(".R"):
            m = R_DEF.match(line)
        elif path.endswith((".cpp", ".h")) and "=" not in line.split("(", 1)[0]:
            m = CPP_DEF.match(line)
            if m and m.group(1) in CPP_NOT_DEF:
                m = None
        else:
            m = None
        if m:
            out.append((path, m.group(1)))
    return out


def changed_text_by_file(diff_text):
    """file -> text of its changed lines plus hunk headers (git names the enclosing function)."""
    out, path = {}, None
    for line in diff_text.splitlines():
        if line.startswith("+++ "):
            path = line[6:] if line.startswith("+++ b/") else None
        elif path and (line.startswith("@@") or
                       (line[:1] in "+-" and not line.startswith(("---", "+++")))):
            out[path] = out.get(path, "") + line + "\n"
    return out


def load_taxonomy():
    """algorithm_taxonomy.json: {"problems": {...}, "methods": {...}}; empty when absent."""
    if not TAXONOMY.exists():
        return {"problems": {}, "methods": {}}
    return json.loads(TAXONOMY.read_text())


def research_batches(inventory, row_order=None):
    """Research task per problem (owner, 2026-11-16): problem_id -> sorted method_ids bartMachine uses
    for it, from the inventory's `problem_id` / `method_id` columns. One agent answers "what is
    the fastest acceptable way to solve this problem?" for all of them. (`row_order` is unused;
    kept for callers.)"""
    out = {}
    for e in inventory:
        if e.get("problem_id") and e.get("method_id"):
            out.setdefault(e["problem_id"], set()).add(e["method_id"])
    # A collecting problem (taxonomy `collects_methods`, e.g. dense-linear-algebra; owner,
    # 2026-11-16) researches shared methods once, across every problem that uses them.
    used = {e.get("method_id") for e in inventory}
    for pid, prob in load_taxonomy().get("problems", {}).items():
        collects = [m for m in prob.get("collects_methods", []) if m in used]
        if collects:
            out.setdefault(pid, set()).update(collects)
    # skip_research (owner, 2026-11-16): a problem whose methods are all trivial; its rows
    # stay inventoried, it just gets no research agent
    skip = {pid for pid, prob in load_taxonomy().get("problems", {}).items() if prob.get("skip_research")}
    return {p: sorted(m) for p, m in sorted(out.items()) if p not in skip}


def task_rows(problem_id, inventory, taxonomy=None):
    """Inventory rows an agent gets for its problem: the problem's own rows, plus, for a
    collecting problem, every row that uses one of its collected methods."""
    taxonomy = taxonomy or load_taxonomy()
    collects = set(taxonomy.get("problems", {}).get(problem_id, {}).get("collects_methods", []))
    return [e for e in inventory if e.get("problem_id") == problem_id or e.get("method_id") in collects]


def task_problem(problem_id, taxonomy=None):
    """The taxonomy slice an agent gets: its problem and every method bartMachine uses for it."""
    taxonomy = taxonomy or load_taxonomy()
    methods = research_batches(load_inventory()).get(problem_id, [])
    return {"problem_id": problem_id,
            "problem": taxonomy["problems"].get(problem_id, {}),
            "methods": {m: taxonomy["methods"].get(m, {}) for m in methods}}


def load_research_log():
    """{problem_id: last research result}; {} when there is no log yet."""
    if not RESEARCH_LOG.exists():
        return {}
    return json.loads(RESEARCH_LOG.read_text()).get("problems", {})


def cited_findings():
    """Ids of the research findings that ROADMAP.md and FINISHED.md cite."""
    return {i for f in PLANS if f.exists() for i in FINDING_CITED.findall(f.read_text())}


def todo_exists(finding):
    """True when an item of ROADMAP.md (or FINISHED.md, once done) cites the finding's id in backticks."""
    return finding in cited_findings()


def triage_settled(t):
    """Owner, 2026-11-19: a row is decided when the owner approved it, or when it is an investigate /
    adopt draft whose finding has an item in ROADMAP.md. Only rejects, defers and investigate / adopt
    drafts that need a new item wait for the owner."""
    if t.get("status") == "approved":
        return True
    return t.get("decision") in ("investigate", "adopt") and todo_exists(t.get("finding_id"))


def load_triage():
    """research_triage.csv rows (owner, 2026-11-16: every research finding gets a decision)."""
    if not TRIAGE.exists():
        return []
    with TRIAGE.open(newline="") as fh:
        return list(csv.DictReader(fh))


def finding_id(problem_id, run, k):
    """Stable id of the k-th (1-based) finding of a problem in a run."""
    return f"{problem_id}#{run}.{k}"


def previous_results(problem_id, inventory, log=None, max_commits=5):
    """The problem's last research result from the log, plus the commits that touched its
    inventory files since then (so the agent knows whether the earlier answer still describes
    the code); {"no_previous": true} when it was never researched."""
    log = load_research_log() if log is None else log
    prev = log.get(problem_id)
    if not prev:
        return {"no_previous": True}
    files = sorted({e["file"] for e in task_rows(problem_id, inventory)})
    commits = []
    if files:
        commits = git("log", f"--since={prev['last_researched']} 23:59:59", "--format=%h %ad %s",
                      "--date=short", "--", *files).strip().splitlines()
    triage = [{k: t[k] for k in ("finding_id", "finding", "decision", "status", "reason", "todo", "revisit")}
              for t in load_triage() if t.get("problem_id") == problem_id]
    return dict(prev, code_commits_since=commits[:max_commits], code_changed_since=bool(commits),
                triage=triage)


def other_findings(problem_id, log=None):
    """The findings of all other problems in short, so that an agent does not report one of them again."""
    log = load_research_log() if log is None else log
    triage = {t["finding_id"]: t for t in load_triage()}
    return [{"id": f["id"], "methods": f.get("methods", []), "candidate": f.get("candidate", "")[:300],
             "decision": triage.get(f["id"], {}).get("decision", "none yet")}
            for p, e in log.items() if p != problem_id for f in e.get("findings", [])]


INVENTORY_SHARD = 25  # items per inventory agent (one got 545 and gave up; at 40, method-heavy
                      # R6 files were still left unreported, run 43964304738)


INVENTORY_REVIEWED = META / "inventory_reviewed.json"


def inventory_base():
    """The commit the inventory was last fully reviewed at (every shard of a research run reported
    back; written by the research PR), or None to fall back to the day window. Owner, 2026-11-17:
    a run must not re-review changes an earlier run already reviewed."""
    try:
        commit = json.loads(INVENTORY_REVIEWED.read_text())["commit"]
    except (OSError, ValueError, KeyError, TypeError):
        return None
    ok = subprocess.run(["git", "-C", str(ROOT), "merge-base", "--is-ancestor", commit, "HEAD"],
                        capture_output=True).returncode == 0
    return commit if ok else None


def _log_range(days, base):
    return [f"{base}..HEAD"] if base else [f"--since={days}.days"]


def research_needed(problem_id, inventory, log=None, today=None):
    """Why a problem needs research in a `changed` run, or '' (owner, 2026-11-17): never
    researched, code commits on its files since it was, or a deferred finding now due."""
    prev = previous_results(problem_id, inventory, log)
    if prev.get("no_previous"):
        return "never researched"
    if prev.get("code_changed_since"):
        return f"{len(prev['code_commits_since'])}+ commit(s) since {prev['last_researched']}"
    today = today or datetime.date.today().isoformat()
    due = [t["finding_id"] for t in prev.get("triage", [])
           if t["decision"] == "defer" and t.get("revisit") and t["revisit"] <= today]
    return f"defer due: {', '.join(due)}" if due else ""


def is_inventory_task(task):
    return task == "inventory" or task.startswith("inventory.")


def inventory_shards(days=40, size=INVENTORY_SHARD, base="auto"):
    """Split the currency context into shards of about `size` items (new symbols + changed
    entries), keeping each file's items in one shard: {"inventory.1": ctx, ...}. Owner,
    2026-11-16: a single agent given 281 new symbols and 264 changed entries delegated to
    sub-agents and returned nothing."""
    ctx = currency_context(days, base)
    by_file = {}
    for kind in ("new_symbols", "changed_entries"):
        for x in ctx[kind]:
            by_file.setdefault(x["file"], {"new_symbols": [], "changed_entries": []})[kind].append(x)
    shards, cur, n = [], {"new_symbols": [], "changed_entries": []}, 0
    for f in sorted(by_file):
        k = len(by_file[f]["new_symbols"]) + len(by_file[f]["changed_entries"])
        if n and n + k > size:
            shards.append(cur)
            cur, n = {"new_symbols": [], "changed_entries": []}, 0
        for kind in cur:
            cur[kind] += by_file[f][kind]
        n += k
    if n or not shards:
        shards.append(cur)
    base = {k: v for k, v in ctx.items() if k not in ("new_symbols", "changed_entries")}
    return {f"inventory.{i + 1}": dict(base, **sh) for i, sh in enumerate(shards)}


CODE_CHANGES_CAP = 400_000  # bytes of diff an agent gets; the rest is cut with a note


def code_changes(task, inventory, days=40, cap=CODE_CHANGES_CAP):
    """Unified diffs agents would otherwise get from `git log -p` (they have no shell). For a
    research problem: commits since its last research touching its inventory files; for
    `inventory`: the last `days` days on the files the currency context names."""
    if is_inventory_task(task):
        base = inventory_base()
        ctx = (currency_context(days, base) if task == "inventory"
               else inventory_shards(days, base=base).get(task, {"new_symbols": [], "changed_entries": []}))
        files = sorted({x["file"] for x in ctx["new_symbols"] + ctx["changed_entries"]})
        rng = _log_range(days, base)
    else:
        prev = load_research_log().get(task)
        files = sorted({e["file"] for e in task_rows(task, inventory)})
        since = f"{prev['last_researched']} 23:59:59" if prev else None
        if not since:
            return "# no previous research for this problem: no diff (review the current code)\n"
        rng = [f"--since={since}"]
    if not files:
        return "# no files\n"
    diff = git("log", *rng, "-p", "--format=commit %h %ad %s", "--date=short",
               "--", *files)
    if not diff.strip():
        return f"# no commits ({rng[0]}) on this task's {len(files)} files\n"
    if len(diff.encode()) > cap:
        diff = diff.encode()[:cap].decode(errors="ignore")
        diff += f"\n# ... cut at {cap} bytes; read the current code for the rest\n"
    return diff


def currency_context(days, base="auto"):
    """Inputs for the monthly inventory-currency agent (judgement the mechanical check can't make):
    code changed since the last full inventory review (`inventory_base()`), or in the last `days`
    days when there is none."""
    base = inventory_base() if base == "auto" else base
    rng = _log_range(days, base)
    inv = load_inventory()
    known = {(e["file"], e["symbol"]) for e in inv}
    exempt = list(json.loads(ROW_MAP.read_text()).get("exempt", {}))
    paths = ["bartMachine/src", "bartMachine/R"]
    diff = git("log", *rng, "-p", "--unified=0", "--format=", "--", *paths)
    new, seen = [], set()
    for f, sym in added_definitions(diff):
        if (f, sym) in known or (f, sym) in seen or any(fnmatch.fnmatch(f, p) for p in exempt):
            continue
        path = ROOT / f
        if path.is_file() and sym in path.read_text(errors="replace"):  # still there today
            seen.add((f, sym))
            new.append({"file": f, "symbol": sym})
    touched = changed_text_by_file(git("log", *rng, "-p", "--unified=3",
                                       "--format=", "--", *paths))
    entries = [{"file": e["file"], "symbol": e["symbol"], "algorithm": e["algorithm"],
                "audit_row": e["audit_row"]} for e in inv
               if e["symbol"] and re.search(rf"\b{re.escape(e['symbol'])}\b",
                                            touched.get(e["file"], ""))]
    return {"window_days": None if base else days, "since_commit": base,
            "today": datetime.date.today().isoformat(),
            "new_symbols": new, "changed_entries": entries}


def check_plan_state():
    """Findings without a decision, and roadmap items that cite a finding that is unknown or was rejected."""
    known = {f.get("id") for p in load_research_log().values() for f in p.get("findings", [])}
    triage = {t["finding_id"]: t for t in load_triage()}
    out = {"dangling": [], "untagged": sorted(known - set(triage))}
    for i in sorted(cited_findings()):
        if i not in known:
            out["dangling"].append((i, "cited in the roadmap but not in research_log.json"))
        elif triage.get(i, {}).get("decision") == "reject" and triage[i].get("status") == "approved":
            out["dangling"].append((i, "cited in the roadmap although it was rejected"))
    return out


INVENTORY_FLAGS = [
    ("uncovered", "Source files neither inventoried nor exempt"),
    ("stale_exempt", "Exempt patterns that match no file"),
    ("exempt_inventoried", "Files both inventoried and exempt (drop the exempt entry)"),
    ("unwatched_row", "Audit rows no inventory entry watches"),
    ("bad_file", "Entries whose file no longer exists"),
    ("bad_symbol", "Entries whose symbol is no longer in its file"),
    ("bad_row", "Entries with an unknown audit row"),
    ("bad_taxonomy_id", "Entries whose problem_id / method_id is not in algorithm_taxonomy.json"),
    ("unused_taxonomy", "Taxonomy problems / methods no inventory entry uses"),
    ("taxonomy_terms", "Taxonomy entries missing search-term lists"),
    ("bad_triage", "research_triage.csv rows that are invalid"),
    ("triage_due", "Deferred research findings due for a revisit"),
    ("no_refs", "Entries with no reference URL"),
    ("unknown_ref", "Reference URLs missing from algorithm_references.csv"),
    ("orphan_ref", "References no entry cites"),
    ("dead_ref", "Reference URLs that no longer resolve"),
]


def render(v, k, p, n):
    broken = len(v["errors"]) > MAX_FETCH_ERRORS
    refs_broken = len(n["ref_errors"]) > MAX_FETCH_ERRORS
    flagged = bool(broken or v["changed"] or v["unpinned"] or k["drifted"]
                   or k["stale"] or p["dangling"] or p["untagged"] or refs_broken
                   or any(n[key] for key, _ in INVENTORY_FLAGS))
    L = ["FLAGGED" if flagged else "CLEAN", "",
         f"# Algorithm-audit drift report ({datetime.date.today().isoformat()})", "",
         "Read-only output of `.github/scripts/algorithm_audit_drift.py`. A flag means "
         "*re-look*, not *wrong*. Procedure: "
         "`metadata/algorithms/README.md`.", ""]
    L.append("## 1. Comparator versions")
    if broken:
        L.append(f"- **CHECK UNRELIABLE:** {len(v['errors'])} of the packages could not be "
                 f"fetched from crandb (limit {MAX_FETCH_ERRORS}), so a 'no changes' result "
                 "here means nothing. Failed: " + ", ".join(v["errors"]))
    elif v["errors"]:
        L.append("- Fetch failed (below the limit, ignored this run): " + ", ".join(v["errors"]))
    if v["skipped"]:
        L.append("_Skipped (offline)._")
    for pkg, old, new, news in v["changed"]:
        L.append(f"- **{pkg}**: pinned `{old}` → CRAN `{new}`")
        for n in (news or []):
            L.append(f"  - {n}")
        if news is None:
            L.append("  - (CRAN publishes no NEWS for this package; check its ChangeLog or repository)")
    if v["unpinned"]:
        L.append("- Unpinned (run `--snapshot` after review): " +
                 ", ".join(f"{a} `{b}`" for a, b in v["unpinned"]))
    if v["not_on_cran"]:
        L.append("- Not on CRAN (ignored): " + ", ".join(v["not_on_cran"]))
    if not (v["changed"] or v["unpinned"] or v["skipped"] or broken):
        L.append("_No changes._")
    L += ["", "## 2. Kernel drift since each row's `reviewed` date"]
    for key, title, since, log in k["drifted"]:
        L.append(f"- **Row {key}** ({title}), reviewed {since}: {len(log)} commit(s)")
        L += [f"  - `{c}`" for c in log[:MAX_COMMITS]]
        if len(log) > MAX_COMMITS:
            L.append(f"  - … and {len(log) - MAX_COMMITS} more")
    if not k["drifted"]:
        L.append("_No watched file changed._")
    L += ["", f"### Rows past the maximum review age ({k['max_age']} days)"]
    L += [f"- **Row {key}** ({title}): last reviewed {d}, {age} days ago"
          for key, title, d, age in k["stale"]] or ["_None._"]
    L += ["", "## 3. Roadmap"]
    L += [f"- `{i}`: {why}" for i, why in p["dangling"]]
    L += [f"- `{i}`: no decision in research_triage.csv yet" for i in p["untagged"]]
    if not (p["dangling"] or p["untagged"]):
        L.append("_Every finding has a decision, and every one the roadmap cites exists._")
    L += ["", "## 4. Algorithm inventory",
          f"`metadata/algorithms/algorithm_inventory.csv`: {n['entries']} entries, "
          f"{n['refs']} references."]
    if refs_broken:
        L.append(f"- **REFERENCE CHECK UNRELIABLE:** {len(n['ref_errors'])} URLs could not be "
                 f"checked (limit {MAX_FETCH_ERRORS}), so 'all resolve' means nothing.")
    elif n["ref_errors"]:
        L.append("- Could not check (below the limit, ignored this run): "
                 + ", ".join(n["ref_errors"]))
    if n["skipped"]:
        L.append("_Reference URLs not checked (offline)._")
    for key, title in INVENTORY_FLAGS:
        if n[key]:
            L.append(f"### {title}")
            L += [f"- {x}" if key not in ("uncovered", "stale_exempt", "exempt_inventoried",
                                                  "unwatched_row", "orphan_ref", "dead_ref")
                  else f"- `{x}`" for x in n[key]]
    if not (refs_broken or any(n[key] for key, _ in INVENTORY_FLAGS)):
        L.append("_Complete and current._")
    return flagged, "\n".join(L) + "\n"


def snapshot():
    pkgs = {}
    for pkg in sorted(description_packages() | set(EXTRA_COMPARATORS)):
        try:
            ver = cran_version(pkg)
        except (urllib.error.URLError, OSError, KeyError, ValueError):
            sys.exit(f"snapshot aborted: fetching {pkg} failed; not writing a partial pin file")
        if ver is None:
            print(f"skip {pkg} (not on CRAN)", file=sys.stderr)
        else:
            pkgs[pkg] = ver
    PINS.write_text(json.dumps({"snapshot_date": datetime.date.today().isoformat(),
                                "packages": pkgs}, indent=2) + "\n")
    print(f"wrote {PINS} ({len(pkgs)} packages)")


def release_gate():
    """Pre-release gate: no row past its max age. Exit 0 pass, 1 fail."""
    problems = [f"row {key} ({title}) last reviewed {d}, {age} days ago"
                for key, title, d, age in check_kernels()["stale"]]
    if problems:
        print("RELEASE GATE FAILED:\n" + "\n".join(f"- {x}" for x in problems))
        return 1
    print("RELEASE GATE PASSED: no row past its max age.")
    return 0


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--out", default="-")
    ap.add_argument("--offline", action="store_true")
    ap.add_argument("--snapshot", action="store_true")
    ap.add_argument("--release-gate", action="store_true")
    ap.add_argument("--currency-context", type=int, metavar="DAYS")
    ap.add_argument("--research-batches", action="store_true",
                    help="print the research task -> algorithms map as JSON")
    ap.add_argument("--previous-results", metavar="PROBLEM",
                    help="print the research log's previous result for one problem as JSON")
    ap.add_argument("--inventory-shards", action="store_true",
                    help="print {inventory.N: currency context} (shards of ~40 items)")
    ap.add_argument("--research-needed", action="store_true",
                    help="print {problem: reason} for problems a `changed` run researches")
    ap.add_argument("--code-changes", metavar="TASK",
                    help="write the diffs an agent gets (a problem id, or inventory)")
    ap.add_argument("--task-problem", metavar="PROBLEM",
                    help="print the taxonomy slice (problem + its methods) for one problem")
    a = ap.parse_args()
    if a.research_needed:
        inv, log = load_inventory(), load_research_log()
        need = {p: r for p in research_batches(inv) if (r := research_needed(p, inv, log))}
        text = json.dumps(need, indent=1) + "\n"
        return sys.stdout.write(text) if a.out == "-" else Path(a.out).write_text(text)
    if a.inventory_shards:
        text = json.dumps(inventory_shards(), indent=1) + "\n"
        return sys.stdout.write(text) if a.out == "-" else Path(a.out).write_text(text)
    if a.code_changes:
        text = code_changes(a.code_changes, load_inventory())
        return sys.stdout.write(text) if a.out == "-" else Path(a.out).write_text(text)
    if a.previous_results or a.task_problem:
        pid = a.previous_results or a.task_problem
        inv = load_inventory()
        if pid not in research_batches(inv):
            sys.exit(f"unknown research problem {pid}")
        obj = previous_results(pid, inv) if a.previous_results else task_problem(pid)
        text = json.dumps(obj, indent=1, ensure_ascii=False) + "\n"
        return sys.stdout.write(text) if a.out == "-" else Path(a.out).write_text(text)
    if a.research_batches:
        text = json.dumps(research_batches(load_inventory()), indent=1) + "\n"
        return sys.stdout.write(text) if a.out == "-" else Path(a.out).write_text(text)
    if a.currency_context:
        text = json.dumps(currency_context(a.currency_context), indent=1) + "\n"
        return sys.stdout.write(text) if a.out == "-" else Path(a.out).write_text(text)
    if a.release_gate:
        sys.exit(release_gate())
    if a.snapshot:
        return snapshot()
    _, text = render(check_versions(a.offline), check_kernels(), check_plan_state(),
                     check_inventory(a.offline))
    if a.out == "-":
        sys.stdout.write(text)
    else:
        Path(a.out).write_text(text)


if __name__ == "__main__":
    main()
