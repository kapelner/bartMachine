#!/usr/bin/env python3
"""Download badges for the registries that publish no badge of their own: Julia, Stata, Java and MATLAB.

Writes one shields.io endpoint file per language (julia.json, ...) into OUT_DIR, read by badges such as
https://img.shields.io/endpoint?url=https://raw.githubusercontent.com/kapelner/bartMachine/badges/julia.json
(download-badges.yml runs this weekly and commits the files to the branch `badges`).

- Julia: requests by Julia clients (status 200, client type "user") in the public logs of the package servers, summed over
  the whole log (it starts in September 2021).
- Stata: the monthly downloads of the SSC package on LogEc (RePEc), summed; needs the RePEc handle, e.g. RePEc:boc:bocode:s459999.
- Java, MATLAB: Maven Central and File Exchange publish no count to robots, so the total is entered by hand in counts.json.

A language without its id or count is skipped: no file, so no badge until the package is published.
Usage: python3 scripts/badges/download_badges.py OUT_DIR [counts.json]
"""
import csv
import gzip
import http.client
import http.cookiejar
import io
import json
import os
import re
import sys
import time
import urllib.parse
import urllib.request

JULIA_LOG = "https://julialang-logs.s3.amazonaws.com/public_outputs/current/package_requests.csv.gz"
LOGEC = "https://logec.repec.org/scripts/paperstat.pf?h="
AGENT = "bartMachine-download-badges (https://github.com/kapelner/bartMachine)"


def get(url, opener=None, referer=None):
    req = urllib.request.Request(url, headers={"User-Agent": AGENT, **({"Referer": referer} if referer else {})})
    for attempt in range(3):  # the 4 MB Julia log is sometimes cut short
        try:
            with (opener or urllib.request.build_opener()).open(req, timeout=120) as r:
                return r.read()
        except (http.client.IncompleteRead, OSError):
            if attempt == 2:
                raise
            time.sleep(30)


def julia(cfg):
    uuid = cfg.get("uuid")
    if not uuid:
        return None
    rows = csv.DictReader(io.TextIOWrapper(gzip.GzipFile(fileobj=io.BytesIO(get(JULIA_LOG))), encoding="utf-8"))
    total = sum(int(r["request_count"]) for r in rows
                if r["package_uuid"] == uuid and r["status"] == "200" and r["client_type"] == "user")
    return total or None  # not in the logs: not published yet


def stata(cfg):
    handle = cfg.get("repec_handle")
    if not handle:
        return None
    url = LOGEC + urllib.parse.quote(handle, safe="")
    # LogEc answers a first request without a referer with a "submit again" page; with a referer and its cookie it serves the table
    opener = urllib.request.build_opener(urllib.request.HTTPCookieProcessor(http.cookiejar.CookieJar()))
    html = get(url, opener, referer="https://logec.repec.org/").decode("utf-8", "replace")
    if "submit again" in html:
        html = get(url, opener, referer=url).decode("utf-8", "replace")
    text = re.sub(r"&nbsp;", " ", re.sub(r"<[^>]*>", " ", html))
    months = re.findall(r"^\s*\d{4}-\d{2}\s+(\d+)\s+\d+\s*$", text, re.M)
    if not months:
        raise RuntimeError(f"no monthly table in the LogEc page of {handle}")
    return sum(int(m) for m in months)


def manual(cfg):
    return cfg.get("total")


def human(n):
    for div, suffix in ((1e6, "M"), (1e3, "k")):
        if n >= div:
            return f"{n / div:.1f}".rstrip("0").rstrip(".") + suffix
    return str(n)


LANGS = {  # language: (counter, badge label, colour)
    "julia": (julia, "Julia downloads", "9558b2"),
    "stata": (stata, "SSC downloads", "1a5f91"),
    "java": (manual, "Maven Central downloads", "b07219"),
    "matlab": (manual, "File Exchange downloads", "e16737"),
}


def main():
    out = sys.argv[1]
    counts = json.load(open(sys.argv[2] if len(sys.argv) > 2 else os.path.join(os.path.dirname(__file__), "counts.json")))
    os.makedirs(out, exist_ok=True)
    failed = []
    for lang, (count, label, colour) in LANGS.items():
        try:
            n = count(counts.get(lang, {}))
        except Exception as e:  # one source down must not stop the others; the old file stays on the branch
            print(f"{lang}: failed: {e}", file=sys.stderr)
            failed.append(lang)
            continue
        if n is None:
            print(f"{lang}: skipped (no id or count yet)")
            continue
        with open(os.path.join(out, f"{lang}.json"), "w") as f:
            json.dump({"schemaVersion": 1, "label": label, "message": human(n), "color": colour}, f)
            f.write("\n")
        print(f"{lang}: {n}")
    sys.exit(1 if failed else 0)


if __name__ == "__main__":
    main()
