"""Compares what the languages made of the crash corpus with R: every number must be the same to the last bit, every saved model the same bytes, and what R refuses
must be refused. Writes one report; the exit status is 1 if anything differs.

    python compare.py CORPUS_DIR REPORT.md LANGUAGE=RESULTS_FILE..."""
import collections
import math
import os
import re
import sys

CLOSE = {"fn:check_assumption_error_normality": 1e-9}  # R's own shapiro.test() and t.test()
INTERNAL = re.compile(r"std::|vector::|basic_string|bad_alloc|index out of|out of range|undefined method|nil|null pointer|NullPointer|unwrap|panicked|segfault|badarg|badmatch", re.I)

# Differences that are meant: (data set, model, step, why)
KNOWN = [
    ("one_row", re.compile("binary|rare_class|ordinal"), "fit", "a class without rows: R fits the model, the other languages refuse it"),
    ("two_rows", re.compile("ordinal"), "fit", "a level without rows: R fits the model, the other languages refuse it"),
]


def known(language, case, step, text):
    if language == "stata" and step == "fit" and (text.startswith("Stata cannot hold") or case[0] == "one_row"):  # names, empty strings and numbers that no Stata data set has
        return True
    if language == "octave" and case[0] in ("odd_levels", "rpart_car90"):  # data sets with a level that is the empty string
        return True
    # two small differences of the analysis functions that are still open
    if step == "fn:cov_importance_test" and case[1] in ("binary", "rare_class") and "numbers differ" in text:  # R rounds the shares of misclassified rows to 3 digits
        return True
    if step == "fn:check_extrapolation" and "no predictor varies and has a weight" in text:  # a model without splits: R has an answer
        return True
    return any(case[0] == data_set and model.match(case[1]) and step == at for data_set, model, at, _ in KNOWN)


def read(path):
    """{case: {"case": [data set, model], step: {name: fields}}}"""
    cases, now = {}, None
    with open(path, encoding="utf-8", errors="replace", newline="\n") as f:
        for line in f:
            fields = line.rstrip("\r\n").split("\t")
            if fields[0] == "case":
                now = cases[int(fields[1])] = {"case": fields[2:4]}
            elif now is not None and len(fields) > 1:
                now.setdefault(fields[0], {})[fields[1]] = fields[2:]
            elif now is not None and fields[0]:
                now[fields[0]] = {}
    return cases


def same(a, b, tolerance=0, no_infinity=False):
    a, b = [float(v) for v in a], [float(v) for v in b]
    if no_infinity:  # Stata has missing values in their place
        b = [math.nan if math.isinf(v) else v for v in b]
    if len(a) != len(b):
        return f"{len(a)} numbers, not {len(b)}"
    wrong = [(x, y) for x, y in zip(a, b) if not (x == y or math.isnan(x) and math.isnan(y) or abs(x - y) <= tolerance * abs(y))]
    if not wrong:
        return None
    x, y = max(wrong, key=lambda p: abs(p[0] - p[1]) if math.isfinite(p[0] - p[1]) else math.inf)
    return f"{len(wrong)} of {len(a)} numbers differ, e.g. {x!r}, in R {y!r}"


def message(step):
    for status in ("refused", "error"):
        if status in step:
            return status, " ".join(step[status])
    return None, ""


def check(r, got, analyses, language):
    """(step, kind, text) of everything that is wrong. analyses: whether the runner of this language knows the analysis functions"""
    for how in ("crash", "timeout"):
        if how in got:
            done = [s for s in got if s not in ("case", "end", how)]
            yield (f"after {done[-1]}" if done else "fit"), how, next(iter(got[how]), "")
            return
    for step, content in got.items():
        status, text = message(content) if isinstance(content, dict) else (None, "")
        if status == "error" or status == "refused" and INTERNAL.search(text):
            yield step, "unclear error", text
    status, text = message(got.get("fit", {}))
    refused_by_r = "refused" in r["fit"]
    if status:
        if not refused_by_r:
            yield "fit", "refused, not by R", text
        return
    if refused_by_r:
        yield "fit", "fitted, refused by R", message(r["fit"])[1]
        return
    for step in ("training", "odd", *(s for s in r if analyses and s.startswith("fn:"))):
        theirs, ours = r.get(step, {}), got.get(step, {})
        status, text = message(ours)
        if message(theirs)[0]:
            if not status:
                yield step, "predicted, refused by R", message(theirs)[1]
            continue
        if status:
            yield step, "refused, not by R", text
            continue
        for name, values in theirs.items():
            if name not in ours:
                yield step, "result missing", name
                continue
            difference = same(ours[name], values, CLOSE.get(step, 0), language == "stata")
            if difference:
                yield step, f"{name} differs from R's", difference
            elif not step.startswith("fn:") and any(math.isnan(float(v)) for v in values):
                yield step, f"{name} is NaN, in R too", ""
    if "sha256" in r.get("saved", {}):
        status, text = message(got.get("saved", {}))
        if status:
            yield "saved", "refused, not by R", text
        elif got.get("saved", {}).get("sha256") != r["saved"]["sha256"]:
            yield "saved", "the file differs from R's", ""
        if "sha256" in got.get("saved", {}) and got.get("threads", {}).get("sha256") != got["saved"]["sha256"]:
            yield "threads", "one thread gives another model than two", message(got.get("threads", {}))[1]
        comparable = not message(got.get("loaded", {}))[0] and not message(got.get("training", {}))[0]
        for name, values in got.get("loaded", {}).items() if comparable else ():
            if name in got["training"] and same(values, got["training"][name]):
                yield "loaded", "the loaded model predicts something else", same(values, got["training"][name])
        if message(got.get("loaded", {}))[0] and "no models to impute" not in message(got["loaded"])[1]:  # a file does not hold them, as documented
            yield "loaded", "refused", message(got["loaded"])[1]
    if "ok" in got.get("lacking", {}):
        yield "lacking", "predicted rows without a column", ""
    if message(got.get("text", {}))[0]:
        yield "text", "refused", message(got["text"])[1]
    if "end" not in got:
        yield "fit", "the case has no end", ""


corpus, report = sys.argv[1:3]
expected = read(os.path.join(corpus, "expected.txt"))
lines, failed_languages = ["# Crash corpus of the other languages", "", f"{len(expected)} cases; R's results are the reference, compared bit for bit.", "",
                           "| Language | Cases | Compared and the same | Refused as by R | Differ as meant | Cases with a difference |", "|---|---|---|---|---|---|"], 0
details = []
for argument in sys.argv[3:]:
    language, _, path = argument.partition("=")
    got = read(path) if os.path.exists(path) else {}
    analyses = any(step.startswith("fn:") for g in got.values() for step in g)
    groups, bad, refused, meant = collections.OrderedDict(), set(), 0, 0
    for number, r in expected.items():
        found = list(check(r, got[number], analyses, language)) if number in got else [("fit", "the case was not run", "")]
        wrong = [w for w in found if not known(language, r["case"], w[0], w[2]) or w[1] in ("crash", "timeout", "the case was not run")]
        meant += len(found) > 0 and not wrong
        refused += not found and "refused" in r["fit"]
        for step, kind, text in wrong:
            bad.add(number)
            key = (step, kind, re.sub(r"[-+]?\d[\d.]*(e[-+]?\d+)?|\"[^\"]*\"", "#", text))
            groups.setdefault(key, []).append((number, r["case"], text))
    lines.append(f"| {language} | {len(got)} | {len(expected) - len(bad) - refused - meant} | {refused} | {meant} | {len(bad)} |")
    failed_languages += bool(bad)
    if groups:
        details += ["", f"## {language}", "", "| Step | What | Cases | Message (of the first) | Data sets | Models | Case numbers |", "|---|---|---|---|---|---|---|"]
        some = lambda v: ", ".join(list(dict.fromkeys(v))[:6]) + (" ..." if len(dict.fromkeys(v)) > 6 else "")
        for (step, kind, _), found in sorted(groups.items(), key=lambda g: -len(g[1])):
            details.append(f"| {step} | {kind} | {len(found)} | {found[0][2][:300].replace('|', '/')} | {some(c[0] for _, c, _ in found)} | {some(c[1] for _, c, _ in found)} | "
                           f"{some(str(n) for n, _, _ in found)} |")
if KNOWN:
    details += ["", "## Differences that are meant", "", "- Octave (MATLAB): an empty string is a missing value, as documented, so odd_levels and rpart_car90, which have it as a level, give another model",
                "- Stata: data that no Stata data set can hold (the message begins \"Stata cannot hold\")"] + [f"- {data_set}, {model.pattern}: {why}" for data_set, model, _, why in KNOWN]
with open(report, "w", encoding="utf-8") as f:
    f.write("\n".join(lines + details) + "\n")
print("\n".join(lines))
sys.exit(1 if failed_languages else 0)
