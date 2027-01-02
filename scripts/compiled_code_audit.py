#!/usr/bin/env python3
"""Looks at the machine code of the engine's hot functions for what keeps a loop from being fast.

1. Compiles the engine as the package does (portable flags, -O2) with cpp_tests/bench.cpp, and profiles the fits and predictions below with perf.
2. Takes the functions that make up 90% of the samples of each of them.
3. In the disassembly of these, finds the innermost loops and lists what is in them: calls (of the C library, of the allocator, others), indirect calls, divisions and square roots, and
   whether they work on vectors. GCC's own reasons for loops that it did not vectorize are added.
4. Compares the code of every hot function with the last report, so that only new and changed ones need to be read again.

Usage: compiled_code_audit.py [--report metadata/compiled_code/REPORT.md] [--out FILE]. Without --out the report is replaced. Timings are not part of it: what it lists are
candidates, and a change is kept by the keep rule of FINISHED.md only, timed on a quiet machine.
"""
import argparse, collections, hashlib, json, os, pathlib, re, shutil, subprocess, sys, tempfile

ROOT = pathlib.Path(__file__).resolve().parent.parent
CASES = ["200 5 50 8000", "1000 10 50 4000", "1000 10 200 1000", "20000 10 50 200", "200000 10 50 20", "500 300 50 4000", "1000 10 50 3000 class", "1000 10 50 4000 ties",
         "200 5 50 8000 default", "500 300 50 4000 default", "1000 10 50 3000 class default"]
SHARE = 0.90


def run(cmd, **kw):
    return subprocess.run(cmd, check=True, capture_output=True, text=True, **kw).stdout


def includes():
    out = []
    for package in ["BH", "sitmo", "dqrng"]:
        out += ["-isystem", run(["Rscript", "-e", f"cat(system.file('include', package = '{package}'))"])]
    return out


def build(work):
    """The benchmark, and GCC's remarks on loops: {(file, line): reason}"""
    src = ROOT / "R" / "src"
    objects, missed = [], {}
    flags = ["-std=c++17", "-O2", "-g", "-DNDEBUG", "-fopenmp", "-ffp-contract=off", f"-I{src}"] + includes()
    for f in sorted(src.glob("bart_*.cpp")) + [ROOT / "cpp_tests" / "bench.cpp"]:
        o = work / (f.stem + ".o")
        r = subprocess.run(["g++", *flags, "-fopt-info-vec-missed", "-c", str(f), "-o", str(o)], capture_output=True, text=True)
        if r.returncode:
            sys.exit(r.stderr[-3000:])
        for m in re.finditer(r"([\w./-]+\.(?:cpp|h)):(\d+):\d+: missed: (?:couldn't vectorize loop|not vectorized: (.*))", r.stderr):
            key = (pathlib.Path(m[1]).name, int(m[2]))
            missed[key] = m[3] or missed.get(key, "")
        objects.append(str(o))
    run(["g++", "-fopenmp", *objects, "-o", str(work / "bench")])
    return work / "bench", missed


def short(name):
    """A C++ name without arguments and namespaces of the implementation"""
    name = name.replace("(anonymous namespace)::", "").replace("bart::", "")
    name = re.sub(r" \[clone .*", "", name)
    return re.sub(r"\(.*", "", re.sub(r"<.*>", "<>", re.sub(r"\) const$", ")", name))).split(" ")[-1] or name


def hot_functions(bench, work):
    shares = collections.defaultdict(dict)
    for case in CASES:
        data = work / "perf.data"
        run(["perf", "record", "-e", "cpu-clock:u", "-o", str(data), str(bench), *case.split()])
        text = run(["perf", "report", "-i", str(data), "--stdio", "--no-demangle", "-F", "overhead,sym"])
        total = 0.0
        for m in re.finditer(r"^\s+([\d.]+)%\s+\[\.\]\s+(\S+)", text, re.M):
            if total >= 100 * SHARE:
                break
            shares[m[2]][case] = float(m[1])
            total += float(m[1])
    return shares


def disassembly(bench):
    """{symbol: [(address, instruction, file:line)]}"""
    code, name, where = {}, None, ""
    for line in run(["objdump", "-d", "-l", "--no-show-raw-insn", str(bench)]).splitlines():
        m = re.match(r"^[0-9a-f]+ <(.+)>:$", line)
        if m:
            name, code[m[1]] = m[1], []
            continue
        m = re.match(r"^.*/([\w.]+):(\d+)", line)
        if m and not line.startswith(" "):
            where = f"{m[1]}:{m[2]}"
            continue
        m = re.match(r"^\s+([0-9a-f]+):\s+(.*)$", line)
        if m and name:
            code[name].append((int(m[1], 16), re.sub(r"\s+", " ", m[2].split("#")[0]).strip(), where))
    return code


def innermost_loops(body):
    """The ranges of backward jumps that contain no other"""
    addresses = {a: i for i, (a, _, _) in enumerate(body)}
    ranges = set()
    for i, (a, ins, _) in enumerate(body):
        m = re.match(r"j\w+ ([0-9a-f]+)", ins)
        if m and int(m[1], 16) <= a and int(m[1], 16) in addresses:
            ranges.add((addresses[int(m[1], 16)], i))
    return [r for r in sorted(ranges) if not any(o != r and o[0] >= r[0] and o[1] <= r[1] for o in ranges)]


def look_at(body, missed):
    findings = []
    for first, last in innermost_loops(body):
        loop = body[first:last + 1]
        what = collections.Counter()
        for _, ins, _ in loop:
            op = ins.split(" ")[0]
            m = re.match(r"(?:call|callq) (?:[0-9a-f]+ )?<([^>+]+)", ins)
            if m:
                callee = m[1].replace("@plt", "")
                what["allocates" if re.match(r"_Zn|_Zd|malloc|free", callee) else f"calls {short(subprocess.run(['c++filt', callee], capture_output=True, text=True).stdout.strip())}"] += 1
            elif op.startswith("call"):
                what["indirect call"] += 1
            elif re.match(r"v?(div|sqrt)[ps][sd]|i?div[lq]?$", op):
                what["divides" if "div" in op else "square root"] += 1
        numbers = [ins for _, ins, _ in loop if re.match(r"v?(add|sub|mul|div|min|max|cmp|cmple|cmplt)[ps]d", ins)]
        if numbers and not any(re.match(r"v?\w+pd", ins) for ins in numbers):
            lines = {w for _, _, w in loop}
            reasons = {missed.get((w.split(":")[0], int(w.split(":")[1])), "") for w in lines if ":" in w} - {""}
            what["scalar arithmetic on doubles" + (f" ({'; '.join(sorted(reasons))[:110]})" if reasons else "")] += 1
        if what:
            places = collections.Counter(w for _, _, w in loop if w.startswith("bart_"))
            findings.append((places.most_common(1)[0][0] if places else loop[0][2], len(loop), what))
    return findings


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--report", default=str(ROOT / "metadata" / "compiled_code" / "REPORT.md"))
    ap.add_argument("--out")
    a = ap.parse_args()
    for tool in ["g++", "perf", "objdump", "c++filt"]:
        if not shutil.which(tool):
            sys.exit(f"compiled_code_audit: {tool} is needed")
    report = pathlib.Path(a.report)
    before = {}
    if report.exists():
        m = re.search(r"<!-- code: (\{.*\}) -->", report.read_text())
        before = json.loads(m[1]) if m else {}
    with tempfile.TemporaryDirectory() as tmp:
        work = pathlib.Path(tmp)
        bench, missed = build(work)
        shares = hot_functions(bench, work)
        code = disassembly(bench)
        hashes, rows, details = {}, [], []
        for symbol, cases in sorted(shares.items(), key=lambda kv: -max(kv[1].values())):
            name = short(subprocess.run(["c++filt", symbol], capture_output=True, text=True).stdout.strip())
            version = re.search(r"\d(scalar|vector|avx2)\d", symbol)
            name += f" [{version[1]}]" if version else ""
            body = code.get(symbol)
            if body is None:
                rows.append((name, cases, "not in the engine", None))
                continue
            # addresses differ from build to build, so only the operations count
            digest = hashlib.sha256("\n".join(re.sub(r"\b[0-9a-f]{3,}\b|0x[0-9a-f]+", "", i) for _, i, _ in body).encode()).hexdigest()[:12]
            hashes[name] = digest
            state = "new" if name not in before else "same" if before[name] == digest else "changed"
            rows.append((name, cases, state, len(body)))
            found = look_at(body, missed)
            if found:
                details.append(f"\n### {name} ({state})\n")
                details += [f"- `{place}`, {size} instructions: " + ", ".join(f"{k}" + (f" x{v}" if v > 1 else "") for k, v in what.most_common()) for place, size, what in found]
    gone = sorted(set(before) - set(hashes))
    out = ["# The machine code of the engine's hot functions\n", "Written by `scripts/compiled_code_audit.py` (see its description); do not edit. What to do about the candidates, and what was tried, is in `DECISIONS.md` next to this file.\n",
           f"Compiler: {run(['g++', '--version']).splitlines()[0]}. Fits: `bench <records> <predictors> <trees> <iterations> [class] [ties] [default]` for {', '.join(CASES)}.\n",
           f"\n## Hot functions\n\nTogether they are {SHARE:.0%} of the samples of every fit. New or changed since the last report: " + (", ".join(r[0] for r in rows if r[2] in ("new", "changed")) or "none") + (f". No longer hot: {', '.join(gone)}" if gone else "") + ".\n",
           "| Function | Largest share | In | Code | Instructions |", "|---|---|---|---|---|"]
    for name, cases, state, size in rows:
        top = max(cases, key=cases.get)
        out.append(f"| `{name}` | {cases[top]:.0f}% | {top} | {state} | {size or ''} |")
    out += ["\n## Innermost loops to look at\n", "Only loops with something in them that may cost time. Not every one is a problem: a loop over nodes calls functions, and few records need no vectors."] + details
    out.append(f"\n<!-- code: {json.dumps(hashes, sort_keys=True)} -->")
    target = pathlib.Path(a.out) if a.out else report
    target.parent.mkdir(parents=True, exist_ok=True)
    target.write_text("\n".join(out) + "\n")
    changed = sum(r[2] in ("new", "changed") for r in rows)
    print(f"compiled_code_audit: {len(rows)} hot functions, {changed} new or changed, {sum(d.startswith('- ') for d in details)} loops to look at -> {target}")


if __name__ == "__main__":
    main()
