#!/usr/bin/env python3
"""Fits of two builds of cpp_tests/bench.cpp in turns (before, after, after, before): the ratio of their times, and whether the results are the same.

Usage: bench_before_after.py BEFORE AFTER [--rounds 10] [--seconds 60]. BEFORE and AFTER are the programs. Prints a Markdown table with the mean ratio (geometric) and its 95%
interval over the rounds; fails if a result differs. The keep rule of FINISHED.md: the upper end at most 0.98, and the same results.
"""
import argparse, math, re, statistics, subprocess, sys, time

CASES = ["200 5 50 4000 default", "1000 10 50 2000 default", "1000 10 200 500 default", "20000 10 50 150 default", "200000 10 50 15 default", "500 300 50 2000 default",
         "1000 10 50 1500 class default", "1000 10 50 2000 ties default"]
T = {3: 4.303, 4: 3.182, 5: 2.776, 6: 2.571, 7: 2.447, 8: 2.365, 9: 2.306, 10: 2.262}  # quantiles of Student's t for a number of rounds


def fit(bench, case):
    """(seconds of the fit, the numbers that tell whether two fits are the same)"""
    out = subprocess.run([bench, *case.split()], check=True, capture_output=True, text=True).stdout
    return float(re.search(r"fit ([\d.]+) s", out)[1]), re.search(r"nodes .*", out)[0]


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("before")
    ap.add_argument("after")
    ap.add_argument("--rounds", type=int, default=10, help="at most")
    ap.add_argument("--seconds", type=float, default=60, help="per case, after at least 3 rounds")
    a = ap.parse_args()
    print("| Fit | Before | After / before | Same results |\n|---|---|---|---|")
    different = False
    for case in CASES:
        ratios, seconds, same, start = [], [], True, time.monotonic()
        while len(ratios) < a.rounds and (len(ratios) < 3 or time.monotonic() - start < a.seconds):
            runs = [fit(b, case) for b in (a.before, a.after, a.after, a.before)]
            same = same and len({r[1] for r in runs}) == 1
            ratios.append(math.log((runs[1][0] + runs[2][0]) / (runs[0][0] + runs[3][0])))
            seconds.append((runs[0][0] + runs[3][0]) / 2)
        mean = statistics.mean(ratios)
        half = T.get(len(ratios), 2.262) * statistics.stdev(ratios) / math.sqrt(len(ratios))
        different = different or not same
        print(f"| `{case}` | {statistics.median(seconds):.3f} s | {math.exp(mean):.3f} ({math.exp(mean - half):.3f}-{math.exp(mean + half):.3f}), {len(ratios)} rounds | {'yes' if same else 'NO'} |", flush=True)
    sys.exit(1 if different else 0)


if __name__ == "__main__":
    main()
