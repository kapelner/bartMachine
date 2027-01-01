"""Runs a language's runner of the crash corpus to its end: after a crash, or a case without an end for too long, it is started again at the next case.

    python drive.py CORPUS_DIR RESULTS_FILE [--timeout SECONDS] -- COMMAND...    (the corpus, the results file and the first case are appended to the command)"""
import os
import re
import subprocess
import sys
import time

at = sys.argv.index("--")
corpus, results = os.path.abspath(sys.argv[1]), os.path.abspath(sys.argv[2])
limit = float(sys.argv[sys.argv.index("--timeout") + 1]) if "--timeout" in sys.argv[:at] else 120
command = sys.argv[at + 1:]
with open(os.path.join(corpus, "cases.txt"), encoding="utf-8") as f:
    ids = [int(line.split("\t")[1]) for line in f if line.startswith("case\t")]
open(results, "w").close()
first, starts = ids[0], 0


def last_case():
    with open(results, encoding="utf-8", errors="replace") as f:
        text = f.read()
    found = re.findall(r"^case\t(\d+)", text, re.M)
    return (int(found[-1]) if found else None), text.endswith("finished\n")


while True:
    starts += 1
    process = subprocess.Popen([*command, corpus, results, str(first)])
    size, since, why = -1, time.time(), None
    while process.poll() is None:
        time.sleep(0.2)
        now = os.path.getsize(results)
        if now != size:
            size, since = now, time.time()
        elif time.time() - since > limit:
            process.kill()
            process.wait()
            why = "timeout"
    last, finished = last_case()
    if finished:
        break
    if last is None or last < first:  # it did not get to its first case
        sys.exit(f"the runner does not start: status {process.returncode}")
    with open(results, "a", encoding="utf-8", newline="\n") as f:
        f.write(f"\n{why or 'crash'}\tstatus {process.returncode}\nend\n")
    print(f"case {last}: {why or 'crash'}, status {process.returncode}", flush=True)
    rest = [i for i in ids if i > last]
    if not rest:
        break
    if starts > 200:
        sys.exit("more than 200 crashes")
    first = rest[0]
print(f"{len(ids)} cases, {starts - 1} crashes or timeouts")
