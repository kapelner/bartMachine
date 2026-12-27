#!/usr/bin/env python3
"""Plans and prepares the algorithm audit's research tasks, writes its report, and runs it all locally
(stdlib only). `.github/workflows/algorithm-audit-drift.yml` uses plan, prepare and report; `local` does
what the workflow does, on this machine, with the `claude` command-line tool and no pull request.

  algorithm_audit_run.py plan [--tasks all]        # print the tasks as a JSON list
  algorithm_audit_run.py prepare --task T --dir D  # write an agent's input files to D; print its settings as JSON
  algorithm_audit_run.py report [--drift drift.md] # rewrite metadata/algorithms/REPORT.md
  algorithm_audit_run.py local [--tasks all] [--jobs 3] [--work DIR] [--run-id local-<date>]
      # runs the agents, then applies their output and writes the report. A task whose output is in --work
      # already is not run again, so a run that was stopped or hit a usage limit can be continued.

Tasks: all; changed (problems that are new, have new code or a deferred finding that is due, and inventory
changes); none; or a comma-separated list of problem ids, audit rows (A = all problems of the row) and
`inventory`.
"""
import argparse
import csv
import datetime
import json
import os
import re
import shutil
import subprocess
import sys
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
import agent_failure  # noqa: E402
import algorithm_audit_drift as drift  # noqa: E402
import algorithm_audit_search_log as search_log  # noqa: E402

SCRIPTS = Path(__file__).resolve().parent
PROMPTS = SCRIPTS.parent / "prompts"
REPORT = drift.META / "REPORT.md"
INPUTS = ("task_problem.json", "row_entries.csv", "previous_results.json", "other_findings.json", "code_changes.diff", "currency_context.json")

# Agents read untrusted web pages, so they can only read the repository and the web: no shell (an allow list alone
# did not restrict Bash in EDI's runs, a deny list does), no writing, and nothing that may hold credentials.
ALLOWED = "Read,Glob,Grep,WebSearch,WebFetch"
DENIED = ("Bash,Agent,Task,Edit,Write,NotebookEdit,Read(//proc/**),Read(//sys/**),Read(//etc/**),"
          "Read(~/.config/**),Read(~/.ssh/**),Read(~/.claude/**)")
MAX_TURNS = 100


def plan(requested):
    """The research tasks of a run: problem ids and inventory.N shards that have something in them."""
    inventory = drift.load_inventory()
    problems = list(drift.research_batches(inventory))
    shards = [k for k, v in drift.inventory_shards().items() if v["new_symbols"] or v["changed_entries"]]
    requested = requested.strip()
    if requested in ("", "none"):
        return []
    if requested == "all":
        return problems + shards
    if requested == "changed":
        log = drift.load_research_log()
        return [p for p in problems if drift.research_needed(p, inventory, log)] + shards
    by_row = {}
    for e in inventory:
        for r in drift.entry_rows(e):
            by_row.setdefault(r, set()).add(e["problem_id"])
    tasks = []
    for t in (x.strip() for x in requested.split(",") if x.strip()):
        if t == "inventory":
            tasks += shards
        elif t in problems + shards:
            tasks.append(t)
        elif t in by_row:
            tasks += sorted(by_row[t] & set(problems))
        else:
            raise SystemExit(f"unknown research task {t!r}: use a problem id of algorithm_taxonomy.json, an audit "
                             f"row ({', '.join(sorted(by_row))}), inventory, all, changed or none")
    return list(dict.fromkeys(tasks))


def prepare(task, folder):
    """Writes what the agent of a task reads to the folder. Returns how it is to be run."""
    folder.mkdir(parents=True, exist_ok=True)
    inventory = drift.load_inventory()

    def write(name, data):
        (folder / name).write_text(json.dumps(data, indent=1, ensure_ascii=False) + "\n")

    (folder / "code_changes.diff").write_text(drift.code_changes(task, inventory))
    if drift.is_inventory_task(task):
        write("currency_context.json", drift.inventory_shards()[task])
        # mostly sorting new functions into plumbing and algorithms
        return {"what": "the inventory currency check", "prompt": "algorithm_audit_currency",
                "model": "claude-sonnet-5-5", "extra_args": ["--effort", "medium"]}
    write("task_problem.json", drift.task_problem(task))
    write("previous_results.json", drift.previous_results(task, inventory))
    write("other_findings.json", drift.other_findings(task))
    with (folder / "row_entries.csv").open("w", newline="") as fh:
        w = csv.DictWriter(fh, fieldnames=list(inventory[0]), lineterminator="\n")
        w.writeheader()
        w.writerows(drift.task_rows(task, inventory))
    return {"what": f"research problem {task}", "prompt": "algorithm_audit_research", "model": "claude-opus-5-5",
            "extra_args": ["--append-system-prompt-file", ".github/prompts/research_agent_CLAUDE.md"]}


# ----------------------------------------------------------------------------------------------------------------------
# The report

def drift_sections(text):
    """The drift report without what changes from day to day although nothing happened."""
    text = text[text.index("## 1."):]
    text = re.sub(r"(last reviewed \d{4}-\d\d-\d\d), \d+ days ago", r"\1", text)
    text = re.sub(r"^- (Fetch failed|Could not check) \(below the limit.*\n", "", text, flags=re.M)
    return re.sub(r"^(#+) ", r"#\1 ", text, flags=re.M).strip()


def old_drift_sections():
    """The drift part of the report as it stands, for a run that did not check again."""
    if not REPORT.exists() or "\n## Drift checks\n" not in REPORT.read_text():
        return "_Not run yet._"
    return REPORT.read_text().split("\n## Drift checks\n", 1)[1].strip()


def finding_block(f, triage):
    t = triage.get(f["id"])
    out = [f"#### {f.get('candidate', '?')} `{f['id']}`", ""]
    if t:
        where = f", planned for {t['todo']}" if t.get("todo") else ""
        when = f", to be looked at again on {t['revisit']}" if t.get("revisit") else ""
        out.append(f"- **Decision:** {t['decision']} ({t['status']}){where}{when}. {t.get('reason', '')}".rstrip())
    else:
        out.append("- **Decision:** none yet")
    out.append("- **For:** " + ", ".join(f"`{m}`" for m in f.get("methods", [])))
    for key, label in (("current", "Now"), ("claimed_speedup", "Claimed gain"), ("tradeoffs", "Trade-offs"),
                       ("suggested_action", "Suggested action"), ("new_evidence", "New evidence")):
        if f.get(key):
            out.append(f"- **{label}:** {f[key]}")
    out.append(f"- Applies at bartMachine's sizes: {f.get('applies_at_bartmachine_sizes', '?')}; keeps the results' "
               f"distribution: {f.get('keeps_estimator', '?')}; confidence: {f.get('confidence', '?')}")
    links = [drift.canonical_cran_url(u) for u in f.get("sources", [])] + f.get("open_copies", [])
    if links:
        out.append("- **Sources:** " + " ".join(dict.fromkeys(links)))
    return out + [""]


def write_report(drift_text=None):
    """Writes REPORT.md from the research log, the decisions, the taxonomy and the drift checks. True if it changed."""
    log, tax = drift.load_research_log(), drift.load_taxonomy()
    triage = {t["finding_id"]: t for t in drift.load_triage()}
    batches = drift.research_batches(drift.load_inventory())
    out = ["# Algorithm report", "",
           "What algorithms bartMachine uses, and where the literature or other software may have faster ones. Written by "
           "`.github/scripts/algorithm_audit_run.py report`; the workflow `algorithm-audit-drift` keeps it current by pull "
           "requests. Do not edit it by hand: decisions go into `research_triage.csv` (see [README.md](README.md)).", "",
           "The findings come from research agents that read papers and documentation. **The claimed gains are the sources', "
           "not measurements of bartMachine**: benchmark before adopting one.", "",
           "## Problems", "", "| Problem | Methods in use | Last researched | Findings | Without a decision |", "|---|---|---|---|---|"]
    for p, methods in batches.items():
        e = log.get(p, {})
        ids = [f["id"] for f in e.get("findings", [])]
        title = tax["problems"][p].get("title", p)
        names = ", ".join(tax["methods"][m].get("title", m) for m in methods)
        out.append(f"| [{title}](#{p}) | {names} | {e.get('last_researched', 'never')} | {len(ids)} | "
                   f"{sum(i not in triage for i in ids)} |")
    out += ["", "## Findings by problem", ""]
    for p, methods in batches.items():
        e = log.get(p, {})
        out += [f'<a id="{p}"></a>', "", f"### {tax['problems'][p].get('title', p)}", ""]
        if not e:
            out += ["_Not researched yet._", ""]
            continue
        for f in e.get("findings", []):
            out += finding_block(f, triage)
        for m, r in e.get("methods", {}).items():
            if r.get("conclusion") != "faster_option_found":
                out.append(f"- `{m}`: {r.get('conclusion', '?').replace('_', ' ')}. {r.get('note', '')}".rstrip())
        out.append("")
    out += ["## Drift checks", "", drift_sections(drift_text) if drift_text else old_drift_sections(), ""]
    text = "\n".join(out)
    changed = not REPORT.exists() or REPORT.read_text() != text
    if changed:
        REPORT.write_text(text)
    return changed


# ----------------------------------------------------------------------------------------------------------------------
# The whole audit on this machine

def run_agent(task, checkout, results):
    """Runs the agent of one task in a copy of the repository of its own. Returns a line that says how it went."""
    done = results / f"{task}.json"
    if done.exists():
        return f"{task}: done before"
    folder = checkout.parent / f"tree-{task}"
    shutil.copytree(checkout, folder, symlinks=True)
    how = prepare(task, folder)
    schema = json.dumps(json.loads((PROMPTS / f"{how['prompt']}.schema.json").read_text()))
    prompt = (f"Read .github/prompts/{how['prompt']}.md and follow it exactly.\nYour task: {how['what']}. "
              "Today is the run date of this audit.")
    # none of the user's own settings, hooks, memory or servers, as on the runner
    command = ["claude", "-p", prompt, "--output-format", "stream-json", "--verbose", "--setting-sources", "",
               "--strict-mcp-config", "--no-session-persistence", "--tools", ALLOWED, "--allowedTools", ALLOWED, "--disallowedTools", DENIED,
               "--model", how["model"], *how["extra_args"], "--max-turns", str(MAX_TURNS), "--json-schema", schema]
    transcript = results.parent / "transcripts" / f"{task}.jsonl"
    with transcript.open("w") as out:
        try:
            code = subprocess.run(command, cwd=folder, stdout=out, stderr=subprocess.STDOUT, stdin=subprocess.DEVNULL,
                                  timeout=45 * 60, check=False).returncode
        except subprocess.TimeoutExpired:
            code = "timeout"
    shutil.rmtree(folder)
    output = [m["structured_output"] for m in agent_failure.messages(transcript) if m.get("structured_output")]
    record = dict(task=task, **search_log.extract(search_log._load_transcript(transcript)))
    (results / f"{task}.searches.json").write_text(json.dumps(record, indent=1, ensure_ascii=False) + "\n")
    notrun = results / f"{task}.notrun"
    if not output:
        notrun.write_text(agent_failure.reason(transcript, str(code)) + "\n")
        return f"{task}: NOT RUN: {notrun.read_text().strip()}"
    notrun.unlink(missing_ok=True)
    done.write_text(json.dumps(output[-1]))
    return (f"{task}: {len(output[-1].get('findings', []))} findings, {len(record['searches'])} searches and fetches, "
            f"{record.get('num_turns')} turns")


def local(tasks, jobs, work, run_id):
    results = work / "research"
    results.mkdir(parents=True, exist_ok=True)
    (work / "transcripts").mkdir(exist_ok=True)
    names = plan(tasks)
    print(f"{len(names)} tasks: {', '.join(names)}", flush=True)
    # the files as they are now, committed or not
    checkout = work / "tree"
    shutil.rmtree(checkout, ignore_errors=True)
    files = subprocess.run(["git", "-C", str(drift.ROOT), "ls-files", "-z", "--cached", "--others", "--exclude-standard"],
                           capture_output=True, text=True, check=True).stdout.split("\0")
    for f in filter(None, files):
        if (drift.ROOT / f).is_file():
            (checkout / f).parent.mkdir(parents=True, exist_ok=True)
            shutil.copy2(drift.ROOT / f, checkout / f)
    with ThreadPoolExecutor(jobs) as pool:
        for line in pool.map(lambda t: run_agent(t, checkout, results), names):
            print(line, flush=True)
    (work / "batches.json").write_text(json.dumps(drift.research_batches(drift.load_inventory())))
    subprocess.run([sys.executable, str(SCRIPTS / "algorithm_audit_research_apply.py"), "--dir", str(results), "--tasks", ",".join(names),
                    "--batches", str(work / "batches.json"), "--run-id", run_id, "--pr-body", str(work / "pr_body.md")], check=True)
    subprocess.run([sys.executable, str(SCRIPTS / "algorithm_audit_drift.py"), "--out", str(work / "drift.md")], check=True)
    write_report((work / "drift.md").read_text())
    print(f"report: {REPORT}\nsummary: {work / 'pr_body.md'}")


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    sub = ap.add_subparsers(dest="cmd", required=True)
    for name in ("plan", "local"):
        c = sub.add_parser(name)
        c.add_argument("--tasks", default="all")
    c.add_argument("--jobs", type=int, default=3)
    c.add_argument("--work", type=Path, required=True)
    c.add_argument("--run-id", default=f"local-{datetime.date.today():%Y%m%d}")
    c = sub.add_parser("prepare")
    c.add_argument("--task", required=True)
    c.add_argument("--dir", type=Path, required=True)
    c = sub.add_parser("report")
    c.add_argument("--drift", type=Path, help="output of algorithm_audit_drift.py; without it the report keeps its drift part")
    a = ap.parse_args()
    if a.cmd == "plan":
        print(json.dumps(plan(a.tasks)))
    elif a.cmd == "prepare":
        print(json.dumps(prepare(a.task, a.dir)))
    elif a.cmd == "report":
        print("CHANGED" if write_report(a.drift.read_text() if a.drift else None) else "SAME")
    else:
        local(a.tasks, a.jobs, a.work.resolve(), a.run_id)


if __name__ == "__main__":
    main()
