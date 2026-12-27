# Algorithm audit

Which algorithms bartMachine uses, and whether faster ones exist. **The report is [REPORT.md](REPORT.md).** The audit was ported from
the EDI package.

| File | What it is | Written by |
|---|---|---|
| `REPORT.md` | The report: problems, findings with their decisions, drift checks | the workflow; never by hand |
| `algorithm_inventory.csv` | One row per algorithm in the code: file, symbol, problem, method, complexity, references | hand, and the workflow's pull requests |
| `algorithm_taxonomy.json` | The problems and methods, with their search terms | hand; agents propose terms |
| `algorithm_references.csv` | Every reference of the inventory | hand, and the workflow |
| `algorithm_audit_row_map.json` | Audit rows A-J with the date of their last review; files that need no inventory row | hand |
| `research_triage.csv` | The decision on every finding | hand |
| `research_log.json`, `inventory_reviewed.json` | Last result per problem; the commit up to which the inventory was reviewed | the workflow |
| `research_findings/` | The complete output of every run, and what the agents searched | the workflow |
| `comparator_versions.json` | Versions of the packages compared with | `algorithm_audit_drift.py --snapshot` |

## What runs

`.github/workflows/algorithm-audit-drift.yml`. Both parts change `REPORT.md` through a pull request:

- **Drift checks**, on the 21st of each month: new versions of other packages, files changed since the review of their row, findings without a
  decision, and an inventory that is incomplete or out of date.
- **Research**, after the second Thursday of each month: one Claude agent per problem looks for faster acceptable algorithms, and others
  compare new code with the inventory. Agents can read the repository and the web, and nothing else.

Each agent first reads the last result for its problem (`research_log.json`: conclusions, findings, your decisions, sources and every
search) and what the other agents found, and then looks only for what is new since. The report flags an agent that did not. **Merge a
research pull request before the next run**: its results count only once merged, and a scheduled run does no research while one is open.

Research needs the repository secret `CLAUDE_CODE_OAUTH_TOKEN` (from `claude setup-token`) or `ANTHROPIC_API_KEY`. Scheduled runs start
once the workflow is on the default branch.

On your own machine, with the `claude` command-line tool:

```sh
python3 .github/scripts/algorithm_audit_drift.py                          # the drift checks, printed
python3 .github/scripts/algorithm_audit_run.py local --work /tmp/audit    # everything; --tasks for some problems only
```

If it stops, the same command continues with the tasks that have no output yet.

## What to do with a finding

Findings are claims of web sources, not measurements. Give each one a row in `research_triage.csv`:

- `investigate` or `adopt`: add an item to `ROADMAP.md` that cites the finding's id in backticks, and put the release in `todo` (`v2.2.0`).
- `defer`: put a date in `revisit`.
- `reject`: say why in `reason`. Agents do not report it again without new evidence.

`status` is `proposed` or `approved`. Then run `python3 .github/scripts/algorithm_audit_run.py report` to update the report.

## When code changes

- A new source file needs an inventory row or an entry in `exempt` of `algorithm_audit_row_map.json`.
- After a row's files were reviewed, set its `reviewed` date. Rows older than 180 days are flagged.
- After looking at a new version of a compared package, run `algorithm_audit_drift.py --snapshot`.
