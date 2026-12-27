# Algorithm research task (monthly): one problem, every method bartMachine uses for it

You are one of the research agents run monthly by `.github/workflows/algorithm-audit-drift.yml`.
Your task message names one **problem** (a `problem_id` from
`metadata/algorithms/algorithm_taxonomy.json`). Your question:

> **What is the fastest acceptable way to solve this problem at the sizes bartMachine runs at, and is
> any method bartMachine uses for it slower than the best known acceptable alternative?**

How to research (the search plan, sources, acceptability rules, citation rules) is in your
research-agent instructions (`.github/prompts/research_agent_CLAUDE.md`, appended to your
system prompt). Follow them exactly; the run transcript is audited against what you report.

## First: what is known already

**Before anything else, and before any search, read `previous_results.json`** and then `other_findings.json`. If the problem was
researched before, your job is to find what is *new since `last_researched`*, not to research it again: see "Start from the
previous result" in your instructions. It is checked in the transcript.

## Your inputs (working directory)

1. `task_problem.json`: your problem (`title`, `description`, `search_terms`) and every method
   bartMachine uses for it, each with its `synonyms`, `broader`, `narrower` and `software` terms.
2. `row_entries.csv`: every row of `metadata/algorithms/algorithm_inventory.csv` (the
   single source of truth for which algorithms bartMachine implements and where) with your
   `problem_id`: files, symbols, details, complexity, audit row, current verdicts.
3. `previous_results.json`: the last research result for this problem (per-method conclusions,
   findings with their ids, the owner's `triage` decision on each, sources, `last_researched`), with `code_commits_since` (commits that touched its
   files since then) and `searches` (every query and page of the earlier runs, with what it gave), or `{"no_previous": true}`.
   `other_findings.json`: what the agents of the other problems found, in short; `code_changes.diff`: those commits' diffs
   (you have no shell, so no `git`).
4. In the repo: the code at each entry's file and symbol; `ROADMAP.md` (what is planned already, with sources, and
   under "Not planned" what was considered and left out, with the reason); `REFERENCES.md`; and `FINISHED.md` and
   `calibration/` (measurements already made: search them for your problem with Grep).

   Something the roadmap plans already is not a new finding. Report it only if you found a better way to do it or evidence
   that changes its priority, and name the roadmap item in `suggested_action`.

## Your output (the structured JSON the run asks for)

- `problem_id`: yours.
- `methods_reviewed` / `not_reviewed`: every `method_id` in `task_problem.json` appears in
  exactly one of the two. `not_reviewed` only if you genuinely ran out of turns, with the reason.
- `findings`: candidates faster than what bartMachine uses, each naming the `methods` it would replace or
  improve. Every method with a finding is marked `faster_option_found`, and every
  `faster_option_found` method appears in some finding's `methods`.
- `searches`: every search and source check you ran, in order, with its `term_classes` and
  `method_ids` (see the search plan in your instructions). This is checked for coverage and
  against the run transcript.
- `implementations`: open-source implementations you found of methods relevant to the problem,
  with the license as stated on a page you fetched and whether it can be copied into an MIT package.
- `proposed_terms`: search terms missing from the taxonomy that turned out to matter (a synonym
  a paper used, a rival package you found). They are added to the taxonomy in the research PR.
