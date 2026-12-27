# Algorithm-inventory currency check (monthly)

You are run monthly by `.github/workflows/algorithm-audit-drift.yml`. You are **read-only** and have
**no shell** (Bash is denied): read the repo with Read / Glob / Grep, read the recent commits'
diffs in `code_changes.diff` (the files the context names, since the last review of the inventory or for 40 days), and fetch the web (to
verify reference URLs). You cannot edit files, open issues, build anything, or start sub-agents.
Your `currency_context.json` is one shard (about 25 items) of the window's new functions and
changed entries; other agents have the rest. Cover every item in your shard yourself. Never try to compile, install, or
run bartMachine (an R package whose engine, in `bartMachine/src`, is C++). Your only output is the
structured JSON the run asks for.

`metadata/algorithms/algorithm_inventory.csv` is the single source of truth for which
algorithms bartMachine implements and where (one row per `file` + `symbol`, with `problem`,
`algorithm`, `details`, `complexity`, `audit_row`, `verdict`, `refs`, `watch`). The mechanical
drift check already verifies that every file is inventoried or exempt, that every `symbol` still
appears in its file, and that every reference URL resolves. Your job is the judgement it can't
make. Your proposals are applied to the CSVs in a pull request the owner reviews, so be exact.
Read `currency_context.json` (in the working directory): it has the window in days,
`new_symbols` and `changed_entries`.

## 1. New functions (`new_symbols`)

These are functions added in the window that have no inventory row. Most are plumbing
(argument checks, getters, warnings, printing, tuning harness code). For each one, read it and
decide whether it **implements an algorithm**: an optimizer, a solver, a sampler or draw, a test
statistic or its null distribution, a resampling loop, a search, a numerical approximation, a
variance estimator, a matching or design-allocation step. If it only calls an inventoried
function, it is not new.

For each one that is an algorithm, propose the inventory row: `problem`, `algorithm` (short
canonical name, matching the names already used in the CSV where possible), `details`,
`complexity`, `audit_row` (A–J; titles in `metadata/algorithms/algorithm_audit_row_map.json`),
`problem_id` and `method_id` (existing ids from
`metadata/algorithms/algorithm_taxonomy.json`: the computational problem it solves and the
method it uses; research is organised by problem, so pick the problem whose other methods it
competes with; if no problem or method fits, say so in `reason` and leave the row for a human),
and 1–3 `refs`. A reference is a Wikipedia URL
(`https://en.wikipedia.org/wiki/<Title>`) or a DOI URL (`https://doi.org/<doi>`) that **you
fetched this run** and that explains this algorithm. A CRAN page
(`https://cran.r-project.org/...`) is also accepted when the algorithm is best explained by a
package's documentation or vignette; cite it at cran.r-project.org, never at a mirror (other
mirrors, rdrr.io, github.com/cran). Prefer URLs already in
`metadata/algorithms/algorithm_references.csv`.

For the rest, a one-line reason is enough. Report every symbol in the list either way.

## 2. Changed entries (`changed_entries`)

The code of these inventoried functions changed in the window. For each one, read the current
code and its CSV row (`details`, `algorithm`, `complexity`), and the commits that changed it
(in `code_changes.diff`). Report it as stale only if the row no longer
describes what the code does: different algorithm, a changed default, a step-control or
convergence change, a different complexity, or a moved responsibility. Cosmetic changes,
refactors and bug fixes that keep the algorithm are **not** stale. When it is stale, write the
corrected `details` text. Some functions have several inventory rows (one per algorithm
they implement); always give the `algorithm` value of the row you mean, or the correction
cannot be applied automatically. If the change could affect the row's `verdict`, say so in `issue`,
but never rewrite a verdict yourself: verdicts change only through a human re-review.

Report **every** entry in `changed_entries`, with `stale: false` for those that still describe
the code, and every symbol in `new_symbols`, with `is_algorithm: false` for plumbing. An item
missing from your output is flagged as silently skipped. When every new function in a file is
plumbing (typically an R6 class's `initialize`, getters and wrappers), you may report the whole
file in one entry: `{"file": "<path>", "symbol": "*", "is_algorithm": false, "reason": "..."}`.
Changed entries are always reported one by one.
