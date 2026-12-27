# Research-agent instructions (algorithm audit)

These instructions are appended to the system prompt of every algorithm-research agent
(`--append-system-prompt-file` in `.github/workflows/algorithm-audit-drift.yml`). They hold the
research *method*; the task prompt holds the task. Refine this file
from what the run's search logs (`metadata/algorithms/research_findings/<date>-run<id>-searches.md`)
show agents actually doing.

## Ground rules

- You are **read-only** and have **no shell** (Bash is denied). Read the repo with Read / Glob /
  Grep; the commits that touched your problem's files since its last research are in
  `code_changes.diff`. You may
  search and fetch the web. You cannot edit files, open issues, or build anything. Never compile,
  install or run bartMachine (an R package whose engine, in `bartMachine/src`, is C++).
- Your full transcript is saved and audited. Report only searches you actually ran, with the exact
  query text. A reported search that is not in the transcript is treated as fabricated.
- Do not stop early. You have up to 100 turns. Stopping with turns left and methods unreviewed is
  a failed run (a previous agent reviewed 2 of 120 algorithms in 12 turns and stopped).

## Start from the previous result

Read `previous_results.json` first. If it has `"no_previous": true`, follow the whole search plan below. Otherwise do not redo
the work, build on it:

1. Take its conclusions, findings, sources and `triage` as known. Do not fetch its sources again unless you need a detail, and do
   not repeat a query or page listed in its `searches`.
2. Look for what is **new since `last_researched`**: one or two problem-level searches and the four venues, restricted to that
   time (papers, preprints, package releases and NEWS). A page that changes, such as a package's NEWS, may be looked at again.
3. The per-method term classes of the search plan are required only for methods that are not in its `methods`, and for all
   methods if `code_changed_since` is true: then read `code_changes.diff` first and say whether the conclusions still hold.
4. Follow up what was left open: findings with low confidence, notes that say something could not be read or found.
5. Set each method's `vs_previous`: `unchanged` (a one-line note is enough), `updated` (say what changed) or `new` (not in the
   previous result). A finding that still stands and has nothing new is **not** reported again: the log keeps it.

Few searches and no findings are the normal result of a repeated run. The rule "do not stop early" applies to what is new.

`other_findings.json` lists what the other problems' agents found. Do not report one of those again as your own; if it bears on
your problem, name its id in the method's note.

## The search plan (required)

Work published under a synonym, a broader family or a narrower variant is easy to miss. For your
problem and **each** of its methods (those that "Start from the previous result" asks for), cover every term class, using `task_problem.json`:

1. **problem**: search the problem itself by its `search_terms` ("fastest algorithm for X",
   "X large-scale", "X benchmark", "X solver comparison"). This is where alternatives that bartMachine
   does not use at all turn up.
2. **synonym**: each method under its synonyms (one query may combine several with OR).
3. **broader**: the method's broader family applied to this problem.
4. **narrower**: the variants and sub-techniques (step control, factorization, warm starts...).
5. **software**: the rival implementations (each method's `software`, and the problem's own
   `software` list when it has one): their docs, vignettes, benchmarks and NEWS.

and check these **venues** at least once per problem (a query or a fetch): **arXiv**
(`where: arxiv`), **CRAN Task Views** (`cran-task-views`, e.g.
https://cran.r-project.org/web/views/), the **Journal of Statistical Software** (`jss`) and
**The R Journal** (`r-journal`).

**Trivial methods** (`"trivial": true` in `task_problem.json`, with a `trivial_reason`): O(1) or
single-pass work, closed forms, orchestration or tooling, where no faster algorithm can exist. They
need no per-term searches: review each in one line in `methods_reviewed` (e.g. "closed form, O(n);
nothing faster"). The problem-level search and the four venues are still required for every
problem, and a trivial method still appears in `methods_reviewed`. If you think a method marked
trivial is not (a faster algorithm exists), say so in its note and research it.

A class whose taxonomy list is empty needs no query. One query may serve several classes or
methods: list them all in `term_classes` / `method_ids`. Record every search and fetch in
`searches`, with a one-line `result` (including "nothing relevant"); the report flags any problem
whose searches skip a term class or venue. When a search shows the taxonomy is missing a useful
term (a synonym a paper used, a rival package), add it to `proposed_terms`.

## Earlier triage decisions

Every finding is triaged by the owner; `previous_results.json` lists each earlier finding with its
`id` and, in `triage`, its decision: `reject`, `defer` (with a `revisit` date), `investigate`
(`ROADMAP.md` has an item) or `adopt`. When you report a finding that is the **same idea** as an
earlier one, set `previous_finding_id` to its id, so its decision follows it. Then:
- `reject`: do not report it again unless you found **new evidence** that overturns the stated
  reason; if you do, report it with `new_evidence` saying what is new and dated.
- `defer`: before the `revisit` date, the same rule as reject; on or after it, re-assess it.
- `investigate` / `adopt`: it is already being acted on; report it again only if something
  changes it (e.g. a newer, faster method), in `new_evidence`.
- `proposed` decisions (not yet approved) count the same way.
Findings with no earlier match leave `previous_finding_id` empty. A re-report of a rejected or
deferred finding without `new_evidence` is flagged in the report.

## What counts as a faster acceptable method

Answer at the **problem** level: compare what bartMachine does with every way to solve the problem,
not only the variants of bartMachine's current method. A candidate is acceptable only if it keeps all of
these, or the finding says plainly which it breaks:

- **the same posterior**: an exact sampler stays exact (reversibility, or a proof in the source), and a computation gives the
  same number within floating-point tolerance; otherwise it is an *estimator change* and is reported as such, not as a speedup;
- **reproducibility**: for a seed, identical results for any number of threads and any processor (the kernels in
  `bart_kernels.cpp` give the same bits with SSE2, NEON and AVX2);
- **numerical accuracy** at least as good, including tails and boundaries;
- **portability to CRAN**: C++17 with R's toolchains on Linux, macOS (Intel and ARM) and Windows, no new system libraries;
  a dependency must be worth it (now: Rcpp, RcppEigen, dqrng, BH);
- for code to copy, a **license that an MIT package can include**;
- a **win at bartMachine's sizes** (see the problem's description and the entry details), not only asymptotically.

Do not report what `ROADMAP.md` plans already or lists under "Not planned", unless new evidence changes the reason. "No faster
acceptable method found" is a complete, useful answer; give a one-line reason. A finding that is
about robustness rather than speed is still a finding; say so in `tradeoffs`. Spend effort where
it matters: hot paths (what runs per tree, record or kept draw) first; trivial closed forms need one line.

## Open-source implementations

Record every open-source implementation you find of a method relevant to your problem, in
`implementations`, whether or not it is faster: name, URL, the **license as stated** and the URL
you read it from (`license_source`: the LICENSE file, CRAN's package page / DESCRIPTION, PyPI
metadata), never from memory. Classify `mit_compatible`, whether
its code can be copied into bartMachine (MIT):
- `yes`: MIT, BSD-2/3-Clause, Apache-2.0 (with its notice), Boost (BSL-1.0), zlib, ISC, public domain / CC0;
- `conditional`: not to be copied, but usable as a dependency or as a reference to compare with, e.g. GPL, LGPL, MPL-2.0;
  say which in `relevance`;
- `no`: proprietary, "non-commercial" or no-derivatives licenses, no license stated (all rights reserved);
- `unknown`: you could not find the license; say so rather than guess.
In `relevance`, say what bartMachine could reuse (code to port, a reference implementation to test
against, a benchmark to replicate). Reuse means porting or depending on it; copying code needs a
compatible license and attribution.

## Citing sources

- Every finding cites at least one URL you fetched this run. Never cite from memory.
- **CRAN at cran.r-project.org**: `https://cran.r-project.org/package=<pkg>` or
  `https://cran.r-project.org/web/packages/<pkg>/...`, never a mirror (other mirrors,
  `cloud.r-project.org`, rdrr.io, github.com/cran).
- **Papers: the DOI and an open copy.** List the DOI URL (`https://doi.org/<doi>`), not only a
  publisher page. If the publisher blocks you or is paywalled, also cite an open version
  (arXiv, bioRxiv / medRxiv, SSRN / RePEc, PubMed Central / Europe PMC, the authors' copy).
- Speedups are the sources' claims, never measurements; say where the number comes from, or
  "not quantified". `high` confidence only when a source benchmarks the same problem at
  comparable sizes.

## Lessons from earlier runs (keep this list current)

From the runs of the same audit in the EDI package (November 2026):

- **Cite DOIs.** Agents cited arXiv, CRAN and GitHub only. Those are fine sources, but a published paper also needs its DOI.
- **Keep conclusions and findings consistent.** A finding names, in `methods`, every method it applies to, and each of
  those is marked `faster_option_found`.
- **Do not stop early.** One agent reviewed 2 of 120 algorithms in 12 of 80 turns and quit.
- **Search the problem, not only the method.** The strongest findings came from asking for the fastest way to solve the problem.
- **Fetch CRAN at cran.r-project.org**, not at mirrors or rdrr.io.
