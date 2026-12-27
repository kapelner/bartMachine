# Claims: who is working on which paths

Several agent sessions often work in this checkout at once. Before a large piece of work, a session writes a claim here; before
editing a file, every session reads the claims and leaves claimed paths alone (or asks the claiming session first). The claim
files themselves are git-ignored: they describe this checkout now, not the project.

One file per session, `<session name>.md`, deleted when the work is done:

```
session: <the name other sessions can message>
started: 2026-12-17T14:00Z
branch: v2.0.0
owns:
  - bartMachine/R/
  - bartMachine/tests/testthat/test-foo.R
reads only:
  - calibration/
until: <what "done" means, e.g. "2.1.0 submitted">
```

Rules:

- Claim directories or files, not whole repositories. Shared documents (ROADMAP.md, FINISHED.md, NEWS.md) are never claimed: write
  entries to `changes/` instead (see `changes/README.md`).
- One release line per checkout. Work on an older line (1.4.x) happens in its own worktree, never by switching this checkout.
- Never stage, commit or revert files claimed by another session, and never stage files you did not change.
- `scripts/dev/claims` lists the current claims and checks a path against them.
