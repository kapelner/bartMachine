# The graft index is refreshed after pulls; the libgomp note of the JavaScript README

## FINISHED: 2.3.0, Agents
- [x] **A hook that refreshes the graft index.** `scripts/refresh_graft_index.sh`, called by the `post-merge` and `post-rewrite` hooks (merges,
      pulls, rebases; not amends), runs `graft build` detached, as it takes 6 to 7 s with graft's cache and 70 s without. One build runs and at
      most one waits; it takes graft's own lock (`graft/.cache/.sync.lock`), so it never overlaps the refresh of graft's agent hooks either. It
      does nothing without graft or without an index, and refreshes only the checkout or worktree it runs in. `graft/` is git-ignored, and
      the build is told to leave `.gitignore` and `.ignore` alone, so the tree stays clean. Tested in a throw-away clone: fast-forward and true
      merges, `pull --rebase`, amend, five pulls in a row (two builds, one after the other), a held and a stale lock, linked worktrees
      with and without an index, graft missing or failing; the hooks' exit codes are those of `rebuild_after_pull.sh` as before. Not covered: a merge
      with conflicts, which git ends with a commit and so without `post-merge` (graft's queries refresh a stale index themselves).

## FINISHED: 2.3.0, Releasing the other languages: the work done once
- [x] **`libgomp.so.1` on minimal Linux images**: the JavaScript README says, under "Installing", that the addon needs it, that images such as
      `node:22-slim` lack it, what happens then and what to install. The note is in `javascript/README.src.md`, from which
      `scripts/build_readme.mjs` makes `README.md`, and in `README.md`. Not linked statically. Distroless images for Node are not affected:
      they are built on distroless `cc`, whose package list has `libgomp1`.

## ROADMAP
- Remove "A hook in `scripts/` that refreshes the graft index." (Smaller items).
- Remove "**`libgomp.so.1` on minimal Linux images**".
