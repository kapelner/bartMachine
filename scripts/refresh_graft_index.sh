#!/usr/bin/env bash
# Refreshes the graft index (graft/, git-ignored) of this checkout after an operation that changed many files. Called by the post-merge and
# post-rewrite hooks. It returns at once, always with 0 and without output: the build (about 7 s, 70 s without graft's cache) runs detached.
# Nothing happens without graft or without an index: `graft build` makes the first one, in each worktree its own.
set -u

refresh() {
  cache=graft/.cache
  mkdir -p "$cache" || return 0
  # One build runs and at most one waits. The waiting one starts after every change made so far, so any further one is superfluous.
  exec 9>> "$cache/refresh-queue.lock"
  flock -n 9 || return 0
  # graft's own lock, which its agent hooks and queries take but `graft build` does not. As in graft, a lock older than 5 minutes was left
  # behind by a process that died; the time limit below keeps ours from getting that old.
  lock="$cache/.sync.lock"
  tries=0
  until (set -C; echo "{\"pid\":$BASHPID}" > "$lock") 2> /dev/null; do
    tries=$((tries + 1))
    [ "$tries" -le 600 ] || return 0
    [ -z "$(find "$lock" -mmin +5 2> /dev/null)" ] || rm -f "$lock"
    sleep 1
  done
  trap 'rm -f "$lock"' EXIT
  exec 9>&-
  # The tracked .gitignore and .ignore stay as they are; DO_NOT_TRACK: no network access from a git hook
  DO_NOT_TRACK=1 nice timeout 280 graft build --no-gitignore --no-ignore .
}

command -v graft > /dev/null && command -v flock > /dev/null && command -v timeout > /dev/null || exit 0
top="$(git rev-parse --show-toplevel 2> /dev/null)" && cd "$top" || exit 0
[ -f graft/.graph/wiring.json ] || exit 0
# Git sets GIT_DIR and the like for its hooks, and GRAFT_DIR could name another checkout's index
unset $(git rev-parse --local-env-vars) GRAFT_DIR
(trap '' HUP; refresh) < /dev/null > /dev/null 2>&1 &
exit 0
