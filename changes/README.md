# Change entries waiting to be merged

When several agents work at once, none of them edits ROADMAP.md, FINISHED.md or bartMachine/NEWS.md directly. Each writes one
file here per change, `changes/<short-topic>.md`, and the integration step (a person, or an agent asked to integrate) merges
them all at once with `scripts/dev/merge_changes.sh` and deletes them. Concurrent edits to the shared documents then never happen.

A file has up to three sections; leave out the ones that do not apply. The text under each is pasted as it is.

```
# <one-line title of the change>

## NEWS: <section of NEWS.md, e.g. Corrections, New options, Other>
* The bullet, written for users.

## FINISHED: <the heading of FINISHED.md it goes under>
- [x] The entry, with the evidence (study, test, commit).

## ROADMAP
- Which item to tick or remove, or the new item and its version.
```

`scripts/dev/merge_changes.sh` prints the entries grouped by document and section, ready to paste;
`scripts/dev/merge_changes.sh --clean` deletes the entry files after they have been merged.
