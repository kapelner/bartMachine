# The first runs of the release workflows on GitHub (2.3.0)

Every release workflow now also runs as a rehearsal, on pushes to the version branches that touch it or what it builds from: everything but
publishing. Publishing steps run on the release tags only. (`workflow_dispatch` cannot start a workflow whose file is not on `master`.)

The passed runs, MATLAB's included, and what is left of Julia are in FINISHED.md and ROADMAP.md already (2026-12-22). Still to merge:

## FINISHED: 2.3.0, Releasing the other languages
- [x] **Java: `theGarbageCollectorFreesModels` ran over its 120 s on a Windows runner** (run 51066541024), and `release-java.yml` runs it: it now makes 5 GB
      of models as measured in memory, not in the file, about a third of the copies (af0234c). A leak still shows: 1,630 copies take 6.4 GB when they
      are kept and 0.33 GB when they are freed, against the limit of 3 GB.

## NEWS
- MATLAB: `bartmachine` takes tables and categoricals in releases such as R2023b, and no longer crashes there on Windows.
