# MATLAB is released on GitHub only, and the Yggdrasil recipe gets the release commit from the script

## FINISHED: 2.3.0, Releasing the other languages
- [x] **MATLAB: where the toolbox is published**, decided by the maintainer on 2026-12-22: as a GitHub release of kapelner/bartMachine
      (`release-matlab.yml`), without a repository of its own and without linking File Exchange, which would follow the releases of every language. An
      upload of the `.mltbx` to File Exchange by hand is optional, once its license terms are checked (`foreign_language_releases/matlab.md`).
- [x] **Julia: the release commit in the Yggdrasil recipe**: `foreign_language_releases/ready_releases.sh julia`, run on the release commit, writes
      `temp_install/julia/out/build_tarballs.jl` with its hash, checks the version, and warns of uncommitted changes or a commit not pushed.

## ROADMAP
- 2.3.0, "Releasing the other languages: the work done once": remove the decision on `kapelner/bartmachine-matlab` from the item **MATLAB** (and the item, if
  nothing else is left in it). In **Julia**, replace "Put the commit of the release into the Yggdrasil recipe" by: run `ready_releases.sh julia` on
  the release commit and submit the recipe it leaves.
