# The R package's folder is R/ instead of bartMachine/

## NEWS: Changes that break code
* The R package is now in the folder `R/` of the repository, as the packages for the other languages are in `python/`, `julia/`, ... To install it from GitHub, give `subdir = "R"`:
  `remotes::install_github("kapelner/bartMachine", subdir = "R")`. For 2.3.0 and older versions (`ref = "v2.3.0"`) it is still `subdir = "bartMachine"`. The package keeps its name, and installing it from CRAN or R-universe does not change.

## FINISHED: 2.3.1
- [x] The R package's folder moved from `bartMachine/` to `R/` (`git mv`, so that git follows every file), with every reference to it in the workflows, scripts, CMake files, language packages and documents. Copies and archives of the package are
      still called `bartMachine/`. `scripts/export_package.sh COMMIT DIRECTORY` writes the package of any commit, from either folder, which `scripts/dev/run install LIB REF`, `bit-identity`, the speed benchmark and the release script use.
      Records of the past keep the old paths: FINISHED.md, the entries of CHANGELOG.md on Java, patches in `calibration/` and the log of the algorithm research.

## ROADMAP
- Remove the section "The R package's folder moves from `bartMachine/` to `R/`" of 2.3.1 and its row in the table of versions.
- Outside the repository: when the move is on `master`, merge https://github.com/kapelner/kapelner.r-universe.dev/pull/1 right away (`"subdir": "R"` for bartMachine in `packages.json`), not before: R-universe builds from `master` and finds the package by
  this folder.
- The maintainers of the packages that use bartMachine: none is known to install it from GitHub; say it in the notes for 2.3.1.
