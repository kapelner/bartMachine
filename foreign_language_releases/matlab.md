# Releasing the MATLAB and Octave toolbox `bartmachine`

Part of [Releasing bartMachine for other languages](README.md), whose rules apply to every language.

## Start here

```sh
foreign_language_releases/ready_releases.sh --check matlab octave
```

For `matlab` it leaves two toolboxes in `temp_install/matlab/out/` (made by `matlab/package_toolbox.m`; "The two builds of the toolbox" below):
`bartmachine-X.Y.Z-sources-only.mltbx`, checked to hold no MEX file, and `bartmachine-X.Y.Z-partial-glnxa64.mltbx` with the Linux MEX file, which stands
for the full build of the release; `--check` runs `tests/runTests` in MATLAB.
For `octave` it leaves `temp_install/octave/out/bartmachine-X.Y.Z.tar.gz`, the Octave package ("Octave Packages" below); `--check` installs it with
`pkg install` into a scratch prefix, loads it and runs `tests/runTests` against the installed package. The files published are the ones `release-matlab.yml` makes from the tag, not these. Run the script on the release
commit (version set in `matlab/+bartmachine/version.m`, entry in `matlab/CHANGELOG.md`, committed, `git status --short` empty); every step below
assumes it ran cleanly there.

## Release, step by step

The toolbox is published as a GitHub release of kapelner/bartMachine. It has no repository of its own, and File Exchange is **not** linked to this one
(decided on 2026-12-22; "File Exchange without a link" below); an upload to File Exchange by hand is optional (step 6).

1. Only for the optional step 6, first release only: a MathWorks account with a MATLAB Central community profile ("Accounts and one-time setup" below),
   and a search of File Exchange for the title ("The name" below).
2. Check that `matlab/README.md` tells users to install `bartmachine-X.Y.Z-full.mltbx` from the GitHub release, which has the MEX files of every platform
   inside, and that `make` is needed only for the sources-only build.
3. Install the local toolboxes in a fresh MATLAB session and run the tests from the installed copy ("The two builds of the toolbox" below):
   `-partial-glnxa64` without compiling, `-sources-only` after `make`. Uninstall one before installing the other.
4. Tag and push. The tag starts `release-matlab.yml`: it builds and tests the MEX file on Linux, Windows, macOS arm64 and macOS Intel with
   MATLAB R2023b, packages both builds, tests the full one on each platform without compiling, checks the tag against `+bartmachine/version.m`, and
   creates the GitHub release with `bartmachine-X.Y.Z-full.mltbx`, `bartmachine-X.Y.Z-sources-only.mltbx` and the Octave package, not marked latest:

   ```sh
   git tag -a matlab-vX.Y.Z -m "bartmachine X.Y.Z for MATLAB"
   git push origin matlab-vX.Y.Z
   ```
5. Download the full `.mltbx` from the release and repeat step 3 with it on Windows and macOS, if you have them.
6. Optional, once the licence terms are checked: upload `bartmachine-X.Y.Z-sources-only.mltbx` of the release to File Exchange by hand, again for every
   new version ("The two builds of the toolbox" below has the steps and the licences). Never the full build: File Exchange refuses MEX files.
7. Optional, Octave Packages: a pull request to https://github.com/gnu-octave/packages that adds `packages/bartmachine.yaml` (for later
   versions, a new entry at the top of `versions`); see "Octave Packages" below.
8. Announce ("Announcing" below).

9. Only if the toolbox is on File Exchange (step 6), first release only: its download badge. File Exchange refuses robots, so its count is entered by hand:
   read it on the package's File Exchange page, write it with the date in `matlab.total` and `matlab.as_of` of `scripts/badges/counts.json`
   on `master`, and start `download-badges.yml` (`gh workflow run download-badges.yml`). Do the same from time to time after. Link the badge
   below to the package's page. Once the file `matlab.json` is on the branch `badges`, add the badge at the top of the repository's
   `README.md`, after the CRAN download badges, and to `matlab/README.md`, and check that it shows a number:

   ```markdown
   [![File Exchange downloads](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fkapelner%2FbartMachine%2Fbadges%2Fmatlab.json)](https://www.mathworks.com/matlabcentral/fileexchange/)
   ```

## Explanations

### The package and the sources of this file

Package: `matlab/` in kapelner/bartMachine, version 2.3.0: the package folder `+bartmachine`, a MEX file built by `make.m` (MATLAB and GNU
Octave) into `+bartmachine/+internal/`, tests in `matlab/tests`. Destinations: a GitHub release with the `.mltbx` toolbox, and
optionally File Exchange, by hand; for Octave, the Octave Packages index. Everything here was checked against the linked pages on 2026-12-18 unless a sentence is marked
"(not checked)" or "(could not verify: ...)". No MATLAB was available when these notes were written, so no MATLAB command here was run.

Three findings shape the plan:

- **File Exchange does not take MEX files.** MATLAB's packaging page says: "you cannot submit your package to File Exchange if it contains any of
  these types of files": "MEX files" and "Other binary executable files, such as DLL files or ActiveX controls"
  ([Create and share toolboxes](https://www.mathworks.com/help/matlab/matlab_prog/create-and-share-custom-matlab-toolboxes.html)). So the toolbox
  on File Exchange holds the sources and `make.m`, and the user compiles once. Prebuilt MEX files go on the GitHub release as separate downloads.
- **File Exchange follows the releases of the whole repository.** kapelner/bartMachine also releases the R package and other languages. How
  File Exchange treats a release whose tag is not a plain version number, or which belongs to another language, is not documented (could not
  verify). So this repository is not linked to it.
- **The packaging script is `matlab/package_toolbox.m`** (MATLAB R2023a or later: `matlab.addons.toolbox.ToolboxOptions`). It holds the toolbox
  identifier, generated once on 2026-12-18, and `MinimumMatlabRelease` R2023b, takes the version from `+bartmachine/version.m`, and lists the
  files one by one, so the `.mltbx` has sources only. `matlab/README.md` and `matlab/doc/GettingStarted.m` exist.

### What the script does for MATLAB and Octave

`ready_releases.sh matlab` copies the engine into `matlab/engine` (`bindings/vendor.py`, which needs python3, g++ and R with RcppEigen, BH and
dqrng, or `BART_INCLUDE_DIRS`: see the top of `bindings/vendor.py`; the engine is git-ignored and must be inside the toolbox), runs `make` in
MATLAB, runs `package_toolbox` into `temp_install/matlab/out/` for both builds, and fails if the sources-only one lists a MEX file. Because
`package_toolbox.m` lists the files one by one, the MEX file just built and any object files stay out of the toolbox without being deleted
first. `ready_releases.sh octave` builds no package (it needs `DESCRIPTION`, `COPYING`, `inst/` and a Makefile); with `--check` it copies the
engine and runs `make` and the tests in `octave-cli`.

The full build of the release is made by CI only, since it needs the MEX files of all four platforms.

### Packaging

The programmatic way exists since R2023a
([packageToolbox](https://www.mathworks.com/help/matlab/ref/matlab.addons.toolbox.packagetoolbox.html)); `package_toolbox.m` uses it, with the
properties of the [ToolboxOptions](https://www.mathworks.com/help/matlab/ref/matlab.addons.toolbox.toolboxoptions.html) page: `ToolboxName`,
`ToolboxVersion`, `Summary` (which says that `make` must be run once after installing and that a C++17 compiler is needed), `AuthorName`,
`ToolboxMatlabPath`, `ToolboxGettingStartedGuide`, `MinimumMatlabRelease`, `SupportedPlatforms` and `OutputFile`, and `ToolboxFiles` for the
explicit file list. By default a toolbox takes the files of the folder (the default and the exact form of `ToolboxFiles`: not checked). What
it holds: `+bartmachine` (no MEX file), `make.m`, `src/`, `engine/`, `tests/`, `doc/GettingStarted.m`, `Contents.m`, `README.md`,
`CHANGELOG.md`, `TESTED.md` and `LICENSE`; not the vignette and its helpers, nor `build/`. The Getting Started guide: the packaging page expects
"a live script named `GettingStarted.m` in a `doc` subfolder"; in older releases live scripts were `.mlx` files (not checked).

A `.mltbx` is a zip archive (Open Packaging Conventions, says the comment in `release-matlab.yml`; not checked), so `unzip -l bartmachine-X.Y.Z.mltbx` should list `engine/VERSION` and no `*.mex*`
file; the script and `release-matlab.yml` check both. Installing: `matlab.addons.toolbox.installToolbox`
([installToolbox](https://www.mathworks.com/help/matlab/ref/matlab.addons.toolbox.installtoolbox.html)); from R2026b MathWorks recommends
`mpminstall`, and `mpmuninstall` to remove.

### Accounts and one-time setup

1. A MathWorks account with a MATLAB Central community profile: log in at https://www.mathworks.com/matlabcentral/fileexchange/ and create the
   profile when asked ([About File Exchange](https://www.mathworks.com/matlabcentral/content/fx/about.html)). Whether MathWorks requires two-factor
   authentication: not checked.
2. For the GitHub release: nothing but the right to push the tag.
3. A toolbox identifier. It is generated and written in `matlab/package_toolbox.m` (`a2bf801f-7820-44cb-9a64-e4b5ff4afa08`); never change it: it
   is the creation argument `identifier` of `ToolboxOptions`. That MATLAB uses it to recognize a new version of the same toolbox is the reason to
   keep it (not checked on the page). A new one would be made with `python3 -c "import uuid; print(uuid.uuid4())"`.
4. Octave Packages needs nothing but the GitHub account: an entry is a pull request to https://github.com/gnu-octave/packages.

### The name

File Exchange has no registry of unique names (not checked: the "About" page states no naming rule). Submissions are found by title and tags, so
search before choosing the title:

```text
https://www.mathworks.com/matlabcentral/fileexchange/?q=bartmachine
https://www.mathworks.com/matlabcentral/fileexchange/?q=bayesian+additive+regression+trees
```

The search was not run for these notes (could not verify: a request to mathworks.com/matlabcentral made with curl on 2026-12-18 was refused with
HTTP 403; the form of the search URL is from memory). What must be unique on the user's machine is the package folder: a second toolbox with a
folder `+bartmachine` on the path would clash (not checked in the documentation).

Octave Packages: the entry is the file `packages/bartmachine.yaml`, and the name must be lower case. The index page
https://gnu-octave.github.io/packages/ was read on 2026-12-18 only as far as the letter "f" and had no BART package there; check the whole list,
and https://github.com/gnu-octave/packages/tree/main/packages for the file name, before the pull request.

### The two builds of the toolbox

`matlab/package_toolbox.m` makes both, from the same files and with the same toolbox identifier:

| File | MEX files | For |
|---|---|---|
| `bartmachine-X.Y.Z-full.mltbx` | Linux, Windows, macOS on Apple silicon and Intel | the GitHub release: the main download, nothing to compile |
| `bartmachine-X.Y.Z-sources-only.mltbx` | none | File Exchange, which refuses MEX files; users run `make` once. Also on the GitHub release |
| `bartmachine-X.Y.Z-partial-<platforms>.mltbx` | those found | local tries only (`package_toolbox(out, mexFolder, 'partial')`), never published |

The shared identifier makes them one toolbox to MATLAB, so it never has both. With two identifiers both would be installed, with two folders
`+bartmachine` on the path of which one silently wins. Two consequences:

- To change to the other build of the same version, uninstall first (`matlab.addons.uninstall('bartmachine')`). Tried in R2026b on 2026-12-22:
  `installToolbox`, `matlab.addons.install` (also with `'overwrite'`) and `mpminstall` (also with `AllowVersionReplacement`) all leave the installed
  build in place, mostly without a word. A version number of the full build's own, such as 2.3.0.1, is refused ("not a valid semantic version").
- Whoever has the full build and then installs the sources-only build of a later version, for example from File Exchange inside MATLAB, has no MEX file
  in it and is told to run `make` or to install the full build.

R2026b installs a toolbox read-only; `make` therefore makes the folder of the MEX file writable first.

**Where they come from.** Those published are made by `release-matlab.yml`: its job `toolbox` collects the MEX files of the four `mex` jobs, builds
both files (it fails if a platform is missing, or if the sources-only one holds a binary file) and tests the sources-only one, installed and compiled
with `make`, on Linux; its job `full` installs the full one on each of the four platforms and runs the tests without compiling. The artifacts are
`matlab-toolbox-full` and `file-exchange-upload`. Only a tag `matlab-vX.Y.Z` makes a release with them; pushes and `workflow_dispatch` stop before.

**Testing them by hand.** `ready_releases.sh --check matlab` leaves the sources-only build and `-partial-glnxa64` in `temp_install/matlab/out/`, unpacks
each and runs its tests, with `make` for the first only. On another machine, in a fresh MATLAB session:

```matlab
matlab.addons.toolbox.installToolbox('bartmachine-X.Y.Z-full.mltbx')
root = fileparts(fileparts(which('bartmachine.bartMachine')));      % for the sources-only build now: cd(root); make
addpath(fullfile(root, 'tests')); runTests                  % the tests with reference models need BARTMACHINE_REFERENCE, a checkout's bindings/reference
```

**What the MEX files need.** Each is built with R2023b, the oldest release supported (`MinimumMatlabRelease`).

- Linux: glibc 2.35 or later (they are built on Ubuntu 22.04; RHEL 9 has 2.34, so it needs `make`) and the system's `libgomp.so.1`, which MATLAB
  does not bring. GCC's C++ runtime is linked statically. `make.m` links with `-z noexecstack` and the workflow checks it: R2023b's `mex` otherwise
  gave a file that asks for an executable stack, which glibc 2.41 and later refuse to load.
- Windows: `MSVCP140.dll`, `VCRUNTIME140.dll`, `VCRUNTIME140_1.dll` and `VCOMP140.dll` (OpenMP), of the Visual C++ redistributable. Not checked: a
  machine where nothing installed the redistributable.
- macOS 11 or later, only libraries of macOS and MATLAB; one thread. The Apple silicon file has the linker's ad hoc signature, the Intel one none,
  and neither is notarized. Not checked: whether a browser's quarantine mark on the `.mltbx` reaches the MEX file that MATLAB unpacks, so that Gatekeeper
  blocks it. If it does, `xattr -dr com.apple.quarantine <toolbox folder>` clears it; the toolbox's error message on macOS says so.
- All use `libut`'s `utIsInterruptPending`, which MathWorks does not document. A release without it would refuse the MEX file; `make` then builds without.

**Uploading to File Exchange by hand (optional).** Settle the licence first: File Exchange says that "a BSD license is the only supported license for code
posted directly", and adds it to what is uploaded; other licences are allowed only for submissions connected to GitHub or linked to an external website
([About File Exchange](https://www.mathworks.com/matlabcentral/content/fx/about.html), read 2026-12-22). What the toolbox holds:

| Part | Licence, as its files state it |
|---|---|
| the toolbox and the engine (`LICENSE`) | MIT, (c) Adam Kapelner |
| `engine/include/Eigen` | MPL 2.0; ten files (`*_BLAS.h`, `Assign_MKL.h`, `MKL_support.h`) and `misc/lapacke.h` BSD 3-clause, Intel; `Default/BFloat16.h` Apache 2.0; parts of `Default/Half.h` a BSD-style licence, Fabian Giesen |
| `engine/include/boost` | Boost Software License 1.0 |
| `engine/include/xoshiro.h` | public domain (CC0 1.0) |
| `engine/cpp/bart_font.h` (glyphs of DejaVu Sans) | the licence of DejaVu Sans (Bitstream Vera and Arev; DejaVu's changes public domain), in `engine/LICENSES` |

If the terms allow it:

1. Take `bartmachine-X.Y.Z-sources-only.mltbx` from the GitHub release (or the artifact `file-exchange-upload` of its run: `gh run download <run-id> -n
   file-exchange-upload`). Not the full one: File Exchange refuses MEX files.
2. Log in at https://www.mathworks.com/matlabcentral/fileexchange/, choose "Publish" and upload the file from your computer. Do not connect GitHub.
3. Check the title, summary and description, which come from the file (not checked): the description says that `make` must be run and that the
   ready-to-run build is on the GitHub releases page. Add the tags.
4. For a later version, upload its sources-only file to the same submission (the pages of the form: not checked).

### MEX files per platform

MEX files are platform-specific ([Build C MEX programs](https://www.mathworks.com/help/matlab/matlab_external/build-c-mex-programs.html)). The
extensions ([mexext](https://www.mathworks.com/help/matlab/ref/mexext.html)):

| Platform | File |
|---|---|
| Windows | `bartmex.mexw64` |
| Linux | `bartmex.mexa64` |
| macOS, Apple silicon | `bartmex.mexmaca64` |
| macOS, Intel | `bartmex.mexmaci64` in older releases; from R2026a `mexext` no longer returns it, because MATLAB is no longer available for Intel Macs |
| Octave | `bartmex.mex`, built on the user's machine against their Octave |

What users expect: a toolbox that works after installation. With a MEX file that is only possible if the binaries are inside, and File Exchange
does not allow that. So there are two builds ("The two builds of the toolbox" above):

1. **The sources-only build**, for File Exchange. The user runs `mex -setup C++` once and then `make`.
2. **The full build**, for the GitHub release, with the MEX files of the four platforms inside. `release-matlab.yml` builds them with
   [matlab-actions/setup-matlab](https://github.com/matlab-actions/setup-matlab) and `matlab-actions/run-command`; for public repositories MATLAB is
   licensed automatically there. The runners are pinned to systems whose compilers R2023b knows (the header of the workflow).
3. `make.m` compiles with `-R2018a`. Which MATLAB releases can load a MEX file built by a newer release was not checked: build with the oldest
   release you want to support, and set that as `MinimumMatlabRelease`. The workflow builds with R2023b (the first native on Apple silicon),
   the release `package_toolbox.m` sets.

In `ToolboxOptions`, `SupportedPlatforms` has the fields `Win64`, `Glnxa64`, `Mac` and `MatlabOnline`. Set `MatlabOnline` to false unless the
build has been tried there (a compiler in MATLAB Online: not checked).

### OpenMP on macOS

Apple's compiler has OpenMP switched off and Apple ships no `libomp` ([R for macOS: OpenMP](https://mac.r-project.org/openmp/)). `make.m`
therefore leaves OpenMP out on every Mac (`openmp = ... && ~ismac`), in MATLAB and in Octave: the toolbox runs on one thread there, with the same
results. A multi-threaded macOS MEX file would have to carry `libomp` with it (statically linked, or the dylib beside the MEX file); that is not
built today. On Linux the MEX file links GCC's `libgomp`, on Windows MSVC's OpenMP runtime; whether these can conflict with the OpenMP library
MATLAB itself loads was not checked.

### Trusted publishing or tokens

Neither is needed: the workflow makes the GitHub release with its own token, and File Exchange has no OIDC and no upload tokens for this purpose
(not checked). For reference, how a link to a repository would work, which is not used here
([About File Exchange](https://www.mathworks.com/matlabcentral/content/fx/about.html),
[GitHub Releases in File Exchange](https://www.mathworks.com/matlabcentral/discussions/highlights/132204-github-releases-in-file-exchange)):

1. On your File Exchange account page choose "Publish", then link a GitHub repository.
2. Choose the connection "GitHub Releases" (recommended by MathWorks). The other choice, "Default Branch", publishes every commit within 24 hours,
   which is wrong for a toolbox that needs a built `.mltbx`.
3. From then on, every new release that File Exchange accepts updates the submission. If the release has a `.mltbx` file attached, File Exchange
   serves that file; without one it serves the release's zip.
4. Version numbers have the form major.minor.patch (patch optional), each part under six digits; labels such as `2-beta` are not recognized. The
   version inside the `.mltbx` should equal the release's version.
5. License: code uploaded directly gets a BSD license; for a GitHub-linked submission other licenses are allowed, so MIT stays. Keep `LICENSE` in
   the repository root.

A user report on MATLAB Answers says that a `.mltbx` attached after File Exchange had already picked up the release was ignored (found by search,
not an official page: not checked). `release-matlab.yml` creates the release with the files attached in one `gh release create`.

### File Exchange without a link

Decided by the maintainer on 2026-12-22: no repository of the toolbox's own, and no link from File Exchange to kapelner/bartMachine. A linked File
Exchange follows every release of the repository (point 3 above), and here those are also R's and the other languages', with tags such as
`matlab-vX.Y.Z` that it may not read as versions (point 4): it could offer another language's release as the toolbox.

The GitHub release has everything a user needs. An upload to File Exchange by hand only makes the toolbox easier to find. Before the first one, settle
the license: code uploaded directly gets a BSD license (point 5), while the toolbox is under the MIT license and holds third-party sources in
`engine/` with licenses of their own (`engine/LICENSES`). If the terms do not allow that, leave File Exchange out.

### Dry run

File Exchange has no test instance (not checked). What can be tried without publishing:

- Step 3, on each platform: install the `.mltbx`, compile, test, uninstall.
- `release-matlab.yml` run by hand (`workflow_dispatch`) builds, tests and packages without a release.
- `gh release create ... --draft` makes a draft release to look at.
- Octave: `ready_releases.sh --check octave` builds the package tarball, installs it with `pkg install` into a scratch prefix and runs the
  tests against it.

### Review and automated checks

- **File Exchange:** the "About" page describes no review before publication. It says that people who download GitHub-linked files "are
  responsible for validating the content and licensing of these files". Afterwards users rate (one to five stars) and comment in public, and
  offensive comments are removed. The rule against MEX and other binary files is stated in the MATLAB documentation; whether it is enforced by a
  person, by a scan, or only on complaint: could not verify.
- **Octave Packages:** every pull request is checked automatically by GitHub Actions and must then be approved and merged by a member of the
  gnu-octave organization ([CONTRIBUTING.md](https://github.com/gnu-octave/packages/blob/main/CONTRIBUTING.md)). The Ubuntu and Fedora packages
  named in the YAML file are installed during that check.

### Announcing

1. Without File Exchange the toolbox is not found from inside MATLAB (the Add-Ons panel), so link the GitHub release in the READMEs and on the
   package's site. File Exchange is where MATLAB users look; if it is uploaded there, choose tags with care: concise nouns, spelled out, comma
   separated, and put its link in the repository's README.
2. MATLAB Central has discussion areas; whether announcements of toolboxes are welcome there: not checked.
3. A GitHub release with the changelog (`release-matlab.yml` writes the section of `matlab/CHANGELOG.md` for the version into it).

### Octave Packages

**Does it fit?** The index (https://gnu-octave.github.io/packages/) lists a package by one YAML file with `description`, `links` (license with
its SPDX identifier, repository, documentation, issue tracker), `maintainers`, and `versions`, each with `id`, `date`, `sha256`, `url` of a
tarball or zip, and `depends`. A dependency `"pkg"` declares that Octave's `pkg` tool can install it; packages that do not follow the Octave
package format must link to their own installation instructions. The CONTRIBUTING page states no license condition.

**The package.** `pkg install` works: the release attaches a real Octave package, `bartmachine-X.Y.Z.tar.gz`, built from the same `matlab/`
sources ([Creating packages](https://docs.octave.org/latest/Creating-Packages.html)):

| In the tarball | From |
|---|---|
| `DESCRIPTION` (name, version, `Categories`, which `pkg` requires without an `INDEX` file) | `matlab/octave/DESCRIPTION`; `scripts/sync_version.py` keeps its `Version` |
| `COPYING` | `matlab/LICENSE` (MIT) |
| `inst/+bartmachine/`, `inst/Contents.m` | `matlab/`, without MEX files |
| `src/bartmex.cpp`, `src/engine/`, `src/Makefile` | `matlab/src/bartmex.cpp`, `bindings/vendor.py`, `matlab/octave/Makefile` |

The Makefile compiles the MEX file with `mkoctfile --mex` and the flags of `make.m` straight into `inst/+bartmachine/+internal/bartmex.mex`,
which `pkg install` then copies with `inst/`: so `bartmachine.internal.bartmex` is found as in a checkout. Checked on 2026-12-20 with Octave 11.1:
`pkg install` into a scratch prefix put the MEX file at `<prefix>/bartmachine-2.3.0/+bartmachine/+internal/bartmex.mex`, `pkg load bartmachine`
worked, and MATLAB's whole test suite passed against the installed package (59 tests, the reference fits included). `ready_releases.sh --check
octave` repeats that; `release-matlab.yml` builds the same tarball, tests it the same way on Ubuntu and attaches it to the GitHub release.

**The index entry**, first release only: a pull request to https://github.com/gnu-octave/packages adding `packages/bartmachine.yaml`, with
`"pkg"` in `depends` (it says `pkg install` can install it, and the index's automatic check then installs it). Its `url` is the release
asset, not GitHub's automatic source archive, which lacks the engine (git-ignored):

```yaml
---
layout: "package"
permalink: "bartmachine/"
description: >-
  Bayesian additive regression trees (BART) for regression and classification, with the C++ engine of the R package bartMachine.
icon: "https://raw.githubusercontent.com/kapelner/bartMachine/master/bartMachine/man/figures/logo.png"
links:
- icon: "far fa-copyright"
  label: "MIT"
  url: "https://github.com/kapelner/bartMachine/blob/master/matlab/LICENSE"
- icon: "fas fa-rss"
  label: "repository"
  url: "https://github.com/kapelner/bartMachine"
- icon: "fas fa-book"
  label: "package documentation"
  url: "https://github.com/kapelner/bartMachine/tree/master/matlab"
- icon: "fas fa-bug"
  label: "report a problem"
  url: "https://github.com/kapelner/bartMachine/issues"
maintainers:
- name: "Adam Kapelner"
  contact: ""
versions:
- id: "2.3.0"
  date: "YYYY-MM-DD"
  sha256: "<sha256sum of bartmachine-2.3.0.tar.gz from the release>"
  url: "https://github.com/kapelner/bartMachine/releases/download/matlab-v2.3.0/bartmachine-2.3.0.tar.gz"
  depends:
  - "octave (>= 6.0.0)"
  - "pkg"
---
```

The field names follow the index's template as described above (not re-checked against its newest template: compare with an existing entry
before opening the pull request; the logo path and the contact are placeholders to confirm). Users then install with
`pkg install "https://github.com/kapelner/bartMachine/releases/download/matlab-vX.Y.Z/bartmachine-X.Y.Z.tar.gz"` (a C++17 compiler is needed).

### Later releases and withdrawing a bad one

- New version: bump the version in `+bartmachine/version.m` (the packaging script reads it there; the identifier stays), update the changelog,
  run the script on the new release commit and repeat the steps. If the toolbox is on File Exchange, upload the new `.mltbx` there by hand. For Octave Packages add
  the new entry at the top of `versions` in the YAML file by pull request (the first entry is the one recommended to users).
- File Exchange keeps a version history of a submission (not checked). Withdrawing one bad version: upload a fixed one at
  once. How to delete a version or a whole submission: could not verify (not on the "About" page).
- Octave Packages: a pull request that removes the bad entry from `versions`.
- A GitHub release can be deleted, but a `.mltbx` that users already installed stays installed: describe the problem in the release notes of the
  fixed version.
