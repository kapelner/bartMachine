# Releasing bartMachine for other languages

How to release the packages of bartMachine for Python, JavaScript, MATLAB, Julia, Java, Ruby, C#, Rust, Go, PHP, Stata, Erlang and Swift to the
community of each language. The R package is released to CRAN as before (`CONTRIBUTING.md`, `scripts/release_tarball.sh`); nothing here changes
that.

Each language has a folder at the root of the repository (`python/`, `javascript/`, ...) holding a complete package: its code, tests, guide (the
counterpart of R's vignette, in the form its community expects), `README.md`, `CHANGELOG.md`, `LICENSE` and `TESTED.md`, which says what was run
where and what was not. What they share is in `bindings/`: the C++ and C interfaces to the engine, the reference models that every package must
reproduce bit for bit, the plot renderer, and `vendor.py`, which copies the engine into a package.

The files of this folder, one per language, were written by the agents that built the packages, from the official documentation of each registry, checked on 2026-12-18.
Steps that could not be checked are marked where they appear. Nothing has been published yet: the first releases are planned with 2.3.1, and 2.3.0 is a release of the R package only. The R package's release to CRAN is described in
`R.md`.

## Who does what

- **`ready_releases.sh` builds and tests on this machine, and publishes nothing.** It is the check before a tag: it copies the engine into each
  package, builds what each registry takes, checks it, and with `--check` runs the packages' tests and the registries' dry runs.
- **A pushed tag `<lang>-vX.Y.Z` makes CI publish.** Each release workflow in `.github/workflows/` checks the tag against the package's
  manifest and its major.minor against `bartMachine/DESCRIPTION`, builds the artifact again from the tagged commit, tests that artifact (not
  only the source tree) against the reference models, and only then publishes it. `tag_release.sh` makes and pushes the tags.
- **CRAN and SSC are submitted by hand**, from the files `ready_releases.sh` builds: the R tarball through CRAN's web form (`R.md`), the Stata
  zip by e-mail to SSC (`stata.md`). Julia goes through Registrator and Yggdrasil (`julia.md`).

| Language | Tag | Workflow | Publishes to |
|---|---|---|---|
| Python | `python-vX.Y.Z` | `release-python.yml` | TestPyPI, then PyPI after approval (trusted publishing) |
| JavaScript | `javascript-vX.Y.Z` | `release-js.yml` | npm (trusted publishing, after a first release by hand) |
| MATLAB, Octave | `matlab-vX.Y.Z` | `release-matlab.yml` | a GitHub release (Octave package attached); File Exchange optionally, by hand |
| Java | `java-vX.Y.Z` | `release-java.yml` | Maven Central (waits for Publish on the portal) |
| Ruby | `ruby-vX.Y.Z` | `release-ruby.yml` | RubyGems.org (trusted publishing) |
| C# | `csharp-vX.Y.Z` | `release-csharp.yml` | nuget.org (trusted publishing) |
| Rust | `rust-vX.Y.Z` | `release-rust.yml` | crates.io (trusted publishing, after a first release by hand) |
| Go | `go-vX.Y.Z` | `release-go.yml` | the tag `go/vX.Y.Z` on a release branch, the Go module proxy |
| PHP, Swift | `php-vX.Y.Z`, `swift-vX.Y.Z` | `split-php-swift.yml` | the tag `X.Y.Z` in the split repository (Packagist, Swift Package Index) |
| Erlang | `erlang-vX.Y.Z` | `release-erlang.yml` | Hex (API key `HEX_API_KEY`) |
| Stata | `stata-vX.Y.Z-beta` | `release-stata.yml` | GitHub: the branch `stata-net`, which `net install` reads, and a release; SSC by e-mail |
| Julia | `BartMachine-vX.Y.Z` (TagBot) | `julia-tagbot.yml` | the General registry (Registrator) |
| R | `vX.Y.Z` | none | CRAN (web form) |

## How a release goes

1. **Commit.** Set the package's version in its manifest (`python3 scripts/sync_version.py --check` must pass), add the entry to its
   `CHANGELOG.md` and `TESTED.md`, commit, and leave `git status` clean.
2. **`foreign_language_releases/ready_releases.sh --check <lang>`** on that commit. It builds the artifacts into
   `foreign_language_releases/temp_install/<lang>/out/` (git-ignored) and runs the tests; a summary at the end says what each language made.
   It builds from the working tree, uncommitted changes included, which is why step 1 comes first. It makes only Linux x86-64 binaries (the
   other platforms' come from the workflows).
3. **`foreign_language_releases/tag_release.sh X.Y.Z <lang>...`** (`--dry-run` first). It checks the clean tree, `sync_version.py --check`
   and that every named package's manifest says X.Y.Z (Stata's X.Y.Z-beta), prints the tags, asks, then creates them on HEAD and pushes them
   to origin (at most three per push: GitHub starts no workflow for the tags of a push that creates more than three). It never makes a plain
   `vX.Y.Z`, and refuses `R` and `julia`.
4. **CI publishes.** Watch the runs under Actions; approve the environments that ask for it (`pypi`, and any you gave a reviewer). The
   GitHub releases the workflows make are not marked latest, so the R package's stays the repository's latest.

`<lang>` is one or more of `R python javascript matlab octave java ruby csharp rust go php swift erlang stata julia` for `ready_releases.sh`
(no language: all of them; `julia` has nothing to build), and the same names without `R` and `julia` for `tag_release.sh` (`octave` is
tagged with `matlab`). Each language's file starts from what `ready_releases.sh` leaves.

## What the maintainer sets up once

Nothing here can be done by a workflow. "Environment", "secret" and "variable" are those of kapelner/bartMachine on GitHub (Settings). The steps are in each language's file.

| Language | Accounts and settings at the registry | On GitHub |
|---|---|---|
| Python | PyPI and TestPyPI accounts; on each a pending trusted publisher (workflow `release-python.yml`, environment `pypi` resp. `testpypi`) | environments `testpypi` and `pypi` (with a required reviewer) |
| JavaScript | npm account; the first release by hand, then the trusted publisher (workflow `release-js.yml`, environment `npm`; it must publish within 2 days) | environment `npm`; then the variable `NPM_TRUSTED_PUBLISHING` = `true` |
| MATLAB, Octave | none; for the optional upload to File Exchange a MathWorks account | none |
| Julia | the Registrator app; the pull request to Yggdrasil | a deploy key with write access (`DocumenterTools.genkeys`), its private part in the secret `DOCUMENTER_KEY` |
| Java | Maven Central account, namespace and user token; a GPG key whose public part is on a key server; press Publish on the portal after the run | environment `maven-central` with the secrets `MAVEN_CENTRAL_USERNAME`, `MAVEN_CENTRAL_PASSWORD`, `MAVEN_GPG_PRIVATE_KEY`, `MAVEN_GPG_PASSPHRASE` |
| Ruby | RubyGems.org account; a pending trusted publisher (workflow `release-ruby.yml`, environment `rubygems`) | environment `rubygems`; the variable `RUBYGEMS_OWNER_ID` |
| C# | nuget.org account; a trusted publishing policy (workflow `release-csharp.yml`, environment `nuget`), or the first push by hand | environment `nuget`; the secret `NUGET_USER` |
| Rust | crates.io account; the first release by hand, then trusted publishing for both crates (workflow `release-rust.yml`, environment `crates-io`) | environment `crates-io` |
| Go | none | none |
| PHP | Packagist account; submit the split repository | the empty repository `kapelner/bartmachine-php` with a deploy key with write access, its private part in the secret `PHP_SPLIT_DEPLOY_KEY` |
| Swift | the Swift Package Index: an issue that adds the package | the empty repository `kapelner/bartMachine-swift` with a deploy key with write access, its private part in the secret `SWIFT_SPLIT_DEPLOY_KEY` |
| Erlang | Hex account and an API key | environment `hex`; the secret `HEX_API_KEY` |
| Stata | none for GitHub (SSC takes the package by e-mail) | none |
| The MCP servers | see `mcp_releases/`: a pending trusted publisher on PyPI, and npm after a first release by hand | environments `pypi` and `npm`; the variable `NPM_MCP_TRUSTED_PUBLISHING` = `true` |

## Rules for every language

- **Versions.** Every package's major.minor is that of `bartMachine/DESCRIPTION`, the engine's: the packages of 2.3.x hold an engine of 2.3.
  Within 2.3.x, options, models and kinds of model files may be added (the maintainer's decision of 2026-12-27), but what was there before keeps its results,
  bit for bit for a seed, and every file of an earlier 2.3.x can be read. A file with a newer kind of model needs a version that has it; older ones refuse it
  with a message. A change of existing results or of the format of existing files raises the minor number. `scripts/sync_version.py` writes the major.minor into every manifest (a new one
  makes X.Y.0) and `--check` fails on a different one; the release workflows and `tag_release.sh` refuse a tag of another major.minor. The
  patch number is each package's own: a fix to one language's layer alone is released as X.Y.(Z+1) of that language only, and a new R patch
  release is no reason to release the others. A new
  major.minor of DESCRIPTION is a new minor release of every package. An engine with additions only (a new patch number) reaches a language with that language's next
  release, whose number need not be the engine's: `CHANGELOG.md` says which engine it holds.
  Stata's version carries the suffix `-beta` (X.Y.Z-beta). Go, PHP and Swift have no version in a file: their tag is their version. Every
  package reports the version of the engine it contains (`bart_version()`).
- **Tags.** Plain `vX.Y.Z` tags are the R package's, made by hand with the CRAN release; nothing else makes them. Every other release is tagged
  `<folder>-vX.Y.Z` (`python-v2.3.1`, `javascript-v2.3.2`, `stata-v2.3.1-beta`, ...), X.Y being DESCRIPTION's major.minor, and the tag is
  what starts the language's release workflow. Exceptions that the tools impose: Go's module in `go/` needs `go/vX.Y.Z`, which
  `release-go.yml` makes on a release branch when the tag `go-vX.Y.Z` is pushed; Julia's TagBot makes `BartMachine-vX.Y.Z` by itself after
  the registry has merged a version; and the split repositories of PHP and Swift (Composer and SwiftPM read a package only from the root of a
  repository) get the tag `X.Y.Z` from `split-php-swift.yml` when `php-vX.Y.Z` or `swift-vX.Y.Z` is pushed. A pushed tag is never moved or
  reused: a bad release is followed by the next patch number.
- **Before every release of any language:**
  1. `scripts/dev/run checks` and `scripts/dev/run test-cpp` pass, and `sha256sum -c SHA256SUMS` in `bindings/reference/` is clean.
  2. `CHANGELOG.md` and `TESTED.md` of the package are updated (the platforms and versions on which the release was tested) and committed with
     the new version.
  3. `foreign_language_releases/ready_releases.sh --check <lang>` passes on that commit. It vendors the engine from the commit, so the engine in
     the package is that commit's, and runs the package's tests, which compare the reference models exactly. A difference in the last bit means
     a different engine, not a rounding detail: stop and find out why. The release workflow runs the reference tests again, on the artifact it
     is about to publish.
- **Prebuilt binaries.** Where a registry takes binaries (PyPI wheels, npm prebuilds, gems for platforms, NuGet runtimes, Maven classifiers,
  Yggdrasil for Julia, plugins for Stata), they are built in CI on Linux, macOS and Windows, never on a developer's machine. Where it does not (crates.io, Go modules,
  Hex, Composer, the Swift Package Index, MATLAB File Exchange), the package compiles the engine on the user's machine, which needs a C++17
  compiler; its README says so.
- **CI and the work done once.** The workflows that every release below needs are in `.github/workflows/`. The tests pass on GitHub, and the release workflows
  have run there as rehearsals (everything but publishing; FINISHED.md, 2.3.0, "Releasing the other languages: the work done once"): `languages.yml` (tests of every language, the comparison with the reference models, the Rust and Erlang dry runs),
  `native-libraries.yml` (the five platforms' `libbart`, reused by the release workflows), `release-python.yml`, `release-js.yml`,
  `release-matlab.yml`, `release-java.yml`, `release-ruby.yml`, `release-csharp.yml`, `release-rust.yml`, `release-go.yml`,
  `split-php-swift.yml`, `release-erlang.yml`, `julia-tagbot.yml` and `julia-docs.yml`. Their publishing steps run for the first time
  with the first release of each language: expect fixes there. The header comment of each release workflow lists what the maintainer sets up once (environments, trusted
  publishers, secrets).
- **Accounts.** Use the maintainer's own accounts, with two-factor authentication, and trusted publishing (short-lived tokens from GitHub
  Actions) wherever the registry offers it. A first release is often by hand, because several registries can set up trusted publishing only for
  a package that exists.
- **Names.** `bartmachine` (and `BartMachine` where a community capitalizes) was free on every registry checked on 2026-12-18; check again on the
  day, since nothing reserves a name before the first publish.
- **Order.** Python first (the largest audience), then JavaScript, Julia and the rest as demand shows. Stata goes out as a beta
  from GitHub first (it runs in StataNow 19.5 on Linux) and to SSC after a run in Stata on Windows; Stata 14 to 18 and macOS stay untested.

## At a glance

| Language | Folder | Registry | Package | Tag | Binaries | First release | `ready_releases.sh` leaves in `temp_install/<lang>/out/` |
|---|---|---|---|---|---|---|---|
| [Python](python.md) | `python/` | PyPI | `bartmachine` | `python-vX.Y.Z` | wheels from CI (cibuildwheel) | TestPyPI first, then PyPI through trusted publishing | sdist and a `linux_x86_64` wheel (not uploadable: CI makes the wheels) |
| [JavaScript](javascript.md) | `javascript/` | npm | `bartmachine` | `javascript-vX.Y.Z` | Node prebuilds and the WebAssembly files | by hand (npm has no pending trusted publisher) | `bartmachine-X.Y.Z.tgz` (WebAssembly and the linux-x64 prebuild) |
| [MATLAB](matlab.md) | `matlab/` | a GitHub release; File Exchange optionally, by hand; Octave Packages | `bartmachine` toolbox | `matlab-vX.Y.Z` | MEX files for four platforms inside the full build, from CI; the sources-only build for File Exchange | the tag | the sources-only `.mltbx` and one with the Linux MEX file |
| [Julia](julia.md) | `julia/` | General registry; binaries through Yggdrasil | `BartMachine`, `bartmachine_jll` | `BartMachine-vX.Y.Z` (TagBot) | Yggdrasil builds them | Yggdrasil pull request, then Registrator (a manual merge for a package in a subfolder) | the Yggdrasil recipe with the release commit (`--check` runs `Pkg.test()`) |
| [Java](java.md) | `java/` | Maven Central | `io.github.kapelner:bartmachine` | `java-vX.Y.Z` | the five native libraries inside the jar, built in CI | `mvn -Prelease deploy` with a user token and a GPG key, then Publish on the portal | the jar, `-sources.jar`, `-javadoc.jar`, Linux library only |
| [Ruby](ruby.md) | `ruby/` | RubyGems.org | `bartmachine` | `ruby-vX.Y.Z` | source gem, platform gems later | from CI, through a pending trusted publisher | `bartmachine-X.Y.Z.gem` |
| [C#](csharp.md) | `csharp/` | NuGet | `BartMachine` | `csharp-vX.Y.Z` | `runtimes/<rid>/native` for five platforms, built in CI | `dotnet nuget push` with an API key if trusted publishing cannot be set up before the package exists | `BartMachine.X.Y.Z.nupkg`, linux-x64 runtime only |
| [Rust](rust.md) | `rust/` | crates.io | `bartmachine-sys`, `bartmachine` | `rust-vX.Y.Z` | none: compiled by `cc` | by hand (`cargo publish`); `release-rust.yml` with trusted publishing afterwards | `bartmachine-sys-X.Y.Z.crate` |
| [Go](go.md) | `go/` | the Go module proxy, pkg.go.dev | `github.com/kapelner/bartMachine/go/v2` | `go/vX.Y.Z`, on a release branch that holds the engine's sources | none: cgo compiles it | tag and push | `go/`, the release branch's content |
| [PHP](php.md) | `php/` | Packagist | `kapelner/bartmachine`, from a split repository (`kapelner/bartmachine-php`) | `php-vX.Y.Z` here, `X.Y.Z` in the split repository | the five native libraries committed to the split repository (Composer runs no build scripts), or sources and `vendor/bin/bartmachine-build` | push the split, submit the repository on Packagist | `split/`, the split repository's content with the Linux library |
| [Stata](stata.md) | `stata/` | GitHub (`net install`), SSC later | `bartmachine` | `stata-vX.Y.Z-beta` | the engine as a plugin for four platforms, built in CI | beta from GitHub | `net/` (net-install folder), `bartmachine.zip` (for SSC) |
| [Erlang](erlang.md) | `erlang/` | Hex | `bartmachine` | `erlang-vX.Y.Z` | none: compiled on install | from CI (`release-erlang.yml`, API key) | `bartmachine-X.Y.Z.tar` (Hex) |
| [Swift](swift.md) | `swift/` | Swift Package Index | `BartMachine`, from a split repository (`kapelner/bartMachine-swift`) | `swift-vX.Y.Z` here, `X.Y.Z` in the split repository | none: SwiftPM compiles the engine (one thread), or links a system `libbart` | push the split, add it to the Swift Package Index | `split/`, the split repository's content with `Sources/CBartEngine` |

One file per language: [python](python.md), [javascript](javascript.md), [matlab](matlab.md), [julia](julia.md), [java](java.md), [ruby](ruby.md), [csharp](csharp.md), [rust](rust.md), [go](go.md), [php](php.md), [stata](stata.md), [erlang](erlang.md), [swift](swift.md).

The MCP servers, which are released apart from the packages (tag `mcp-vX.Y.Z`): [R](../mcp_releases/mcp_r.md) (the container image and the MCP registry), [Python](../mcp_releases/mcp_python.md), [JavaScript](../mcp_releases/mcp_javascript.md).
