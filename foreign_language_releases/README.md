# Releasing bartMachine for other languages

How to release the packages of bartMachine for Python, JavaScript, MATLAB, Julia, Java, Ruby, C#, Rust, Go, PHP, Stata, Erlang and Swift to the
community of each language. The R package is released to CRAN as before (`CONTRIBUTING.md`, `scripts/release_tarball.sh`); nothing here changes
that.

Each language has a folder at the root of the repository (`python/`, `javascript/`, ...) holding a complete package: its code, tests, guide (the
counterpart of R's vignette, in the form its community expects), `README.md`, `CHANGELOG.md`, `LICENSE` and `TESTED.md`, which says what was run
where and what was not. What they share is in `bindings/`: the C++ and C interfaces to the engine, the reference models that every package must
reproduce bit for bit, the plot renderer, and `vendor.py`, which copies the engine into a package.

The files of this folder, one per language, were written by the agents that built the packages, from the official documentation of each registry, checked on 2026-12-18.
Steps that could not be checked are marked where they appear. Nothing has been published yet. The R package's release to CRAN is described in
`R.md`.

## Every release starts with `ready_releases.sh`

```sh
foreign_language_releases/ready_releases.sh --check <lang>
```

`<lang>` is one or more of `R python javascript matlab octave java ruby csharp rust go php swift erlang stata julia` (no language: all of
them; `octave` builds nothing yet, `julia` has nothing to build). The script copies the engine into the package (`bindings/vendor.py`), builds
what the registry takes (wheel and sdist, npm tarball, `.mltbx`, jar, gem, `.nupkg`, `.crate`, the Go release branch's content, the PHP and
Swift split repositories' content, the Hex tarball, the Stata net folder and SSC zip, the R tarball), checks their contents, and with `--check`
also runs the package's tests and the registry's dry runs. Results go to `foreign_language_releases/temp_install/<lang>/out/` (git-ignored),
and a summary at the end says what each language made. It builds from the working tree, uncommitted changes included, so a real release runs
it on the commit being released with a clean `git status`. It makes only Linux x86-64 binaries (the other platforms' come from the workflows
in `.github/workflows/`), and it uploads, tags and pushes nothing: each language's file starts from what it leaves.

## Rules for every language

- **Versions.** Every package has its own version, starting at 0.1.0 (Stata: 0.1.0-beta), and reports the version of the engine it contains
  (`bart_version()`). A new version of the R package is no reason to release the others, and a release of another language does not need one of
  R. A package is released again when its own code changes, or when the engine changes in a way that matters to it (a correctness fix, a new
  function it wraps).
- **Tags.** Plain `vX.Y.Z` tags are the R package's. Every other release is tagged `<folder>-vX.Y.Z` (`python-v0.1.0`, `javascript-v0.1.0`,
  `stata-v0.1.0-beta`, ...), with exceptions that the tools impose: Go's module in `go/` needs `go/vX.Y.Z` (made by `release-go.yml`, which a tag `go-vX.Y.Z` on the main line starts), Julia's TagBot makes
  `BartMachine-vX.Y.Z` by itself after the registry has merged a version, and the split repositories of PHP and Swift (Composer and SwiftPM read
  a package only from the root of a repository) are tagged `X.Y.Z`, as those tools expect.
- **Before every release of any language:**
  1. `scripts/dev/run checks` and `scripts/dev/run test-cpp` pass, and `sha256sum -c SHA256SUMS` in `bindings/reference/` is clean.
  2. `CHANGELOG.md` and `TESTED.md` of the package are updated (the platforms and versions on which the release was tested) and committed with
     the new version.
  3. `foreign_language_releases/ready_releases.sh --check <lang>` passes on that commit. It vendors the engine from the commit, so the engine in
     the package is that commit's, and runs the package's tests, which compare the reference models exactly. A difference in the last bit means
     a different engine, not a rounding detail: stop and find out why.
- **Prebuilt binaries.** Where a registry takes binaries (PyPI wheels, npm prebuilds, gems for platforms, NuGet runtimes, Maven classifiers,
  Yggdrasil for Julia), they are built in CI on Linux, macOS and Windows, never on a developer's machine. Where it does not (crates.io, Go modules,
  Hex, Composer, the Swift Package Index, MATLAB File Exchange, Stata), the package compiles the engine on the user's machine, which needs a C++17
  compiler; its README says so.
- **CI and the work done once.** The workflows that every release below needs are written in `.github/workflows/` but have not run on GitHub
  yet: `languages.yml` (tests of every language, the comparison with the reference models, the Rust and Erlang dry runs),
  `native-libraries.yml` (the five platforms' `libbart`, reused by the release workflows), `release-python.yml`, `release-js.yml`,
  `release-matlab.yml`, `release-java.yml`, `release-csharp.yml`, `release-go.yml`, `split-php-swift.yml`, `julia-tagbot.yml` and
  `julia-docs.yml`. Their first run is part of the first release of each language: expect fixes.
- **Accounts.** Use the maintainer's own accounts, with two-factor authentication, and trusted publishing (short-lived tokens from GitHub
  Actions) wherever the registry offers it. A first release is often by hand, because several registries can set up trusted publishing only for
  a package that exists.
- **Names.** `bartmachine` (and `BartMachine` where a community capitalizes) was free on every registry checked on 2026-12-18; check again on the
  day, since nothing reserves a name before the first publish.
- **Order.** Python first (the largest audience, and Stata needs it), then JavaScript, Julia and the rest as demand shows. Stata goes out as a beta
  from GitHub only (no one here has a Stata licence) and to SSC after a first run in Stata.

## At a glance

| Language | Folder | Registry | Package | Tag | Binaries | First release | `ready_releases.sh` leaves in `temp_install/<lang>/out/` |
|---|---|---|---|---|---|---|---|
| [Python](python.md) | `python/` | PyPI | `bartmachine` | `python-vX.Y.Z` | wheels from CI (cibuildwheel) | TestPyPI first, then PyPI through trusted publishing | sdist and a `linux_x86_64` wheel (not uploadable: CI makes the wheels) |
| [JavaScript](javascript.md) | `javascript/` | npm | `bartmachine` | `javascript-vX.Y.Z` | Node prebuilds and the WebAssembly files | by hand (npm has no pending trusted publisher) | `bartmachine-X.Y.Z.tgz` (WebAssembly and the linux-x64 prebuild) |
| [MATLAB](matlab.md) | `matlab/` | File Exchange, linked to a GitHub release; Octave Packages | `bartmachine` toolbox | `matlab-vX.Y.Z` | none: File Exchange takes no MEX files, users run `make` | by hand | `bartmachine-X.Y.Z.mltbx`, `bartmachine-mex-linux-x86_64.zip` |
| [Julia](julia.md) | `julia/` | General registry; binaries through Yggdrasil | `BartMachine`, `bartmachine_jll` | `BartMachine-vX.Y.Z` (TagBot) | Yggdrasil builds them | Yggdrasil pull request, then Registrator (a manual merge for a package in a subfolder) | nothing (`--check` runs `Pkg.test()`) |
| [Java](java.md) | `java/` | Maven Central | `io.github.kapelner:bartmachine` | `java-vX.Y.Z` | the five native libraries inside the jar, built in CI | `mvn -Prelease deploy` with a user token and a GPG key, then Publish on the portal | the jar, `-sources.jar`, `-javadoc.jar`, Linux library only |
| [Ruby](ruby.md) | `ruby/` | RubyGems.org | `bartmachine` | `ruby-vX.Y.Z` | source gem, platform gems later | by hand (`gem push`) | `bartmachine-X.Y.Z.gem` |
| [C#](csharp.md) | `csharp/` | NuGet | `BartMachine` | `csharp-vX.Y.Z` | `runtimes/<rid>/native` for five platforms, built in CI | `dotnet nuget push` with an API key if trusted publishing cannot be set up before the package exists | `BartMachine.X.Y.Z.nupkg`, linux-x64 runtime only |
| [Rust](rust.md) | `rust/` | crates.io | `bartmachine-sys`, `bartmachine` | `rust-vX.Y.Z` | none: compiled by `cc` | by hand (`cargo publish`); trusted publishing afterwards | `bartmachine-sys-X.Y.Z.crate` |
| [Go](go.md) | `go/` | the Go module proxy, pkg.go.dev | `github.com/kapelner/bartMachine/go/v2` | `go/vX.Y.Z`, on a release branch that holds the engine's sources | none: cgo compiles it | tag and push | `go/`, the release branch's content |
| [PHP](php.md) | `php/` | Packagist | `kapelner/bartmachine`, from a split repository (`kapelner/bartmachine-php`) | `php-vX.Y.Z` here, `X.Y.Z` in the split repository | the five native libraries committed to the split repository (Composer runs no build scripts), or sources and `vendor/bin/bartmachine-build` | push the split, submit the repository on Packagist | `split/`, the split repository's content with the Linux library |
| [Stata](stata.md) | `stata/` | GitHub (`net install`), SSC later | `bartmachine` | `stata-vX.Y.Z-beta` | none: runs on the Python package | beta from GitHub | `net/` (net-install folder), `bartmachine.zip` (for SSC) |
| [Erlang](erlang.md) | `erlang/` | Hex | `bartmachine` | `erlang-vX.Y.Z` | none: compiled on install | `rebar3 hex publish` by hand | `bartmachine-X.Y.Z.tar` (Hex) |
| [Swift](swift.md) | `swift/` | Swift Package Index | `BartMachine`, from a split repository (`kapelner/bartMachine-swift`) | `swift-vX.Y.Z` here, `X.Y.Z` in the split repository | none: SwiftPM compiles the engine (one thread), or links a system `libbart` | push the split, add it to the Swift Package Index | `split/`, the split repository's content with `Sources/CBartEngine` |

One file per language: [python](python.md), [javascript](javascript.md), [matlab](matlab.md), [julia](julia.md), [java](java.md), [ruby](ruby.md), [csharp](csharp.md), [rust](rust.md), [go](go.md), [php](php.md), [stata](stata.md), [erlang](erlang.md), [swift](swift.md).
