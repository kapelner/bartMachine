# Releasing bartMachine for other languages

How to release the packages of bartMachine for Python, JavaScript, MATLAB, Julia, Java, Ruby, C#, Rust, Go, PHP, Stata, Erlang and Swift to the
community of each language. The R package is released to CRAN as before (`CONTRIBUTING.md`, `scripts/release_tarball.sh`); nothing here changes
that.

Each language has a folder at the root of the repository (`python/`, `javascript/`, ...) holding a complete package: its code, tests, guide (the
counterpart of R's vignette, in the form its community expects), `README.md`, `CHANGELOG.md`, `LICENSE` and `TESTED.md`, which says what was run
where and what was not. What they share is in `bindings/`: the C++ and C interfaces to the engine, the reference models that every package must
reproduce bit for bit, the plot renderer, and `vendor.py`, which copies the engine into a package.

The sections below were written by the agents that built the packages, from the official documentation of each registry, checked on 2026-12-18.
Steps that could not be checked are marked where they appear. Nothing has been published yet.

## Rules for every language

- **Versions.** Every package has its own version, starting at 0.1.0 (Stata: 0.1.0-beta), and reports the version of the engine it contains
  (`bart_version()`). A new version of the R package is no reason to release the others, and a release of another language does not need one of
  R. A package is released again when its own code changes, or when the engine changes in a way that matters to it (a correctness fix, a new
  function it wraps).
- **Tags.** Plain `vX.Y.Z` tags are the R package's. Every other release is tagged `<folder>-vX.Y.Z` (`python-v0.1.0`, `javascript-v0.1.0`,
  `stata-v0.1.0-beta`, ...), with exceptions that the tools impose: Go's module in `go/` needs `go/vX.Y.Z`, Julia's TagBot makes
  `BartMachine-vX.Y.Z` by itself after the registry has merged a version, and the split repositories of PHP and Swift (Composer and SwiftPM read
  a package only from the root of a repository) are tagged `X.Y.Z`, as those tools expect.
- **Before every release of any language:**
  1. `scripts/dev/run checks` and `scripts/dev/run test-cpp` pass, and `sha256sum -c SHA256SUMS` in `bindings/reference/` is clean.
  2. `python3 bindings/vendor.py <the package's engine folder>` from the commit being released, so the engine in the package is that commit's.
  3. The package's tests pass, with the reference models compared exactly. A difference in the last bit means a different engine, not a rounding
     detail: stop and find out why.
  4. `CHANGELOG.md` and `TESTED.md` of the package are updated: the platforms and versions on which the release was tested.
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

| Language | Folder | Registry | Package | Tag | Binaries | First release |
|---|---|---|---|---|---|---|
| Python | `python/` | PyPI | `bartmachine` | `python-vX.Y.Z` | wheels from CI (cibuildwheel) | TestPyPI first, then PyPI through trusted publishing |
| JavaScript | `javascript/` | npm | `bartmachine` | `javascript-vX.Y.Z` | Node prebuilds and the WebAssembly files | by hand (npm has no pending trusted publisher) |
| MATLAB | `matlab/` | File Exchange, linked to a GitHub release; Octave Packages | `bartmachine` toolbox | `matlab-vX.Y.Z` | none: File Exchange takes no MEX files, users run `make` | by hand |
| Julia | `julia/` | General registry; binaries through Yggdrasil | `BartMachine`, `bartmachine_jll` | `BartMachine-vX.Y.Z` (TagBot) | Yggdrasil builds them | Yggdrasil pull request, then Registrator (a manual merge for a package in a subfolder) |
| Java | `java/` | Maven Central | `io.github.kapelner:bartmachine` | `java-vX.Y.Z` | the five native libraries inside the jar, built in CI | `mvn -Prelease deploy` with a user token and a GPG key, then Publish on the portal |
| Ruby | `ruby/` | RubyGems.org | `bartmachine` | `ruby-vX.Y.Z` | source gem, platform gems later | by hand (`gem push`) |
| C# | `csharp/` | NuGet | `BartMachine` | `csharp-vX.Y.Z` | `runtimes/<rid>/native` for five platforms, built in CI | `dotnet nuget push` with an API key if trusted publishing cannot be set up before the package exists |
| Rust | `rust/` | crates.io | `bartmachine-sys`, `bartmachine` | `rust-vX.Y.Z` | none: compiled by `cc` | by hand (`cargo publish`); trusted publishing afterwards |
| Go | `go/` | the Go module proxy, pkg.go.dev | `github.com/kapelner/bartMachine/go` | `go/vX.Y.Z`, on a release branch that holds the engine's sources | none: cgo compiles it | tag and push |
| PHP | `php/` | Packagist | `kapelner/bartmachine`, from a split repository (`kapelner/bartmachine-php`) | `php-vX.Y.Z` here, `X.Y.Z` in the split repository | the five native libraries committed to the split repository (Composer runs no build scripts), or sources and `vendor/bin/bartmachine-build` | push the split, submit the repository on Packagist |
| Stata | `stata/` | GitHub (`net install`), SSC later | `bartmachine` | `stata-vX.Y.Z-beta` | none: runs on the Python package | beta from GitHub |
| Erlang | `erlang/` | Hex | `bartmachine` | `erlang-vX.Y.Z` | none: compiled on install | `rebar3 hex publish` by hand |
| Swift | `swift/` | Swift Package Index | `BartMachine`, from a split repository (`kapelner/bartMachine-swift`) | `swift-vX.Y.Z` here, `X.Y.Z` in the split repository | none: SwiftPM compiles the engine (one thread), or links a system `libbart` | push the split, add it to the Swift Package Index |

The sections follow, one per language, in the order of the table.

## Releasing the Python package `bartmachine` to PyPI

Notes for the maintainer. Package: `python/` in kapelner/bartMachine, distribution `bartmachine` 0.1.0 (pybind11, scikit-build-core, C++17,
OpenMP). Everything below was checked against the linked pages on 2026-12-18 unless a sentence is marked "(not checked)" or
"(could not verify: ...)". Registry rules change: re-read the linked page before you rely on a step.

The wheels are built by `.github/workflows/release-python.yml` (not run on GitHub yet). (`README.md` and `CHANGELOG.md` exist since
2026-12-18.)

### 1. Accounts and one-time setup

1. Create an account at https://pypi.org/account/register/ and a second, separate one at https://test.pypi.org/account/register/. TestPyPI has its
   own database and its own accounts ([Using TestPyPI](https://packaging.python.org/en/latest/guides/using-testpypi/)).
2. Verify the e-mail address of both accounts. An API token cannot be created without it
   ([Publishing to PyPI](https://docs.pypi.org/publishing/publishing-to-pypi/)).
3. Turn on two-factor authentication. PyPI requires it for all accounts. You must generate recovery codes and confirm one of them before you can add
   a method. The methods are a security key (WebAuthn, preferred) and an authenticator app (TOTP); PyPI recommends setting up both
   ([Two-factor authentication](https://docs.pypi.org/your-account/two-factor-authentication/)).
4. Owner settings: a new project belongs to the account that first uploads it. Add Justin Bleich or others later under the project's
   "Collaborators" ([Managing collaborators](https://docs.pypi.org/project-management/managing-collaborators/); the page was listed but not read:
   not checked). An organization account is optional ([Organization accounts](https://docs.pypi.org/organization-accounts/); not checked).
5. On GitHub, create two environments in the repository settings, named `pypi` and `testpypi`, and require a manual approval for `pypi`. The
   packaging guide recommends exactly this
   ([Publishing with GitHub Actions](https://packaging.python.org/en/latest/guides/publishing-package-distribution-releases-using-github-actions-ci-cd-workflows/)).

### 2. Is the name free?

Checked on 2026-12-18 (2026-12-17 22:58 UTC): these all answered HTTP 404, so no project named `bartmachine` existed on PyPI or TestPyPI:

```sh
curl -s -o /dev/null -w "%{http_code}\n" https://pypi.org/pypi/bartmachine/json        # 404
curl -s -o /dev/null -w "%{http_code}\n" https://pypi.org/simple/bartmachine/           # 404
curl -s -o /dev/null -w "%{http_code}\n" https://pypi.org/pypi/bart-machine/json        # 404
curl -s -o /dev/null -w "%{http_code}\n" https://test.pypi.org/pypi/bartmachine/json    # 404
```

Run the same commands again on the day of the release. Two limits of this check:

- A 404 does not prove that the upload will be accepted. PyPI also refuses names that clash with a standard-library module, names too similar to an
  existing project, names its administrators prohibited, and names registered by a user who has not published a release yet
  ([Choosing a project name](https://docs.pypi.org/project-management/choosing-a-name/)). Only the first upload settles it.
- Names are compared after normalization: lower case, with runs of `.`, `-` and `_` replaced by one `-`
  ([Name normalization](https://packaging.python.org/en/latest/specifications/name-normalization/)). So `bartMachine` and `bartmachine` are the
  same project, and `bart-machine` is a different one.

A pending trusted publisher (section 4) does not reserve the name
([Creating a project through OIDC](https://docs.pypi.org/trusted-publishers/creating-a-project-through-oidc/)).

### 3. Prebuilt binaries

Users of a compiled package expect `pip install bartmachine` to download a wheel and not to need a compiler. The sdist is the fallback. Wheels are
built with [cibuildwheel](https://cibuildwheel.pypa.io/en/stable/), which builds one wheel per Python version and platform and copies the shared
libraries the extension needs into the wheel: auditwheel on Linux, delocate on macOS, delvewheel on Windows (the default on Windows since
cibuildwheel 4.0; [options](https://cibuildwheel.pypa.io/en/stable/options/)).

What `[tool.cibuildwheel]` in `python/pyproject.toml` asks for: CPython 3.11 to 3.14, no 32-bit builds (`skip = "*_i686 *-win32"`).

| Platform | Runner (from the [cibuildwheel CI page](https://cibuildwheel.pypa.io/en/stable/ci-services/)) | Notes |
|---|---|---|
| Linux x86_64 | `ubuntu-latest` | manylinux and musllinux wheels, built in containers |
| Linux aarch64 | `ubuntu-24.04-arm` | native ARM runner |
| Windows x86_64 | `windows-latest` | |
| Windows ARM64 | `windows-11-arm` | cibuildwheel calls Windows arm64 support experimental; optional for 0.1.0 |
| macOS x86_64 | `macos-15-intel` | |
| macOS arm64 | `macos-15` or `macos-14` | |

- The musllinux wheels (Alpine) are not skipped by the current configuration. Add `*-musllinux*` to `skip` if you do not want to test them.
- Build each macOS architecture on a runner of that architecture; cibuildwheel says this is the easiest way
  ([platforms](https://cibuildwheel.pypa.io/en/stable/platforms/)). Do not build `universal2`: Homebrew "will not install the right arch for cross
  compilation" ([FAQ](https://cibuildwheel.pypa.io/en/stable/faq/)).

#### OpenMP on macOS

Apple's compiler has OpenMP switched off and Apple ships no `libomp.dylib`, so a package must ship the library or the user must install it
([R for macOS: OpenMP](https://mac.r-project.org/openmp/)). For the wheel this means: either `libomp.dylib` is copied into the wheel, or the
engine is compiled without OpenMP and runs on one thread (results are the same; see the comment in `python/pyproject.toml`).

The current configuration takes the second route: no libomp, so CMake finds no OpenMP and the macOS wheels run on one thread, with
`MACOSX_DEPLOYMENT_TARGET=11.0` (`release-python.yml`). Homebrew's libomp is not used: Homebrew compiles for the macOS version of the build
machine, delocate (0.11.0 and later) refuses a bundled library newer than the wheel's target, and the cibuildwheel FAQ says "it's strongly
recommended to not use brew for native library dependencies". To ship multi-threaded macOS wheels later, compile libomp from source in
`before-all` (where cibuildwheel has set `MACOSX_DEPLOYMENT_TARGET`) and give CMake `OpenMP_ROOT` (the comment in `python/pyproject.toml`).

On Linux, auditwheel copies GCC's `libgomp` into the wheel. On Windows the wheels use the MSVC OpenMP runtime `vcomp140.dll`. cibuildwheel has
no repair step on Windows by default, so `release-python.yml` adds one: `delvewheel repair --add-path C:/Windows/System32`. Whether delvewheel
really copies `vcomp140.dll` (it leaves out some of the MSVC runtime's DLLs) shows only on the first run: look inside the first Windows wheel. (The native library of Java, C# and PHP is built differently on Windows: MinGW with
static runtimes, `native-libraries.yml`; on macOS it too is single-threaded.)

### 4. Trusted publishing or tokens

PyPI supports both. Use trusted publishing (OIDC from GitHub Actions): no token is stored anywhere, and
`pypa/gh-action-pypi-publish` then also uploads signed attestations by default
([Producing attestations](https://docs.pypi.org/attestations/producing-attestations/)).

Settings on PyPI, because the project does not exist yet
([Creating a project through OIDC](https://docs.pypi.org/trusted-publishers/creating-a-project-through-oidc/)):

1. Log in to pypi.org, open "Publishing" in the sidebar of your **account** (not of a project).
2. Under "Add a new pending publisher", choose GitHub and fill in:
   - PyPI project name: `bartmachine`
   - Owner: `kapelner`
   - Repository name: `bartMachine`
   - Workflow filename: `release-python.yml`
   - Environment name: `pypi`
3. Click "Add". Repeat on test.pypi.org with environment `testpypi`.

The pending publisher does not reserve the name, and it is invalidated if somebody else registers the name first. After the first upload it
becomes an ordinary publisher of the project; later changes are under the project's "Publishing" page
([Adding a publisher](https://docs.pypi.org/trusted-publishers/adding-a-publisher/)).

The publishing job needs `permissions: id-token: write`, set on the job, and `environment: pypi`
([Using a publisher](https://docs.pypi.org/trusted-publishers/using-a-publisher/)):

```yaml
  publish:
    needs: [wheels, sdist]
    runs-on: ubuntu-latest
    environment: pypi
    permissions:
      id-token: write
    if: startsWith(github.ref, 'refs/tags/python-v')
    steps:
      - uses: actions/download-artifact@v5
        with: { pattern: cibw-*, path: dist, merge-multiple: true }
      - uses: pypa/gh-action-pypi-publish@release/v1
```

This follows the job in [cibuildwheel: delivering to PyPI](https://cibuildwheel.pypa.io/en/stable/deliver-to-pypi/); the tag condition is ours.
For TestPyPI add `with: repository-url: https://test.pypi.org/legacy/` and `environment: testpypi`.

Token route, if CI is not ready: create an API token under account settings, "API tokens", scoped to the project once it exists (the first upload
needs an account-wide token). Upload with user name `__token__` and the token, including its `pypi-` prefix, as the password
([Publishing to PyPI](https://docs.pypi.org/publishing/publishing-to-pypi/)). Delete the account-wide token after the first upload.

### 5. The release, step by step

From a clean checkout of the commit to release. The R packages RcppEigen, BH and dqrng must be installed for step 2, or set `BART_INCLUDE_DIRS`
(see the top of `bindings/vendor.py`).

1. Set the version in `python/pyproject.toml` and add the entry to `python/CHANGELOG.md`. Commit.
2. Make the engine copy. It is git-ignored and must be in the sdist (`sdist.include = ["engine"]`; scikit-build-core otherwise leaves out what
   `.gitignore` names: [configuration](https://scikit-build-core.readthedocs.io/en/latest/configuration/index.html)):

   ```sh
   git status --short            # must print nothing
   python3 bindings/vendor.py python/engine
   ```
3. Build the sdist and check that the engine is inside:

   ```sh
   cd python
   rm -rf dist wheelhouse
   pipx run build --sdist
   tar -tzf dist/bartmachine-0.1.0.tar.gz | grep -c '/engine/'           # must not be 0
   tar -tzf dist/bartmachine-0.1.0.tar.gz | grep -E 'engine/(VERSION|LICENSES|CMakeLists.txt)$'
   ```
4. Build the wheels from that sdist, so that what users compile is what was tested. cibuildwheel accepts an sdist as its package argument
   ([options](https://cibuildwheel.pypa.io/en/stable/options/)). Locally this builds the Linux wheels and needs only Docker
   ([setup](https://cibuildwheel.pypa.io/en/stable/setup/)):

   ```sh
   pipx run cibuildwheel --platform linux --output-dir wheelhouse dist/bartmachine-0.1.0.tar.gz
   ```

   The macOS and Windows wheels come from CI: a job per runner of the table in section 3 that downloads the sdist artifact and runs
   `pypa/cibuildwheel@v4.4.0` (the version the CI page showed on 2026-12-18) on it, and uploads `wheelhouse/*.whl` as an artifact named `cibw-...`.
   The sdist job is the only one that needs R.
5. Check the artifacts:

   ```sh
   pipx run twine check --strict dist/*.tar.gz wheelhouse/*.whl
   python3 -m venv /tmp/bm-check && /tmp/bm-check/bin/pip install wheelhouse/bartmachine-0.1.0-cp312-*manylinux*x86_64*.whl
   /tmp/bm-check/bin/python -c "import bartmachine; print(bartmachine.__version__)"
   unzip -l wheelhouse/bartmachine-0.1.0-cp312-*manylinux*x86_64*.whl | grep -i gomp     # the OpenMP library is inside
   ```

   `twine check` verifies that the long description will render on PyPI; `--strict` turns warnings into failures
   ([twine](https://twine.readthedocs.io/en/stable/)). It does not test the code: cibuildwheel's `test-command` does, on every wheel.
6. Release to TestPyPI first (section 6). Then tag and push; the tag starts the publishing job, which waits for your approval of the `pypi`
   environment:

   ```sh
   git tag -a python-v0.1.0 -m "bartmachine 0.1.0 for Python"
   git push origin python-v0.1.0
   ```

   The prefix `python-` is a suggestion: the repository's existing tags (`v1.4.4`) are versions of the R package, and the other language
   packages need tags of their own.
7. Manual upload, if CI is not used: put the wheels downloaded from CI into `dist/` and run `pipx run twine upload dist/*`
   ([cibuildwheel: delivering to PyPI](https://cibuildwheel.pypa.io/en/stable/deliver-to-pypi/)).
8. After the upload: `pip install bartmachine==0.1.0` in a fresh environment on each platform, and look at https://pypi.org/project/bartmachine/.

### 6. Dry run: TestPyPI

TestPyPI is a separate instance of PyPI for trying an upload. Its database may be pruned at any time, accounts included
([Using TestPyPI](https://packaging.python.org/en/latest/guides/using-testpypi/)).

```sh
pipx run twine upload --repository testpypi dist/*          # or the CI job with repository-url: https://test.pypi.org/legacy/
python3 -m pip install --index-url https://test.pypi.org/simple/ --no-deps --only-binary=:all: bartmachine
python3 -m pip install numpy                                 # the dependency, from the real PyPI
```

- Use `--no-deps`: TestPyPI may lack numpy or hold an unrelated package of that name. Do not use `--extra-index-url` to mix the two indexes.
- A file name can be uploaded only once on TestPyPI too (not checked for TestPyPI; on PyPI see section 9). For a second trial use a version such
  as `0.1.0rc2`.

### 7. Review and automated checks

PyPI has no human review. The upload is accepted or refused by the server. What it checks, as far as the documentation says:

- the name (section 2) and that the file name was never used before in the project (section 9);
- the size: 100 MB per file and 10 GB per project by default
  ([Storage limits](https://docs.pypi.org/project-management/storage-limits/));
- the metadata, including the license expression and classifiers ([Project metadata](https://docs.pypi.org/project_metadata/); not checked in
  detail). `twine check` covers only the rendering of the description.

Afterwards a project or release can be quarantined by the administrators on suspicion of malware or spam
([troubleshooting](https://docs.pypi.org/project-management/troubleshooting/)).

### 8. Announcing

1. PyPI: the project page is the announcement most users see. It shows `README.md` and the links of `[project.urls]`.
2. GitHub: a release for the tag `python-v0.1.0` with the changelog entry.
3. scikit-learn "Related projects" (https://scikit-learn.org/stable/related_projects.html): the package has a scikit-learn estimator
   (`bartmachine.sklearn`), so the section "Other estimators and tasks" fits. The page does not say how a project gets listed. It is a file of the
   scikit-learn documentation, so the way in would be a pull request to scikit-learn/scikit-learn (could not verify: the page gives no
   procedure). The page does say that estimator projects are encouraged to use the
   [scikit-learn-contrib template](https://github.com/scikit-learn-contrib/project-template) and that the scikit-learn-contrib organization
   accepts repositories that conform to it.
4. conda-forge, as a follow-up once the sdist is on PyPI
   ([Adding packages](https://conda-forge.org/docs/maintainer/adding_pkgs/)):

   ```sh
   conda install -c conda-forge grayskull
   grayskull pypi --use-v1-format --strict-conda-forge bartmachine
   ```

   Fork conda-forge/staged-recipes, put the generated recipe in `recipes/bartmachine/`, use the PyPI sdist as the source with its SHA256, add an
   import test, open a pull request. Reviewers comment and merge; a `bartmachine-feedstock` repository is then created automatically and you
   become its maintainer. grayskull's output needs editing for a compiled package (compilers, OpenMP, numpy at build time): not checked in detail.

### 9. Later releases and withdrawing a bad one

- Every release needs a new version number. A file name that was once uploaded cannot be uploaded again, also after deletion: "Deleted files
  cannot be re-uploaded" ([troubleshooting](https://docs.pypi.org/project-management/troubleshooting/)). So a wrong 0.1.0 is replaced by 0.1.1,
  never by a new 0.1.0.
- Keep `python/CHANGELOG.md`; `pyproject.toml` links to it. Repeat section 5 from step 1.
- Bad release: **yank** it. On the project's release page click "Options" next to the release, then "Yank", and give a reason. Installers then
  ignore it unless a user pins exactly that version with `==`; the files stay, and the reason is shown
  ([Yanking](https://docs.pypi.org/project-management/yanking/)). The page does not say whether a yank can be undone (could not verify).
- **Delete** only for what must not stay public (a leaked secret, a file that should never have been uploaded). Deletion of a file, a release or
  the project is "permanent and irreversible, without exception", breaks pinned installs, and deleting the project frees the name for anybody
  ([troubleshooting](https://docs.pypi.org/project-management/troubleshooting/)). Yanking does not free storage; deletion does
  ([Storage limits](https://docs.pypi.org/project-management/storage-limits/)).
- Policy to write into the changelog: yank a release that gives wrong results or does not install; otherwise fix forward.

## Releasing the npm package `bartmachine`

Notes for the maintainer. Package: `javascript/` in kapelner/bartMachine, npm package `bartmachine` 0.1.0: ESM, a Node addon (node-addon-api,
node-gyp, `prebuilds/` made by prebuildify and loaded by node-gyp-build) and a WebAssembly build (Emscripten, `wasm/`). Everything below was
checked against the linked pages on 2026-12-18 unless a sentence is marked "(not checked)" or "(could not verify: ...)". npm changed its
publishing rules several times in 2025 and 2026: re-read the linked page before you rely on a step.

`README.md` (the package page on npmjs.com), `CHANGELOG.md` and `TESTED.md`, which `package.json` lists in `files`, exist. The machine these
notes were written on has npm 9.2.0, which is too old for the steps of section 4.

### 1. Accounts and one-time setup

1. Create an account at https://www.npmjs.com/signup and verify the e-mail address (the sign-up page itself: not checked).
2. Turn on two-factor authentication: account settings, "Two-Factor Authentication", "Enable 2FA", choose a method, save the recovery codes
   ([Configuring 2FA](https://docs.npmjs.com/configuring-two-factor-authentication)). The page describes security keys only (WebAuthn: a
   hardware key, Touch ID, Face ID, Windows Hello); it does not mention authenticator apps, so do not count on TOTP (could not verify whether
   TOTP is still offered). Logging in with a recovery code puts the account on a 72-hour hold, during which you cannot publish.
3. Publishing needs 2FA on the account, or a granular access token with "bypass 2FA"
   ([About 2FA](https://docs.npmjs.com/about-two-factor-authentication)). Leave the mode at the default, "authorization and writes".
4. Update the tools. Trusted publishing needs npm 11.5.1 or later and Node 22.14.0 or later; `npm trust` and staged publishing need npm 11.15.0
   or later ([Trusted publishers](https://docs.npmjs.com/trusted-publishers), [npm trust](https://docs.npmjs.com/cli/v11/commands/npm-trust),
   [Staged publishing](https://docs.npmjs.com/staged-publishing)):

   ```sh
   npm install -g npm@latest      # the usual command; not checked against a docs page
   npm --version && node --version
   npm login && npm whoami
   ```
5. Owner settings: an unscoped package belongs to the account that first publishes it. After the first release, open the package's "Settings",
   "Publishing access", and choose "Require two-factor authentication and disallow tokens"
   ([Requiring 2FA for publishing](https://docs.npmjs.com/requiring-2fa-for-package-publishing-and-settings-modification)). Trusted publishing
   keeps working with that setting. An npm organization is not needed for an unscoped package (organizations: not checked).

### 2. Is the name free?

Checked on 2026-12-18 (2026-12-17 22:58 UTC): both answered HTTP 404, so no package `bartmachine` or `bart-machine` existed:

```sh
curl -s -o /dev/null -w "%{http_code}\n" https://registry.npmjs.org/bartmachine      # 404
curl -s -o /dev/null -w "%{http_code}\n" https://registry.npmjs.org/bart-machine     # 404
```

Check again on the day of the release, with the commands above or `npm view bartmachine` (prints an E404 error when the name is free: not
checked against a docs page). A 404 is not a guarantee: for an unscoped package npm also asks that the name "is not spelled in a similar way to
another package name" ([Package name guidelines](https://docs.npmjs.com/package-name-guidelines)), and the registry can refuse the first
publish for that reason (how it decides: not documented on that page). If it does, the fallback is a scoped name such as
`@kapelner/bartmachine`. Names must be lower case.

### 3. Prebuilt binaries and the wasm files

The npm tarball should contain everything, so that `npm install bartmachine` needs no compiler and no second download:

- **Node prebuilds.** [prebuildify](https://github.com/prebuild/prebuildify) compiles the addon and writes it to `./prebuilds/<platform>-<arch>/`
  (for example `prebuilds/linux-x64`); all prebuilds "are shipped inside the package that is published to npm". With `--napi` the binary is
  built against Node-API, so one file per platform serves all supported Node versions. The install script `node-gyp-build`
  ([node-gyp-build](https://github.com/prebuild/node-gyp-build)) does nothing when a matching prebuild is in the package and otherwise runs
  `node-gyp rebuild`, for which the user needs a C++17 compiler and Python. `npm install --build-from-source` forces a compile.
- **Platforms to cover:** `linux-x64`, `linux-arm64`, `darwin-x64`, `darwin-arm64`, `win32-x64`. Build each on a GitHub runner of that platform
  (`ubuntu-latest`, `ubuntu-24.04-arm`, `macos-15-intel`, `macos-15`, `windows-latest`; runner names as listed by the
  [cibuildwheel CI page](https://cibuildwheel.pypa.io/en/stable/ci-services/) on 2026-12-18) with `npm run prebuild`
  (`prebuildify --napi --strip`), upload `prebuilds/` as an artifact, and merge the folders before packing. prebuildify's README does not
  describe the merging; it is a copy of folders. For Alpine (musl) build in an Alpine container with `--tag-libc`, or leave it out: those users
  then compile.
- **WebAssembly.** `npm run build:wasm` (Emscripten's `emcc` must be on the path) writes `wasm/bartmachine.mjs` and `wasm/bartmachine.wasm`.
  They are the same for every platform, are listed in `files`, and are what browsers and the CDNs of section 8 serve. The wasm build runs on
  one thread (comment in `scripts/build_wasm.sh`).

#### OpenMP on macOS

Apple's compiler has OpenMP switched off and Apple ships no `libomp` ([R for macOS: OpenMP](https://mac.r-project.org/openmp/)). So the macOS
prebuild either contains the library or runs on one thread. `binding.gyp` with `scripts/openmp.cjs` links Homebrew's static `libomp.a` into the
addon when it is found (`brew install libomp`, or `LIBOMP_PREFIX`), so no dylib has to be shipped; when it is not found, the addon is built
without OpenMP and gives the same results on one thread. On the macOS runners, run `brew install libomp` before `npm run prebuild`, and check the
result with `otool -L prebuilds/darwin-arm64/*.node` (no `libomp.dylib` line) and a test with two threads. Homebrew builds libomp for the
runner's macOS version while `binding.gyp` sets `MACOSX_DEPLOYMENT_TARGET` to 11.0: whether the prebuild then loads on a macOS older than the
runner's was not checked. A user who compiles from source on macOS without Homebrew's libomp gets the single-threaded addon.

### 4. Trusted publishing or tokens

What npm supports on 2026-12-18:

- **Trusted publishing** (OIDC) from GitHub Actions on GitHub-hosted runners; self-hosted runners are not supported. With it npm also publishes
  provenance attestations automatically ([Trusted publishers](https://docs.npmjs.com/trusted-publishers)).
- **Tokens:** only granular access tokens exist; legacy tokens were removed in November 2025. Direct publishing with a bypass-2FA token "will be
  removed in January 2027" ([About access tokens](https://docs.npmjs.com/about-access-tokens)). Do not build the release on a token.
- **No pending publishers.** A trusted publisher is configured in the settings of a package, and the `npm trust` page states that the package
  must already exist. So the first version is published by a person (section 5), and CI takes over from the second.

Settings on npmjs.com after the first publish:

1. Packages, `bartmachine`, Settings, "Trusted Publisher", choose GitHub Actions.
2. Organization or user `kapelner`, Repository `bartMachine`, Workflow filename (file name only, with `.yml`: `release-js.yml`),
   Environment name optional.
3. Or from the command line (npm 11.15.0 or later, 2FA on the account):

   ```sh
   npm trust github bartmachine --file release-js.yml --repo kapelner/bartMachine --allow-publish
   ```

Things the page warns about: npm does not verify the configuration when you save it; a new configuration "must complete its first successful
publish within 2 days", so create it just before the second release, not months ahead; a connection cannot be edited, only deleted and
recreated; `repository.url` in `package.json` must exactly match the GitHub repository (it is
`git+https://github.com/kapelner/bartMachine.git`; the match is case-sensitive,
[Provenance](https://docs.npmjs.com/generating-provenance-statements)).

The publishing job, after jobs that built the prebuilds and the wasm files (adapted from the example on the trusted publishers page):

```yaml
  publish:
    runs-on: ubuntu-latest
    permissions:
      id-token: write
      contents: read
    steps:
      - uses: actions/checkout@v6
      - uses: actions/setup-node@v6
        with: { node-version: '24', registry-url: 'https://registry.npmjs.org' }
      # download the artifacts into javascript/engine, javascript/prebuilds and javascript/wasm, then:
      - run: npm publish
        working-directory: javascript
```

### 5. The release, step by step

From a clean checkout of the commit to release. Step 2 needs python3, g++ and R with RcppEigen, BH and dqrng (or `BART_INCLUDE_DIRS`, see the
top of `bindings/vendor.py`).

1. Set `version` in `javascript/package.json`, add the entry to `javascript/CHANGELOG.md`, commit.
2. Make the engine copy, build and test on this machine:

   ```sh
   git status --short            # must print nothing
   cd javascript
   npm ci                        # or npm install while there is no package-lock.json
   npm run vendor                # python3 ../bindings/vendor.py engine
   npm run build && npm test && npm run test:types
   npm run build:wasm            # needs emcc
   npm run prebuild              # prebuilds/<this platform>
   ```
3. Add the prebuilds of the other platforms from CI, so that `prebuilds/` holds one folder per platform of section 3.
4. Look at what the tarball will contain. `engine/`, `prebuilds/` and `wasm/` are git-ignored; the `files` list in `package.json` is what puts
   them into the package, so check for each of them:

   ```sh
   npm pack --dry-run                      # lists every file, the size and the file count
   npm pack --dry-run --json | grep -c '"path": "engine/'
   npm pack --dry-run --json | grep -E '"path": "(wasm|prebuilds)/'
   ```

   On 2026-12-18, with the engine copied but no prebuilds, no wasm build and no README, the dry run (npm 9.2.0) reported 519 files, 1.06 MB
   packed and 6.3 MB unpacked, 507 of the files under `engine/`: the git-ignored engine is included. There must be no `build/`,
   `node_modules/` or `*.tgz` in the list, and no file with a secret
   ([Creating and publishing unscoped public packages](https://docs.npmjs.com/creating-and-publishing-unscoped-public-packages)).
5. Install the real tarball into an empty project and use it, with the prebuild and compiled from source:

   ```sh
   npm pack                                               # writes bartmachine-0.1.0.tgz
   mkdir /tmp/bm-npm && cd /tmp/bm-npm && npm init -y
   npm install /path/to/javascript/bartmachine-0.1.0.tgz
   node -e "import('bartmachine').then(m => console.log(Object.keys(m)))"
   npm install /path/to/javascript/bartmachine-0.1.0.tgz --build-from-source
   ```
6. Tag and push the tag `javascript-vX.Y.Z` (the folder's name, as for every language; plain `v...` tags are versions of the R package, and
   `release-js.yml` starts on `javascript-v*`).

   ```sh
   git tag -a javascript-v0.1.0 -m "bartmachine 0.1.0 for JavaScript"
   git push origin javascript-v0.1.0
   ```
7. Publish the first version by hand, from `javascript/`. Either directly (asks for the second factor):

   ```sh
   npm publish --dry-run
   npm publish
   ```

   or staged, which lets you look at the package on the registry before anybody can install it
   ([Staged publishing](https://docs.npmjs.com/staged-publishing)):

   ```sh
   npm stage publish                 # for a new package this publishes a public placeholder version 0.0.0-stage
   npm stage list bartmachine
   npm stage download <stage-id>     # the tarball as the registry holds it
   npm stage approve <stage-id>      # asks for the second factor; now it is public
   ```
8. Check https://www.npmjs.com/package/bartmachine, then `npm install bartmachine` in an empty project on each platform. Then make the settings
   of sections 1 (step 5) and 4.

### 6. Dry run

npm has no public test registry (the documentation names none; could not verify that none exists). What there is:

- `npm pack --dry-run` and `npm publish --dry-run`: report what would be done and change nothing
  ([npm publish](https://docs.npmjs.com/cli/v11/commands/npm-publish), [npm pack](https://docs.npmjs.com/cli/v11/commands/npm-pack)).
- `npm pack` and installing the tarball (step 5 above): tests everything but the upload.
- `npm stage publish` (step 7): the upload happens, the release does not.
- A local registry. [Verdaccio](https://verdaccio.org/docs/what-is-verdaccio/) is a private npm registry that runs on
  `http://localhost:4873`:

  ```sh
  npx verdaccio                                                         # starting it this way: not checked
  npm adduser --registry http://localhost:4873 --auth-type=legacy
  npm publish --registry http://localhost:4873
  npm install bartmachine --registry http://localhost:4873
  ```

  ([Verdaccio with npm](https://verdaccio.org/docs/setup-npm/); that page says `adduser` exists in npm 10 and 11 and was removed in npm 12.)

### 7. Review and automated checks

There is no human review. The registry checks the name (section 2), that the version was never used (section 9), and the authentication. With
trusted publishing a wrong workflow file name, environment or `repository.url` shows up only as an authentication error at publish time. After
publication, users and scanners see: the provenance statement (from the second release on), verified with `npm audit signatures`
([Provenance](https://docs.npmjs.com/generating-provenance-statements)); the `install` script, which security tools point out in every package
that has one (not checked); and the file list.

### 8. Announcing

1. npmjs.com: the package page shows the README, the keywords and the repository link.
2. The CDNs serve the files of public npm packages without registration, so the wasm build is available once the version is published:

   ```text
   https://cdn.jsdelivr.net/npm/bartmachine@0.1.0/wasm/bartmachine.mjs
   https://cdn.jsdelivr.net/npm/bartmachine@0.1.0/wasm/bartmachine.wasm
   https://unpkg.com/bartmachine@0.1.0/wasm/bartmachine.mjs
   ```

   URL forms from [jsDelivr](https://github.com/jsdelivr/jsdelivr) and [UNPKG](https://unpkg.com/). jsDelivr does not serve packages over
   150 MB (and names 20 MB for single files "in the case of GitHub"). Put these URLs, with an exact version, in the README's browser example,
   and open them once after the release. That `lib/browser.js` finds the `.wasm` file when it is loaded from a CDN was not checked.
3. A GitHub release for the tag `javascript-v0.1.0`, and the TypeDoc pages (`npm run docs`) wherever the documentation is hosted.
4. Newsletters such as JavaScript Weekly and Node Weekly: how they take submissions was not checked.

### 9. Later releases and withdrawing a bad one

- Bump the version (semantic versioning), add the changelog entry, repeat section 5; from the second release the tag can start the workflow of
  section 4.
- A version can be published once: "that specific name and version combination can never be used again", also after an unpublish
  ([npm publish](https://docs.npmjs.com/cli/v11/commands/npm-publish)).
- Withdrawing a bad release, in order of preference ([Unpublish policy](https://docs.npmjs.com/policies/unpublish),
  [npm deprecate](https://docs.npmjs.com/cli/v11/commands/npm-deprecate)):
  1. Publish the fix as a new version, then deprecate the bad one. It stays installable, and every install prints your message:

     ```sh
     npm deprecate bartmachine@0.1.0 "wrong results in ...; use 0.1.1"
     npm deprecate bartmachine@0.1.0 ""          # takes the deprecation back
     ```
  2. Unpublish, only for what must not stay public. Within 72 hours of publishing it is allowed if no other public package depends on it;
     after 72 hours only if, in addition, the package had fewer than 300 downloads in the last week and has a single owner:

     ```sh
     npm unpublish bartmachine@0.1.0
     ```

     It cannot be undone. `npm unpublish bartmachine --force` removes every version; after that no version can be published under the name for
     24 hours.
- If a token or another secret was in the tarball, change the secret first: unpublishing does not recall copies already downloaded.

## Releasing the MATLAB and Octave toolbox `bartmachine`

Notes for the maintainer. Package: `matlab/` in kapelner/bartMachine, version 0.1.0: the package folder `+bartmachine`, a MEX file built by
`make.m` (MATLAB and GNU Octave), tests in `matlab/tests`. Destinations: MATLAB File Exchange as a `.mltbx` toolbox, linked to GitHub releases;
for Octave, the Octave Packages index. Everything below was checked against the linked pages on 2026-12-18 unless a sentence is marked
"(not checked)" or "(could not verify: ...)". No MATLAB was available when these notes were written, so no MATLAB command below was run.

Three findings change the plan and come first:

- **File Exchange does not take MEX files.** MATLAB's packaging page says: "you cannot submit your package to File Exchange if it contains any
  of these types of files": "MEX files" and "Other binary executable files, such as DLL files or ActiveX controls"
  ([Create and share toolboxes](https://www.mathworks.com/help/matlab/matlab_prog/create-and-share-custom-matlab-toolboxes.html)). So the
  toolbox on File Exchange holds the sources and `make.m`, and the user compiles once. Prebuilt MEX files go on the GitHub release as separate
  downloads (section 3).
- **File Exchange follows the releases of the whole repository.** kapelner/bartMachine also releases the R package and other languages. How
  File Exchange treats a release whose tag is not a plain version number, or which belongs to another language, is not documented
  (could not verify). The safe arrangement is a small repository of its own for the toolbox, for example `kapelner/bartmachine-matlab`, whose
  only releases are toolbox versions (section 4).
- **The packaging script for the `.mltbx` does not exist yet** (ROADMAP.md, 2.3.0). `matlab/README.md` and `matlab/doc/GettingStarted.m` exist.

### 1. Accounts and one-time setup

1. A MathWorks account with a MATLAB Central community profile: log in at https://www.mathworks.com/matlabcentral/fileexchange/ and create the
   profile when asked ([About File Exchange](https://www.mathworks.com/matlabcentral/content/fx/about.html)). Whether MathWorks requires
   two-factor authentication: not checked.
2. A GitHub account with rights on the repository to link. File Exchange keeps a read-only copy of the linked repository and updates it by
   itself (same page). Whether the link asks you to install a GitHub app or to authorize an application: not checked.
3. A toolbox identifier. Generate one UUID, write it into the packaging script (section 5) and never change it: it is the creation argument
   `identifier` of `ToolboxOptions`
   ([ToolboxOptions](https://www.mathworks.com/help/matlab/ref/matlab.addons.toolbox.toolboxoptions.html)). That MATLAB uses it to recognize a
   new version of the same toolbox is the reason to keep it (not checked on the page).

   ```sh
   python3 -c "import uuid; print(uuid.uuid4())"
   ```
4. Octave Packages needs nothing but the GitHub account: an entry is a pull request to https://github.com/gnu-octave/packages.

### 2. Is the name free?

File Exchange has no registry of unique names (not checked: the "About" page states no naming rule). Submissions are found by title and tags, so
search before choosing the title:

```text
https://www.mathworks.com/matlabcentral/fileexchange/?q=bartmachine
https://www.mathworks.com/matlabcentral/fileexchange/?q=bayesian+additive+regression+trees
```

The search was not run for these notes (could not verify: a request to mathworks.com/matlabcentral made with curl on 2026-12-18 was refused
with HTTP 403; the form of the search URL is from memory). What must be unique on the user's machine is the package folder: a second toolbox
with a folder `+bartmachine` on the path would clash (not checked in the documentation).

Octave Packages: the entry is the file `packages/bartmachine.yaml`, and the name must be lower case. The index page
https://gnu-octave.github.io/packages/ was read on 2026-12-18 only as far as the letter "f" and had no BART package there; check the whole
list, and https://github.com/gnu-octave/packages/tree/main/packages for the file name, before the pull request.

### 3. MEX files per platform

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
does not allow that. So:

1. **File Exchange toolbox (`.mltbx`), source only:** `+bartmachine`, `src/`, `engine/`, `make.m`, `tests/`, the Getting Started guide. The user
   runs `mex -setup C++` once and then `make`. Say so in the first lines of the summary and of the guide.
2. **Prebuilt MEX files as extra files of the GitHub release**, one zip per platform, each to be unpacked into `+bartmachine/+internal/`. Build
   them on GitHub Actions with [matlab-actions/setup-matlab](https://github.com/matlab-actions/setup-matlab) and `matlab-actions/run-command`
   on Linux, Windows and macOS runners; for public repositories MATLAB is licensed automatically there. Which compiler MATLAB finds on each
   runner was not checked.
3. `make.m` compiles with `-R2018a`. Which MATLAB releases can load a MEX file built by a newer release was not checked: build with the oldest
   release you want to support, and set that as `MinimumMatlabRelease`.

In `ToolboxOptions`, `SupportedPlatforms` has the fields `Win64`, `Glnxa64`, `Mac` and `MatlabOnline`. Set `MatlabOnline` to false unless the
build has been tried there (a compiler in MATLAB Online: not checked).

#### OpenMP on macOS

Apple's compiler has OpenMP switched off and Apple ships no `libomp` ([R for macOS: OpenMP](https://mac.r-project.org/openmp/)). `make.m`
therefore leaves OpenMP out on every Mac (`openmp = ... && ~ismac`), in MATLAB and in Octave: the toolbox runs on one thread there, with the
same results. A multi-threaded macOS MEX file would have to carry `libomp` with it (statically linked, or the dylib beside the MEX file); that
is not built today. On Linux the MEX file links GCC's `libgomp`, on Windows MSVC's OpenMP runtime; whether these can conflict with the OpenMP
library MATLAB itself loads was not checked.

### 4. Trusted publishing or tokens

Neither exists here. File Exchange has no OIDC and no upload tokens for this purpose (not checked): it **pulls** from GitHub. The settings
([About File Exchange](https://www.mathworks.com/matlabcentral/content/fx/about.html),
[GitHub Releases in File Exchange](https://www.mathworks.com/matlabcentral/discussions/highlights/132204-github-releases-in-file-exchange)):

1. On your File Exchange account page choose "Publish", then link a GitHub repository.
2. Choose the connection "GitHub Releases" (recommended by MathWorks). The other choice, "Default Branch", publishes every commit within 24
   hours, which is wrong for a toolbox that needs a built `.mltbx`.
3. From then on, every new release that File Exchange accepts updates the submission. If the release has a `.mltbx` file attached, File
   Exchange serves that file; without one it serves the release's zip.
4. Version numbers have the form major.minor.patch (patch optional), each part under six digits; labels such as `2-beta` are not recognized.
   The version inside the `.mltbx` should equal the release's version.
5. License: code uploaded directly gets a BSD license; for a GitHub-linked submission other licenses are allowed, so MIT stays. Keep `LICENSE`
   in the repository root.

Because of points 3 and 4, release the toolbox from a repository whose tags are plain versions (`0.1.0` or `v0.1.0`; which of the two forms
File Exchange expects: not checked). A user report on MATLAB Answers says that a `.mltbx` attached after File Exchange had already picked up
the release was ignored (found by search, not an official page: not checked). Create the release with the file attached in one step
(section 5).

### 5. The release, step by step

From a clean checkout. Step 2 needs python3, g++ and R with RcppEigen, BH and dqrng (or `BART_INCLUDE_DIRS`, see the top of
`bindings/vendor.py`).

1. Set the version (`+bartmachine/version.m`), update the changelog, commit.
2. Make the engine copy (git-ignored, and it must be inside the toolbox), build and test in MATLAB and in Octave:

   ```sh
   git status --short            # must print nothing
   python3 bindings/vendor.py matlab/engine
   cd matlab
   matlab -batch "make; addpath('tests'); runTests"
   octave --eval "make; addpath('tests'); runTests"
   ```
3. Remove what must not be in the File Exchange toolbox: the MEX file just built, and object files.

   ```sh
   rm -f +bartmachine/+internal/bartmex.mex* *.o *.obj
   ```
4. Package. The programmatic way exists since R2023a
   ([packageToolbox](https://www.mathworks.com/help/matlab/ref/matlab.addons.toolbox.packagetoolbox.html)). Save as `matlab/package.m`, with
   your UUID, and run `matlab -batch package`:

   ```matlab
   folder = fileparts(mfilename('fullpath'));
   opts = matlab.addons.toolbox.ToolboxOptions(folder, "PUT-THE-UUID-HERE");
   opts.ToolboxName = "bartmachine";
   opts.ToolboxVersion = "0.1.0";
   opts.Summary = "Bayesian additive regression trees (BART). Run make once after installing: a C++17 compiler is needed.";
   opts.AuthorName = "Adam Kapelner";
   opts.ToolboxMatlabPath = {folder};
   opts.ToolboxGettingStartedGuide = fullfile(folder, "doc", "GettingStarted.m");
   opts.MinimumMatlabRelease = "R2018a";      % set to the oldest release you tested
   opts.SupportedPlatforms.Win64 = true;
   opts.SupportedPlatforms.Glnxa64 = true;
   opts.SupportedPlatforms.Mac = true;
   opts.SupportedPlatforms.MatlabOnline = false;
   opts.OutputFile = fullfile(folder, "bartmachine.mltbx");
   matlab.addons.toolbox.packageToolbox(opts);
   ```

   The property names are from the ToolboxOptions page; the script as a whole was not run (not checked). By default the toolbox takes the files
   of the folder; set `opts.ToolboxFiles` to leave out `build/` and anything else that does not belong (the default and the exact form of that
   property: not checked). The Getting Started guide: the packaging page expects "a live script named `GettingStarted.m` in a `doc` subfolder";
   in older releases live scripts were `.mlx` files (not checked).
5. Check the artifact. Install it in a fresh MATLAB session, compile, run the tests
   ([installToolbox](https://www.mathworks.com/help/matlab/ref/matlab.addons.toolbox.installtoolbox.html); from R2026b MathWorks recommends
   `mpminstall`, and `mpmuninstall` to remove):

   ```matlab
   info = matlab.addons.toolbox.installToolbox('bartmachine.mltbx')   % or: mpminstall("bartmachine.mltbx")
   make
   runTests
   ```

   A `.mltbx` is a zip archive (not checked), so `unzip -l bartmachine.mltbx` should list `engine/VERSION` and no `*.mex*` file.
6. Tag, and create the GitHub release with the toolbox attached in the same command (in the repository that File Exchange is linked to):

   ```sh
   git tag -a v0.1.0 -m "bartmachine toolbox 0.1.0"
   git push origin v0.1.0
   gh release create v0.1.0 bartmachine.mltbx --verify-tag --title "bartmachine 0.1.0" --notes-file CHANGELOG-0.1.0.md
   gh release upload v0.1.0 bartmex-linux.zip bartmex-windows.zip bartmex-macos-arm64.zip     # the prebuilt MEX files, afterwards
   ```

   (`gh release create` and its flags are from `gh release create --help`; `gh release upload`: not checked.) If the toolbox is released from
   the main repository after all, the tag would be `matlab-v0.1.0`: test first whether File Exchange accepts it.
7. First release only: link the repository on File Exchange (section 4), fill in title, summary and tags, and check that the download button
   delivers the `.mltbx`.

### 6. Dry run

File Exchange has no test instance (not checked). What can be tried without publishing:

- Step 5 above, on each platform: install the `.mltbx`, compile, test, uninstall.
- `gh release create ... --draft` makes a draft release to look at. Whether File Exchange ignores drafts and prereleases: not checked.
- Link a scratch repository to a scratch File Exchange submission first, and delete it afterwards (how to delete a submission is not on the
  "About" page: not checked).
- Octave: build the package tarball and run `pkg install bartmachine-0.1.0.tar.gz` locally (section 8).

### 7. Review and automated checks

- **File Exchange:** the "About" page describes no review before publication. It says that people who download GitHub-linked files "are
  responsible for validating the content and licensing of these files". Afterwards users rate (one to five stars) and comment in public, and
  offensive comments are removed. The rule against MEX and other binary files is stated in the MATLAB documentation; whether it is enforced by
  a person, by a scan, or only on complaint: could not verify.
- **Octave Packages:** every pull request is checked automatically by GitHub Actions and must then be approved and merged by a member of the
  gnu-octave organization ([CONTRIBUTING.md](https://github.com/gnu-octave/packages/blob/main/CONTRIBUTING.md)). The Ubuntu and Fedora
  packages named in the YAML file are installed during that check.

### 8. Announcing, and Octave Packages

1. File Exchange is where MATLAB users look, also from inside MATLAB (the Add-Ons panel). Choose tags with care: concise nouns, spelled out,
   comma separated. Put the File Exchange link in the repository's README.
2. MATLAB Central has discussion areas; whether announcements of toolboxes are welcome there: not checked.
3. A GitHub release with the changelog.

**Octave Packages: does it fit?** The index (https://gnu-octave.github.io/packages/) lists a package by one YAML file with `description`,
`links` (license with its SPDX identifier, repository, documentation, issue tracker), `maintainers`, and `versions`, each with `id`, `date`,
`sha256`, `url` of a tarball or zip, and `depends`. A dependency `"pkg"` declares that Octave's `pkg` tool can install it; packages that do not
follow the Octave package format must link to their own installation instructions. The CONTRIBUTING page states no license condition.

As it is, `matlab/` is not an Octave package: the format requires the files `DESCRIPTION` and `COPYING` at the top, with `.m` files under
`inst/` and code to compile under `src/` with a Makefile ([Creating packages](https://docs.octave.org/latest/Creating-Packages.html)). Two ways:

- List it now, without `"pkg"` in `depends`, with a link to instructions ("unpack, run `make`, add the folder to the path"). Little work, and
  `pkg install` does not work.
- Make a real package tarball in a release step: `DESCRIPTION`, `COPYING` (the MIT text), `inst/+bartmachine/`, `src/` with the engine and a
  Makefile that builds `bartmex.mex`. Then `pkg install` works and the automatic check tests it. The `url` must point to that tarball as a
  release asset, not to GitHub's automatic source archive, because the engine is git-ignored. Whether `pkg` installs a `+package` folder with a
  `private` subfolder correctly was not checked. This is worth doing only if there are Octave users; decide after 0.1.0.

### 9. Later releases and withdrawing a bad one

- New version: bump the version in `version.m` and in the packaging script (same UUID), update the changelog, repeat section 5. The new GitHub
  release updates File Exchange by itself. For Octave Packages add the new entry at the top of `versions` in the YAML file by pull request (the
  first entry is the one recommended to users).
- File Exchange keeps a version history of a submission (not checked). Withdrawing one bad version: the documented mechanism is only "a new
  release updates the submission", so publish a fixed version at once. Whether deleting the GitHub release, or marking it a prerelease, takes
  the version off File Exchange, and how to delete a whole submission: could not verify (not on the "About" page).
- Octave Packages: a pull request that removes the bad entry from `versions`.
- A GitHub release can be deleted, but a `.mltbx` that users already installed stays installed: describe the problem in the release notes of
  the fixed version.

## Releasing `BartMachine.jl` to Julia's General registry, and its binaries through Yggdrasil

Two things are released, in this order: the binaries (`bartmachine_jll`, made by BinaryBuilder on Yggdrasil's servers) and then the package
(`BartMachine`, in `julia/`), which depends on them.

Checked on 2026-12-18 in `Registry.toml` of General: there is no `BartMachine`; the nearest names are `BartIO` and `BART_jll` (far enough for the
automatic name check).

### 1. The binaries: a pull request to Yggdrasil

1. The engine must be reachable at a commit: the recipe (`julia/yggdrasil/build_tarballs.jl`) names a commit of `kapelner/bartMachine` by its hash.
   **Put the hash of the released commit there** (it has a placeholder now), and the SHA-256 of the dqrng tarball if its version changes.
2. Fork <https://github.com/JuliaPackaging/Yggdrasil>, copy the recipe to `B/bartmachine/build_tarballs.jl`, open a pull request titled
   `[bartmachine] New recipe, v2.2.0` from a fresh branch (not the fork's default branch).
3. Their CI builds it for every platform (Linux glibc and musl on x86-64, i686, aarch64, armv6l/7l, ppc64le, riscv64; macOS x86-64 and arm64; Windows;
   FreeBSD), each with both C++ string ABIs. Reviewers check: sources pinned by hash, the license installed (`install_license`), no "Linked library …
   could not be resolved" in the audit, the oldest GCC that works (`preferred_gcc_version`; C++17 needs 8 or so; they ask to avoid 11+), and
   `julia_compat`. On merge, the JLL package `bartmachine_jll` is created at `JuliaBinaryWrappers/bartmachine_jll.jl` and registered in General by
   itself (JLL registrations wait 15 minutes).
4. To try it first on your own Linux machine: `julia --project=. -e 'using Pkg; Pkg.add("BinaryBuilder")'`, then
   `julia build_tarballs.jl --verbose --debug x86_64-linux-gnu-cxx11` and `--deploy=local` to get the JLL into `~/.julia/dev`. It needs Linux with user
   namespaces (or Docker) and downloads compilers of several GB. **I could not run this here** (no downloads of toolchains).

The UUID of `bartmachine_jll` is fixed by its name (BinaryBuilder derives it): `3513d0db-115a-5979-9504-ad8b877d5bef`, which `julia/Project.toml`
already has. If Yggdrasil's maintainers want another name (they usually keep upstream's spelling, which would be `bartMachine`), the UUID changes: compute
it as `julia/yggdrasil/README.md` shows and change `Project.toml` and `src/BartMachine.jl`.

Every later engine version needs a new Yggdrasil pull request (version and commit hash), before the Julia package that needs it.

### 2. The package

Before registering:

- In `julia/Project.toml` delete the `[sources]` section, and delete `julia/dev/` (the stand-in for the JLL used until now). Set `[compat]
  bartmachine_jll` to the engine version (`"2.2"`). Run the tests against the real JLL: `julia --project=julia -e 'using Pkg; Pkg.test()'`.
- Rules that the automatic merge checks (<https://juliaregistries.github.io/RegistryCI.jl/stable/guidelines/>): the name is an identifier starting
  with a capital, at least 5 characters, no "julia", not ending in "jl", not within Damerau–Levenshtein distance 3 of an existing name; every
  dependency and `julia` have an upper-bounded `[compat]` entry (they have; JLLs are exempt); version without pre-release; the package installs and
  loads; an OSI license **in the package's own directory** — for a subdirectory package a copy, not a link (`julia/LICENSE` is one).
- One rule fails and needs a human: "Repo URL must end with `/PackageName.jl.git`". The repository is `bartMachine.git`. Either ask in the
  registration pull request (and in `#pkg-registration` on the Julia Slack) for a manual merge, which is given for subdirectory packages of
  multi-language repositories, or mirror `julia/` into a repository `kapelner/BartMachine.jl` (a `git subtree split`) and register that. I could not
  check which the maintainers prefer today.

Registering (<https://github.com/JuliaRegistries/Registrator.jl>):

1. Install the Registrator GitHub app on `kapelner/bartMachine` once.
2. Comment on the commit to release (on the default branch; another needs `branch=`):

   ```
   @JuliaRegistrator register subdir=julia

   Release notes:

   First release: BART for regression and classification, …
   ```

3. Registrator opens a pull request to <https://github.com/JuliaRegistries/General>. A **new package waits 3 days** for comments; a new version
   15 minutes. Watch the pull request: people do comment on names and on missing documentation.

Tags and releases: `.github/workflows/julia-tagbot.yml` (TagBot's `example.yml`) runs TagBot with

```yaml
        with:
          token: ${{ secrets.GITHUB_TOKEN }}
          subdir: julia
          ssh: ${{ secrets.DOCUMENTER_KEY }}   # so that the tag starts the documentation build (a tag pushed with GITHUB_TOKEN starts no workflow)
```

TagBot then creates the tag `BartMachine-v0.1.0` and a GitHub release after the registration is merged.

Documentation: `julia/docs/make.jl` builds the Documenter site and deploys it with `deploydocs(dirname = "julia", tag_prefix = "BartMachine-", …)`;
`.github/workflows/julia-docs.yml` runs it. It needs a deploy key (`DocumenterTools.genkeys`: the public key as a deploy key with write access,
the private one as the secret `DOCUMENTER_KEY`). The R package's pkgdown site already uses `gh-pages`, hence the subdirectory `julia`, so the
two do not overwrite each other. Not run yet.

### Later releases, and withdrawing one

- Raise `version` in `Project.toml`, comment `@JuliaRegistrator register subdir=julia` again. Versions must be the next patch, minor or major
  (0.1.0 → 0.1.1, 0.2.0 or 1.0.0; nothing skipped). A breaking release must say "breaking" in its release notes or the automatic merge refuses.
- Before 1.0 a minor step (0.1 → 0.2) is the breaking one in Julia's reading of SemVer.
- A broken version is **yanked** by a pull request to General that adds `yanked = true` under that version in `B/BartMachine/Versions.toml`; Pkg then
  does not choose it, existing manifests still install it. Release a fixed patch version as well. A version can never be registered again with other
  contents.

### Announcing

<https://discourse.julialang.org> category "Package Announcements" (the usual place; tag `ann`), the `#statistics` and `#machine-learning` channels of
the Julia Slack/Zulip, and JuliaHub indexes the documentation by itself. An MLJ interface is what Julia's ML users will ask for first; it is not
written (see the report).

### Checked / not checked

Checked here: the package's tests on Julia 1.13.5 against a library built on this machine (`julia/TESTED.md`). Not done: BinaryBuilder, any
platform but Linux x86-64, Julia 1.10 (the declared minimum), Registrator, TagBot, deploying the documentation.

## Releasing the Java package (`java/`) to Maven Central

Coordinates: `io.github.kapelner:bartmachine:0.1.0`. Checked on 2026-12-18 against Sonatype's documentation (links below). "Not checked" marks what
I could not verify.

### Is the name free?

`https://repo.maven.apache.org/maven2/io/github/kapelner/` answered 404 on 2026-12-18: nothing is published under that namespace, so the
artifact `bartmachine` is free there. The namespace itself is yours by your GitHub login (next section); nobody else can take it.

### One-time setup

1. **Account and namespace.** Sign in at <https://central.sonatype.com> with GitHub. Someone who signs up with GitHub gets the verified
   namespace `io.github.<github username>` automatically, here `io.github.kapelner`; an organization's name is not supported this way. If no
   namespace appears, write to central-support@sonatype.com. ([register](https://central.sonatype.org/register/central-portal/),
   [namespaces](https://central.sonatype.org/register/namespace/))
2. **A user token.** <https://central.sonatype.com/usertoken> > "Generate User Token", give it a name and an expiry. It is a username and a
   password, shown once. ([token](https://central.sonatype.org/publish/generate-portal-token/)) Put it in `~/.m2/settings.xml`:
   ```xml
   <settings><servers><server><id>central</id><username>TOKEN-USERNAME</username><password>TOKEN-PASSWORD</password></server></servers></settings>
   ```
   The id `central` is what `publishingServerId` in `java/pom.xml` names.
3. **A GPG key**, since every file needs a signature. ([GPG](https://central.sonatype.org/publish/requirements/gpg/))
   ```sh
   gpg --gen-key
   gpg --list-keys
   gpg --keyserver keyserver.ubuntu.com --send-keys <KEYID>
   ```
   Supported key servers: keyserver.ubuntu.com, keys.openpgp.org, pgp.mit.edu. Central verifies against the primary key; the page says to
   remove signing subkeys if you have them.
4. There is **no trusted publishing** (OIDC without a token) on the pages I read: publishing from GitHub Actions needs the token and the GPG key
   as secrets. (Not found, which is not proof that it does not exist.)

### What Central requires, and where the POM has it

([requirements](https://central.sonatype.org/publish/requirements/)) Each is in `java/pom.xml` already:

| Requirement | Where |
|---|---|
| `groupId`, `artifactId`, a version that is not `-SNAPSHOT` | top of the POM |
| `name`, `description`, `url` | present |
| `licenses` | MIT |
| `developers` | Adam Kapelner |
| `scm` (`connection`, `developerConnection`, `url`) | present; fix the branch in `url` if the default branch is not `master` |
| `-sources.jar` and `-javadoc.jar` | `maven-source-plugin`, `maven-javadoc-plugin` (always on) |
| `.asc` signature of every file | `maven-gpg-plugin`, profile `release` |
| `.md5` and `.sha1` | made by `central-publishing-maven-plugin` |

### Prebuilt binaries per platform

The jar holds the engine for every platform under `io/github/kapelner/bartmachine/native/<os>-<arch>/` and unpacks the right one. The profile
`release` refuses to build unless these five files are in `java/native/`:

```
linux-x86_64/libbart.so   linux-aarch64/libbart.so   macos-aarch64/libbart.dylib   macos-x86_64/libbart.dylib   windows-x86_64/bart.dll
```

`java/build_native.sh` makes the one for the machine it runs on. Build them on GitHub Actions runners (`ubuntu-latest`, `ubuntu-24.04-arm`,
`macos-14`, `macos-13`, `windows-latest`), upload them as artifacts, and download all five into `java/native/` in the job that makes the jar.
Things to decide there, none of which I tested:

- Linux: build on the oldest distribution you want to support (or in a `manylinux` container), since the library needs the glibc and libstdc++
  it was built with or newer. It links `libgomp` dynamically.
- macOS: Apple's clang has no OpenMP; either install `libomp` and ship it beside the library, or build without OpenMP (one thread).
- Windows: MSVC's OpenMP runtime (`vcomp140.dll`) must be on the user's machine, or build with MinGW and link the runtime statically.

Only `linux-x86_64` was built and tested here.

### The release

```sh
cd java
mvn -Prelease verify                     # a dry run: builds, tests, signs; uploads nothing
mvn -Prelease deploy                     # uploads the bundle; Central validates it
```

To make the bundle without uploading it, set `<skipUpload>true</skipUpload>` in the configuration of `central-publishing-maven-plugin`: `mvn
-Prelease deploy` then leaves `target/central-publishing/central-bundle.zip` and stops. (The option is documented; I did not run it.)

`autoPublish` is `false` in the POM, so after `deploy` the deployment waits at <https://central.sonatype.com/publishing/deployments> as
"Validated". Look at the files there, then press **Publish**; or press **Drop** to throw it away. Until you press Publish nothing is public, so
this is the dry run with the real registry. ([publishing with Maven](https://central.sonatype.org/publish/publish-portal-maven/); the plugin
does not work with Maven 4.)

A test registry: Central has none, but **snapshots** work as one. Enable them for the namespace
(<https://central.sonatype.com/publishing/namespaces> > "Enable SNAPSHOTs"), set the version to `0.1.0-SNAPSHOT`, and `mvn deploy`. Snapshots
are not validated, can be overwritten, and are removed after about 90 days. ([snapshots](https://central.sonatype.org/publish/publish-portal-snapshots/))

Then tag the commit (`java-v0.1.0`) and make a GitHub release.

### What reviewers check

Nobody reviews a release by hand. Central validates the bundle by machine: the POM fields above, sources and Javadoc jars, signatures that
verify against a key on a key server, and checksums. A failure is shown under "Validation Results" of the deployment.

### Announcing

- The README of the repository and the `CHANGELOG.md` of the package.
- <https://central.sonatype.com/artifact/io.github.kapelner/bartmachine> appears by itself; javadoc.io serves the Javadoc of anything on Central
  at `https://javadoc.io/doc/io.github.kapelner/bartmachine` (not checked for this artifact, as it does not exist yet).
- Where Java people who do statistics look: the r/java and r/MachineLearning subreddits, the Java channels of the "awesome" lists
  (`awesome-java`, `awesome-machine-learning` take pull requests), and the bartMachine site. (My suggestion; no official place exists.)

### Later releases, and a bad one

- Raise `<version>` in the POM, add to `CHANGELOG.md`, tag, `mvn -Prelease deploy`, Publish.
- **A published version cannot be changed or deleted**: "No" is Central's answer. Publish a fixed version (`0.1.1`) and say in the changelog
  that the bad one should not be used. ([FAQ](https://central.sonatype.org/faq/can-i-change-a-component/))
- A deployment that is validated but not yet published can be dropped, in the portal or through the API.

## Releasing the Ruby gem `bartmachine` to RubyGems.org

Notes for the maintainer. Package: `ruby/` in kapelner/bartMachine, gem `bartmachine` 0.1.0 (module `BartMachine`), a native extension with Rice
and `extconf.rb`. Everything below was checked against the linked pages on 2026-12-18 unless a sentence is marked "(not checked)" or
"(could not verify: ...)". Registry rules change: re-read the linked page before you rely on a step.

`README.md`, `CHANGELOG.md` and the guide (`ruby/guide/`), which the gemspec lists or links to, exist.

### 1. Accounts and one-time setup

1. Create an account at https://rubygems.org/sign_up. You need an e-mail address, a handle and a password
   ([Publishing your gem](https://guides.rubygems.org/publishing/)).
2. Turn on multi-factor authentication before the first push. The gemspec sets `"rubygems_mfa_required" => "true"`, and for a gem with that
   metadata every owner must have MFA enabled to push
   ([Setting up multi-factor authentication](https://guides.rubygems.org/setting-up-multifactor-authentication/)). On the same page:
   - Methods: WebAuthn (security key, device biometrics or passkey; recommended) and an authenticator app (TOTP). No SMS.
   - Level: choose "UI and API". Then the web site, `gem signin`, `gem push`, `gem yank` and `gem owner` all ask for a code.
   - Recovery codes are shown once, when MFA is enabled. Store them.
3. Owners: the account that first pushes the gem owns it. Add a second owner afterwards so that the gem does not depend on one account:

   ```sh
   gem owner bartmachine --add OTHER_HANDLE_OR_EMAIL
   ```

   ([command reference](https://guides.rubygems.org/command-reference/)). RubyGems.org also has organizations; not checked.
4. On GitHub, create an environment named `release` in the repository settings if you use trusted publishing (section 4).

### 2. Is the name free?

Checked on 2026-12-18 (2026-12-17 22:58 UTC): all answered HTTP 404, so no gem named `bartmachine` (or `bart_machine`) existed:

```sh
curl -s -o /dev/null -w "%{http_code}\n" https://index.rubygems.org/info/bartmachine            # 404
curl -s -o /dev/null -w "%{http_code}\n" https://rubygems.org/api/v1/gems/bartmachine.json      # 404
curl -s -o /dev/null -w "%{http_code}\n" https://rubygems.org/api/v1/gems/bart_machine.json     # 404
```

Check again on the day of the release, with the commands above or with

```sh
gem search --remote --exact bartmachine      # lists the gem if it exists (output for a free name: not checked)
```

Notes:

- The naming guide recommends lower case, underscores between the words of a module name (`bart_machine` for `BartMachine`), and a dash only for
  an extension of another gem ([Name your gem](https://guides.rubygems.org/name-your-gem/)). `bartmachine` in one word is allowed and matches the
  PyPI and npm names; users write `require "bartmachine"`.
- Whether RubyGems.org refuses names that are too similar to existing gems was not checked.
- A pending trusted publisher (section 4) names the gem; the guide does not say that it reserves the name (could not verify).

### 3. Prebuilt binaries

A gem with an extension is published in one of two ways ([Gems with extensions](https://guides.rubygems.org/gems-with-extensions/)):

- **Source gem** (platform `ruby`): the gem holds the C++ sources, and `gem install` compiles them on the user's machine with `extconf.rb`. The
  user needs a C++17 compiler, `make`, the Ruby headers and the gem `rice`. This is what `ruby/bartmachine.gemspec` describes
  (`s.extensions = ["ext/bartmachine/extconf.rb"]`), and it is the ordinary form for a gem of this size.
- **Precompiled (platform) gems**: one gem per platform, for example `bartmachine-0.1.0-x86_64-linux.gem`, with the compiled library inside.
  Such a gem "normally bundles a shared library for every Ruby version it supports". They are built with rake-compiler:
  `rake cross native gem RUBY_CC_VERSION=3.3.11:3.4.9`. RubyGems picks the platform gem when one matches and the source gem otherwise (the last
  sentence: not checked in the guide).

[rake-compiler-dock](https://github.com/rake-compiler/rake-compiler-dock) is the usual tool for the second way: Docker images with cross
compilers and several Ruby versions, for `x86_64-linux`, `aarch64-linux`, the musl variants, `x64-mingw-ucrt`, `x86_64-darwin`, `arm64-darwin`
and others. It needs Docker and is run as

```sh
gem install rake-compiler-dock
rake-compiler-dock bash -c "bundle && rake cross native gem"      # RCD_PLATFORM selects the platform
```

Recommendation for 0.1.0: publish the source gem only. Reasons: the Rakefile has no cross-compilation settings (`ext.cross_compile`,
`ext.cross_platform`); the extension is C++ with Rice and OpenMP, and how the cross-compiled gems link the C++ and OpenMP runtime libraries is
not described in the rake-compiler-dock README (could not verify); a source gem and platform gems can be added later under the same version
scheme, because a new platform of an existing version is a separate file (not checked in the guides).

#### OpenMP on macOS

Apple's compiler has OpenMP switched off and Apple ships no `libomp` ([R for macOS: OpenMP](https://mac.r-project.org/openmp/)). A source gem
bundles nothing, so on macOS the result depends on the user's machine. `ext/bartmachine/extconf.rb` tries `-fopenmp`, then
`-Xpreprocessor -fopenmp -lomp`; if neither links, it prints "OpenMP was not found: bartmachine will use one thread" and builds a
single-threaded extension with the same results. Put this in the README:

```sh
brew install libomp
gem install bartmachine -- --with-libomp-dir="$(brew --prefix libomp)"
```

A precompiled macOS gem would have to contain `libomp` (statically linked, or the dylib beside the extension); otherwise it is single-threaded.

### 4. Trusted publishing or tokens

RubyGems.org supports trusted publishing from GitHub Actions (OIDC, no stored token) and API keys
([Trusted publishing](https://guides.rubygems.org/trusted-publishing/)).

#### Trusted publishing for a gem that does not exist yet

1. Log in, open https://rubygems.org/profile/oidc/pending_trusted_publishers and click "Create".
2. Fill in: Owner name `kapelner`, Repository name `bartMachine`, GitHub Actions workflow name (the file name, e.g. `ruby-gem.yml`),
   Environment `release`, Gem name `bartmachine`. Leave the two "Workflow Repository" fields empty (they are for reusable workflows in another
   repository).
3. Click "Create Pending trusted publisher". After the first successful push it becomes an ordinary trusted publisher and you become the owner.

For an existing gem the same form is on the gem's page under "Trusted publishers".

The job must have `permissions: id-token: write` and `environment: release`. The guide's example uses the action `rubygems/release-gem@v1`. That
action does not fit this repository as it is: it assumes the Bundler release tasks ([release-gem](https://github.com/rubygems/release-gem)),
which `ruby/Rakefile` does not define, it runs in the repository root while the gem is in `ruby/`, and `rake release` creates a tag `v0.1.0`,
which here would be taken for a version of the R package (tags `v1.4.4`). Use
[rubygems/configure-rubygems-credentials](https://github.com/rubygems/configure-rubygems-credentials) instead, which exchanges the OIDC token
for a short-lived key and writes the credentials for the following steps:

```yaml
  push:
    runs-on: ubuntu-latest
    environment: release
    permissions:
      id-token: write
    steps:
      - uses: actions/checkout@v5
      - uses: ruby/setup-ruby@v1
        with: { ruby-version: ruby, working-directory: ruby, bundler-cache: true }
      - uses: rubygems/configure-rubygems-credentials@main
        with: { owner: "YOUR_RUBYGEMS_ACCOUNT_ID" }     # first release through a pending publisher only
      # vendor the engine (needs R, see section 5), then:
      - run: bundle exec rake build && gem push pkg/bartmachine-*.gem
        working-directory: ruby
```

The README of that action shows `bundle exec rake release` after it, not `gem push` (not checked: that a plain `gem push` picks up the
credentials). The `owner` input is the numeric account ID shown on the pending publishers page. Pin the action to a release or commit
instead of `@main`. The inputs `working-directory` and `ruby-version: ruby` of `ruby/setup-ruby` are written from memory (not checked).

#### API key

1. On rubygems.org: account settings, "API KEYS", "New API Key". Tick only the push scope, restrict the key to the gem once the gem exists, and
   set an expiry date ([API key scopes](https://guides.rubygems.org/api-key-scopes/)).
2. Use it for one command, without storing it in a file:

   ```sh
   GEM_HOST_API_KEY=<the key> gem push pkg/bartmachine-0.1.0.gem
   ```

For a first release done by hand, `gem signin` followed by `gem push` with the one-time code is enough; `gem signin` stores a key in the
credentials file ([Publishing your gem](https://guides.rubygems.org/publishing/)).

### 5. The release, step by step

From a clean checkout of the commit to release. Step 2 needs python3, g++ and R with RcppEigen, BH and dqrng (or `BART_INCLUDE_DIRS`, see the
top of `bindings/vendor.py`).

1. Set the version in `ruby/lib/bartmachine/version.rb`, add the entry to `ruby/CHANGELOG.md`, commit.
2. Make the engine copy, compile and test:

   ```sh
   git status --short            # must print nothing
   cd ruby
   bundle install
   bundle exec rake vendor       # python3 ../bindings/vendor.py ext/bartmachine/engine
   bundle exec rake test         # compiles first
   ```
3. Build the gem. `rake build` calls `gem build bartmachine.gemspec` and writes `pkg/bartmachine-0.1.0.gem`. Run the strict build once as well:
   it turns the warnings of the gemspec check into errors ([command reference](https://guides.rubygems.org/command-reference/)):

   ```sh
   bundle exec rake build
   gem build bartmachine.gemspec --strict --output /tmp/bartmachine-strict.gem
   ```
4. Inspect the gem. The engine is git-ignored, so check that it is inside, and that the compiled `lib/bartmachine/bartmachine.so` is not:

   ```sh
   gem specification pkg/bartmachine-0.1.0.gem          # metadata, licenses, files, extensions
   rm -rf /tmp/bm-gem && gem unpack pkg/bartmachine-0.1.0.gem --target /tmp/bm-gem
   ls /tmp/bm-gem/bartmachine-0.1.0/ext/bartmachine/engine    # VERSION, LICENSES, src, cpp, include
   find /tmp/bm-gem -name '*.so' -o -name '*.o' -o -name '*.bundle'    # must print nothing
   ls -l pkg/bartmachine-0.1.0.gem
   ```

   The gemspec's `s.files` takes `lib/**/*.rb` only, so the `.so` is left out by construction; the `find` confirms it.
5. Install the built gem the way a user would, in a clean place, and run something:

   ```sh
   gem install --local pkg/bartmachine-0.1.0.gem --install-dir /tmp/bm-gems
   GEM_HOME=/tmp/bm-gems ruby -e 'require "bartmachine"; puts BartMachine::VERSION'
   ```

   `gem install ./name.gem` is the test the guide gives ([Make your own gem](https://guides.rubygems.org/make-your-own-gem/)); `--install-dir`
   is listed by `gem help install` (RubyGems 4.0.23). Do this on Linux and on macOS, with and without libomp.
6. Tag and push the tag. The prefix `ruby-` is a suggestion, because plain `v...` tags are versions of the R package:

   ```sh
   git tag -a ruby-v0.1.0 -m "bartmachine 0.1.0 for Ruby"
   git push origin ruby-v0.1.0
   ```
7. Push the gem (by hand, or let the workflow of section 4 do it on the tag):

   ```sh
   gem signin
   gem push pkg/bartmachine-0.1.0.gem        # asks for the MFA code; or --otp CODE
   gem list --remote --exact bartmachine     # shows bartmachine (0.1.0), usually within a minute
   ```
8. API documentation: `bundle exec rake doc` builds YARD pages locally. rubydoc.info builds documentation for published gems by itself
   (not checked).

### 6. Dry run

The guides describe no test instance of RubyGems.org and `gem push` has no dry-run option in the
[command reference](https://guides.rubygems.org/command-reference/) (could not verify that none exists elsewhere). What there is instead:

- Steps 3 to 5 above: build, inspect, install from the file. This tests everything except the upload itself.
- `gem push --host HOST` pushes to another server that speaks the same protocol, for example a private gem server you run yourself
  (which servers exist and how to set one up: not checked).
- Remember that a push to RubyGems.org cannot be taken back completely (section 9), and that several hundred services are notified of every
  push ([Removing a published gem](https://guides.rubygems.org/removing-a-published-gem/)). If in doubt, push a prerelease version first
  (`0.1.0.rc1`; `gem install` skips prereleases unless `--pre` is given: not checked).

### 7. Review and automated checks

There is no human review. What is checked:

- `gem build` validates the gemspec (required fields, license identifiers, files that exist); `--strict` makes its warnings fatal.
- RubyGems.org refuses a push of an existing name by a non-owner, a version that was already pushed, and, for this gem, a push by an owner
  without MFA (sections 1 and 9).
- A gem may be removed by the administrators if the name is objectionable or infringes on intellectual property
  ([Name your gem](https://guides.rubygems.org/name-your-gem/)).

### 8. Announcing

1. RubyGems.org: the gem page shows the summary, the links from `s.metadata` and the versions.
2. The Ruby Toolbox (https://www.ruby-toolbox.com) lists every gem on RubyGems.org with at least one available release by itself. It reads the
   GitHub repository from `homepage` or `metadata["source_code_uri"]` (both set in the gemspec). To appear in a category, send a pull request
   to https://github.com/rubytoolbox/catalog
   ([Guide for library maintainers](https://www.ruby-toolbox.com/pages/docs/guides/guide_for_library_maintainers)).
3. Ruby Weekly (https://rubyweekly.com, published by Cooperpress): the site shows no submission form or address (could not verify how links are
   submitted; the usual way is to reply to an issue of the newsletter: not checked).
4. Other places the search turned up: RubyFlow (a community link log, https://rubyflow.com) and the Short Ruby newsletter, which takes
   proposals as GitHub issues at https://github.com/ShortRuby/submit (both not checked beyond the search result).
5. A GitHub release for the tag `ruby-v0.1.0` with the changelog entry.

### 9. Later releases and withdrawing a bad one

- Bump `BartMachine::VERSION`, add the changelog entry, repeat section 5. Follow semantic versioning so that `~> 0.1` constraints behave.
- A version can be pushed once: "A gem version can not be published twice"
  ([RubyGems blog, 2015](https://blog.rubygems.org/2015/04/13/permadelete-on-yank.html)). This also holds after a yank (stated in a 2026
  RubyGems.org security advisory found by search, not read in full: not checked).
- Withdraw a bad release with yank:

  ```sh
  gem yank bartmachine -v 0.1.0                 # add --platform PLATFORM for a platform gem, --otp CODE for MFA
  ```

  Yanking removes the version from the index, so `gem install` no longer finds it, and deletes the gem file
  ([Removing a published gem](https://guides.rubygems.org/removing-a-published-gem/)). The guide names no time limit and no way to undo a yank
  (could not verify either). Projects with that version in a `Gemfile.lock` break, so publish the fixed version first, then yank.
- If something secret was pushed, yanking is not enough: change the secret, because mirrors and webhooks received the gem at once (same page).
- To drop the MFA requirement of the gem, publish a version with `rubygems_mfa_required` set to `"false"`; there is no reason to.

## Releasing the C# package (`csharp/`) to nuget.org

Package id: `BartMachine`, version 0.1.0. Checked on 2026-12-18 against Microsoft's documentation (links below). "Not checked" marks what I
could not verify.

### Is the name free?

`https://api.nuget.org/v3-flatcontainer/bartmachine/index.json` answered 404 on 2026-12-18: there is no package with the id `BartMachine`
(ids are not case-sensitive). The first push takes the id.

### One-time setup

1. **Account.** Sign in at <https://www.nuget.org> with a Microsoft account and make a nuget.org account. The username cannot be changed
   later. Two-factor authentication on the Microsoft account is required.
   ([accounts](https://learn.microsoft.com/en-us/nuget/nuget-org/individual-accounts))
2. **Trusted publishing** (recommended, no long-lived secret): on nuget.org, your user menu > Trusted Publishing, add a policy with Repository
   Owner `kapelner`, Repository `bartMachine`, Workflow File (the file's name only, such as `release-csharp.yml`) and, if you use one, the
   Environment. The workflow then asks GitHub for an identity token and trades it for an API key that lives one hour.
   ([trusted publishing](https://learn.microsoft.com/en-us/nuget/nuget-org/trusted-publishing)) Whether a policy can be made before the
   package exists is not stated on that page; if nuget.org refuses, do the first push with an API key (next item) and add the policy after.
3. **Or an API key**: user menu > API Keys > Create, scope "Push", glob pattern `BartMachine`, an expiry. It is shown once.
   ([scoped keys](https://learn.microsoft.com/en-us/nuget/nuget-org/scoped-api-keys))
4. Optional: reserve the id prefix by mail to account@nuget.org. The criteria favour prefixes that identify their owner; a single package id
   hardly needs it. ([prefix reservation](https://learn.microsoft.com/en-us/nuget/nuget-org/id-prefix-reservation))

### Prebuilt binaries per platform

The package carries the engine under `runtimes/<rid>/native/`, the layout .NET reads by itself
([native files](https://learn.microsoft.com/en-us/nuget/create-packages/native-files-in-net-packages)). `dotnet pack -p:AllPlatforms=true`
refuses to pack unless these are in `csharp/runtimes/`:

```
linux-x64/native/libbart.so   linux-arm64/native/libbart.so   osx-arm64/native/libbart.dylib   osx-x64/native/libbart.dylib   win-x64/native/bart.dll
```

`csharp/build_native.sh` makes the one for the machine it runs on; build the five on GitHub Actions runners and collect them before packing.
The same cautions as for every language apply (old glibc on Linux, OpenMP on macOS and Windows); only `linux-x64` was built and tested here.
nuget.org's size limit is about 250 MB; one library is about 1.4 MB.

### The release

```sh
cd csharp
dotnet test
dotnet pack src/BartMachine -c Release -p:AllPlatforms=true     # artifacts/BartMachine.0.1.0.nupkg and .snupkg (symbols)
unzip -l artifacts/BartMachine.0.1.0.nupkg                      # look: lib/net8.0/, runtimes/*/native/, README.md, LICENSE
dotnet nuget push artifacts/BartMachine.0.1.0.nupkg --api-key <KEY> --source https://api.nuget.org/v3/index.json
```

The `.snupkg` beside it is pushed along. With trusted publishing, in the workflow:

```yaml
permissions:
  id-token: write
steps:
  - uses: NuGet/login@v1
    id: login
    with:
      user: ${{ secrets.NUGET_USER }}
  - run: dotnet nuget push artifacts/*.nupkg --api-key ${{ steps.login.outputs.NUGET_API_KEY }} --source https://api.nuget.org/v3/index.json
```

Validation and indexing usually take under 15 minutes; until then the version is under "Unlisted Packages".
([publish](https://learn.microsoft.com/en-us/nuget/nuget-org/publish-a-package))

### A dry run and a test registry

- A dry run without any registry: pack, then use the package from a folder:
  `dotnet nuget add source $PWD/artifacts --name local`, and in an empty console project `dotnet add package BartMachine --version 0.1.0` and run
  a fit. This checks what `dotnet test` cannot: that the native library is found from the package. I did this check here in part (see
  `csharp/TESTED.md`).
- A test registry: <https://int.nugettest.org> is nuget.org's integration environment ("Data may not be preserved"); it needs its own account.
  Its push URL is not in the documentation I read (not checked).

### What reviewers check

Nobody reviews by hand. nuget.org scans for viruses and validates the package (and the signature of the repository). What users see on the
package's page comes from the project file, all present: the README (`PackageReadmeFile`), the license expression `MIT`, the project and
repository URLs, tags. An icon (`PackageIcon`, PNG 128x128) is missing: optional.
([best practices](https://learn.microsoft.com/en-us/nuget/create-packages/package-authoring-best-practices))

### Announcing

- The README of the repository and `CHANGELOG.md`; a GitHub release with the tag `csharp-v0.1.0`.
- Where .NET people who do statistics and ML look: r/dotnet and r/csharp, the .NET channel of the "awesome" lists (`awesome-dotnet` takes pull
  requests), the ML.NET community discussions, and the bartMachine site. (My suggestion; no official place exists.)

### Later releases, and a bad one

- Raise `<Version>` in `src/BartMachine/BartMachine.csproj`, add to `CHANGELOG.md`, pack, push. A version number can never be used twice.
- **A version cannot be deleted** by its owner. **Unlist** it (Manage package > Listing > uncheck "List in search results"): it disappears from
  search, and projects that pin it still restore. **Deprecate** it (Manage package > Deprecation) with the reason "has critical bugs" and the
  fixed version as the alternative: clients then warn.
  ([deleting](https://learn.microsoft.com/en-us/nuget/nuget-org/policies/deleting-packages),
  [deprecating](https://learn.microsoft.com/en-us/nuget/nuget-org/deprecate-packages))

## Releasing the Rust crates (`bartmachine-sys`, `bartmachine`) to crates.io

The crates are in `rust/` (a Cargo workspace). `bartmachine-sys` holds the C++ engine and compiles it on the user's machine with the `cc` crate,
so there are **no prebuilt binaries to make**: users need a C++17 compiler. docs.rs builds the documentation by itself after a publish.

Checked on 2026-12-18: both names are free (`https://index.crates.io/ba/rt/bartmachine` and `.../bartmachine-sys` answer 404). The crate `bart` exists
and is something else. Names are first-come, first-served and cannot be reused, so nothing reserves them until the first publish.

### Once

1. Log in at <https://crates.io> with GitHub (kapelner) and confirm the e-mail address under Account Settings; without it publishing is refused.
2. Create a token at <https://crates.io/settings/tokens> with the scopes `publish-new` and `publish-update`, and run `cargo login` (it is stored in
   `~/.cargo/credentials.toml`). Revoke it after trusted publishing works.
3. Trusted publishing (no token in CI) can be set up only **after** the first release, which must be made by hand: on crates.io, crate → Settings →
   Trusted Publishing → add the GitHub repository `kapelner/bartMachine` and the workflow file. The workflow gets a short-lived token with
   `rust-lang/crates-io-auth-action` and needs `permissions: id-token: write`. It must be configured for each of the two crates.
   (Source: <https://blog.rust-lang.org/2025/07/11/crates-io-development-update-2025-07> and RFC 3691; I could not read
   <https://crates.io/docs/trusted-publishing> itself, which needs JavaScript: check the workflow snippet there.)

### Every release

```sh
python3 bindings/vendor.py rust/bartmachine-sys/engine      # the engine's sources: git-ignored, but in the crate through `include`
cd rust
# versions: [workspace.package] version in Cargo.toml, and the version of the dependency bartmachine-sys in bartmachine/Cargo.toml
cargo test --all-features                                   # the reference models, exactly
cargo doc --all-features --no-deps                          # what docs.rs will show
cargo package --list -p bartmachine-sys --allow-dirty       # the files; engine/ must be there (about 500 files)
cargo publish --dry-run -p bartmachine-sys --allow-dirty    # packs, unpacks and compiles the packed crate
cargo publish -p bartmachine-sys --allow-dirty
cargo publish --dry-run -p bartmachine                      # works only when bartmachine-sys of that version is on crates.io
cargo publish -p bartmachine
git tag rust-v0.1.0 && git push origin rust-v0.1.0
```

- `--allow-dirty` is needed for `bartmachine-sys` only, because `engine/` is not committed. Run it in a clean checkout so nothing else differs.
  (Verified here: see "Checked on this machine" below.)
- `cargo publish --workspace` (Cargo 1.90 and later; present in the Cargo 1.93 used here) publishes both in the right order in one command; the two
  steps above show the order explicitly.
- The `.crate` file may be 10 MB at most (<https://doc.rust-lang.org/cargo/reference/publishing.html>). `bartmachine-sys` is about 1 MB packed.
- `license = "MIT AND MPL-2.0 AND BSL-1.0"` of `bartmachine-sys` names the vendored headers of Eigen and Boost too (`engine/LICENSES`).
- The tests of `bartmachine` need `bindings/reference`, which is not in the crate, so `/tests` is left out of the package. `cargo publish` verifies
  by building, not by testing, so that is fine.

### What is checked, and by whom

Nobody reviews a crate. crates.io checks the metadata (`description`, `license`, the verified e-mail). Afterwards look at
<https://docs.rs/crate/bartmachine/latest/builds>: docs.rs builds without network, and `build.rs` skips the C++ compile when `DOCS_RS` is set, so only
rustdoc runs. `[package.metadata.docs.rs] all-features = true` shows the `ndarray` and `image` items.

### Announcing

- "This Week in Rust": a pull request to <https://github.com/rust-lang/this-week-in-rust> (section "Project/Tooling Updates"), or a post they pick up.
- <https://users.rust-lang.org> category "announcements"; r/rust; the Rust ML community: <https://www.arewelearningyet.com> (a pull request to
  `anowell/are-we-learning-yet` adds the crate to "Decision Trees"/"Bayesian").
- Categories and keywords in `Cargo.toml` are what crates.io and lib.rs search by.

### Later releases, and withdrawing one

- A published version can never be changed or deleted. Fix forward with a new version.
- `cargo yank --version 0.1.1 bartmachine` hides a broken version from new resolutions; projects with a `Cargo.lock` keep working;
  `cargo yank --version 0.1.1 --undo bartmachine` reverses it. A yank removes no code: a leaked secret must be revoked, not yanked.
- Version rules: before 1.0, a change that breaks users raises the minor number (0.1 → 0.2), anything else the patch number. A new engine
  version that changes seeded results is a minor release of both crates. `bartmachine` pins `bartmachine-sys` by `version = "0.1.0"` (caret), so a
  breaking `-sys` release needs a new `bartmachine` too. `links = "bart"` allows one version of `bartmachine-sys` per program.
- Add `cargo owner --add <github-handle>` for a second maintainer (crates.io recommends at least two).

### Checked on this machine / not checked

See `rust/TESTED.md`. Not done anywhere: an actual publish; macOS, Windows and MSVC builds; the trusted-publishing workflow.

## Releasing the Go module `github.com/kapelner/bartMachine/go`

There is no registry to upload to and no account: a release is a **git tag** that the Go module proxy can fetch. Nothing reviews it.

### The one thing that is unusual: the engine's sources must be in the tagged commit

`go get` downloads files and runs no script, and cgo compiles only the C/C++ files in the package directory. So a release commit must contain what
`go/vendor_engine.py` makes and what ordinary branches ignore (`go/.gitignore`): `go/internal/engine/` (about 570 files, 6 MB: the engine, Eigen's and
Boost's headers, and a `stub.go` per directory so that `go mod vendor` of a user copies them), `go/zengine*.cpp` and `go/zengine.go`.
These commits live on a branch of their own, never merged back.

The alternative, a library found with pkg-config, was rejected as the default: no distribution packages `libbart`, so every user would have to build
it first. It remains possible with the build tag `bart_system` (see `go/README.md`).

### Every release

```sh
V=0.1.0
git worktree add ../bartMachine-go-release -b go-release-v$V <commit of the default branch to release>
cd ../bartMachine-go-release
python3 go/vendor_engine.py                     # needs what bindings/vendor.py needs (R's RcppEigen, BH, dqrng, or BART_INCLUDE_DIRS)
git add -f go/internal/engine go/zengine.go go/zengine_*.cpp       # -f: they are git-ignored
# nothing may be missing: the repository's .gitignore has patterns such as log* and *.o
test "$(git ls-files go/internal/engine | wc -l)" = "$(find go/internal/engine -type f | wc -l)" && echo complete
(cd go && go vet . && go test .)                # the reference tests are skipped outside the repository, here they run
git commit -m "go: the engine's sources for go/v$V"
git tag go/v$V                                  # a module in a subdirectory needs its directory as a prefix of the tag
git push origin go-release-v$V go/v$V
cd - && git worktree remove ../bartMachine-go-release

# make the proxy and pkg.go.dev know it, and check it from the outside
GOPROXY=https://proxy.golang.org go list -m github.com/kapelner/bartMachine/go@v$V
```

- The tag prefix is required: "each tag name must be prefixed with the module subdirectory, followed by a slash" (<https://go.dev/ref/mod#vcs-version>).
- The tag need not be on the default branch, but keep the branch `go-release-v…`: a commit that only a tag points to is fine for Go, and the branch
  keeps it from looking orphaned on GitHub.
- The module zip holds only `go/`; directories named `vendor` and directories with their own `go.mod` are left out; limit 500 MiB. `go/LICENSE`
  must exist in the tagged commit (it does), or Go copies the repository's `LICENSE`; pkg.go.dev shows documentation only for a license it
  recognizes (MIT is).
- The import path has a capital M (`bartMachine`): that is allowed (only the host must be lowercase) and is stored as `bart!machine` by proxies.
  Users must type it exactly as in `go.mod`.
- `go.mod` says `go 1.24` (needed for `runtime.AddCleanup`); the Go team supports the two latest releases.
- pkg.go.dev picks the version up after the `go list` above, or use "Request" on <https://pkg.go.dev/github.com/kapelner/bartMachine/go>
  (<https://pkg.go.dev/about#adding-a-package>).

### Versions, and withdrawing one

- **A tag is for ever**: the proxy and the checksum database keep what they saw first. Never move or delete a pushed tag; a changed tag gives
  users a checksum error. Test the release commit before tagging.
- v0: anything may change between minor versions. From v2 on the module path would need a `/v2` suffix, and the tags `go/v2.x.y`.
- A bad version is **retracted**, not deleted: add to `go/go.mod`

  ```
  retract v0.1.1 // predictions wrong for factors with missing values
  ```

  and release a higher version (v0.1.2) with it; a version may retract itself. `go get` then skips it and `go list -m -u` warns
  (<https://go.dev/ref/mod#go-mod-file-retract>). If no new version can be published, pkg.go.dev can hide a page on request.

### Announcing

- <https://pkg.go.dev> is where Go users look; a good `doc.go` and examples are the announcement.
- golang-nuts (<https://groups.google.com/g/golang-nuts>), r/golang, the Gophers Slack channel `#data-science`; a pull request to
  <https://github.com/avelino/awesome-go> (section "Machine Learning") — its rules ask for tests, documentation and some history, read CONTRIBUTING.md
  there first. Golang Weekly takes submissions by e-mail.

### Checked / not checked

Checked here: `go vet`, the tests, and that a second module can use this one through `go mod vendor` (`go/TESTED.md`). Not done: pushing a tag, the
proxy, pkg.go.dev, macOS and Windows builds.

## Releasing the PHP package (`php/`) to Packagist

Package name: `kapelner/bartmachine`, version 0.1.0. Checked on 2026-12-18 against the documentation of Packagist, Composer and PHP (links
below). "Not checked" marks what I could not verify.

### Is the name free?

`https://repo.packagist.org/p2/kapelner/bartmachine.json` answered 404 and `https://packagist.org/packages/list.json?vendor=kapelner` an
empty list on 2026-12-18: neither the package nor the vendor `kapelner` exists. A vendor name is protected once a package is published under
it: the first package takes it.

### The package must be at the root of a repository

Packagist reads `composer.json` "at the top of your package's git repository" ([about](https://packagist.org/about)), and nothing in its
documentation lets it read a subfolder. `php/` is a subfolder of bartMachine's repository, so it needs **a repository of its own**, split
from this one, for example `kapelner/bartmachine-php`:

```sh
git subtree split --prefix=php -b php-split          # a history of php/ alone, with its files at the root
git push git@github.com:kapelner/bartmachine-php.git php-split:main
```

Run the same two commands for every release (a split of the same commits gives the same history, so it is a fast-forward), or let a workflow
do it on every push that touches `php/`. Issues and pull requests stay in the main repository: say so in the split repository's description
and turn its issues off.

### Prebuilt binaries: the hard part for PHP

Packagist stores no files; Composer downloads the tag's archive from GitHub, and **Composer does not run the scripts of a dependency**
([scripts](https://getcomposer.org/doc/articles/scripts.md)), so nothing can be compiled or downloaded at `composer require`. Three ways, in
my order of preference:

1. **Commit the libraries into the split repository's tags.** The release workflow builds the engine on five runners and commits
   `lib/linux-x86_64/libbart.so`, `lib/linux-aarch64/libbart.so`, `lib/darwin-aarch64/libbart.dylib`, `lib/darwin-x86_64/libbart.dylib`,
   `lib/windows-x86_64/bart.dll` (about 1.4 MB each) and the engine's sources `engine/` to the split branch before tagging. `php/.gitignore`
   ignores `lib/` and `engine/` in the main repository; the split repository needs a `.gitignore` without those two lines. Then
   `composer require` is enough.
2. **Sources only**: commit `engine/` (made by `python3 bindings/vendor.py`) and tell users to run `vendor/bin/bartmachine-build`, which needs
   CMake and a compiler on the server.
3. A system package (`libbart`), found on the library path. Nobody ships one yet.

Only way 2's script on Linux x86-64 and an explicit `BARTMACHINE_LIBRARY` were exercised here. PHP has PIE for installing *extensions* with
prebuilt binaries, but its package types (`php-ext`) are for extensions written in C, which this is not.

### One-time setup

1. An account at <https://packagist.org>, logged in through GitHub, so that Packagist can install its hook.
2. Submit: <https://packagist.org/packages/submit>, with `https://github.com/kapelner/bartmachine-php`. Packagist crawls it at once.
3. Check that the GitHub hook is there (the package's page says "This package is auto-updated"); otherwise it is crawled once a week. By hand
   the hook's payload URL is `https://packagist.org/api/github?username=<PACKAGIST USER>` with the API token from your profile as the secret.

No tokens are needed to release after that: there is no upload. A release is a tag.

### The release

```sh
cd php
composer validate --strict                  # checks composer.json
BARTMACHINE_LIBRARY=... vendor/bin/phpunit
git subtree split --prefix=php -b php-split
git push git@github.com:kapelner/bartmachine-php.git php-split:main
# in the split repository (after the workflow committed lib/ and engine/):
git tag 0.1.0 && git push origin 0.1.0
```

`composer.json` has no `version` on purpose: Packagist takes versions from tags (`0.1.0` or `v0.1.0`). `.gitattributes` keeps the tests and
docs out of the archive that Composer downloads (`export-ignore`); check with `git archive 0.1.0 --format zip -o check.zip`.

### A dry run and a test registry

Packagist has no test instance. The dry run is Composer itself, from the split repository before it is submitted, in an empty folder:

```json
{"repositories": [{"type": "vcs", "url": "https://github.com/kapelner/bartmachine-php"}], "require": {"kapelner/bartmachine": "dev-main"}}
```

`composer install`, then run a fit. This is exactly what users will get. (Not run here: the split repository does not exist.)

### What reviewers check

Nobody reviews. Packagist requires a valid `composer.json` with a lowercase `vendor/name` and a description, both present, and refuses
names that look like spam. What people judge on the page: the README, the license (`MIT`), `require` (`php >=8.1`, `ext-ffi`), and whether it
installs. Say plainly on top of the README that FFI must be enabled and that web servers need preloading, or the first issue will be that.

### Announcing

- The README and `CHANGELOG.md`; a GitHub release in the split repository.
- Where PHP people look: r/PHP, the weekly newsletters (PHP Weekly, "PHP Annotated" of JetBrains take suggestions), `awesome-php` (a pull
  request under "Machine Learning"), and Rubix ML's community, the nearest neighbour. (My suggestion; no official place exists.)

### Later releases, and a bad one

- A new tag in the split repository is a new version; Packagist sees it through the hook.
- A bad one: **delete the tag** (`git push --delete origin 0.1.0`) if nobody can have installed it yet, and Packagist drops the version on its
  next crawl; a version that people have in their `composer.lock` should stay, and get a fixed successor instead. Never move a tag: Composer's
  caches and lock files hold the old commit. To withdraw the whole package, mark it abandoned on its Packagist page (optionally naming a
  replacement); Packagist's rules on deleting a package with installs are not on the pages I read (not checked).

## Releasing the Stata commands `bartmachine`

Notes for the maintainer. Package: `stata/` in kapelner/bartMachine: `bartmachine.ado` and postestimation commands, `.sthlp` help files,
`stata.toc` and `bartmachine.pkg`. The commands call the Python package `bartmachine` through Stata's Python integration (Stata 16 or later).

There is no Stata licence on the project's side, so nobody has run these commands in Stata. The release therefore has two parts:

- **Part 1, now:** a beta, version `0.1.0-beta`, installed with `net install` from GitHub, announced on Statalist as untested with a call for
  testers.
- **Part 2, later:** after one run of the example do-file in Stata and the fixes that follow, the submission to SSC, and then a Stata Journal
  article.

Everything below was checked against the linked pages on 2026-12-18 unless a sentence is marked "(not checked)" or
"(could not verify: ...)". No Stata command below was run.

The Python package must be on PyPI first (see "Releasing the Python package" above): every Stata user needs `pip install bartmachine`.

---

### Part 1. The beta release from GitHub

#### 1. Accounts and one-time setup

- **GitHub:** nothing new. The repository is public, and `net install` reads the files over HTTPS without an account.
- **Statalist** (https://www.statalist.org): register on the forum to announce. Its FAQ (https://www.statalist.org/forums/help) asks members to
  register with their full real name (could not verify: the page refused automated requests with HTTP 403 on 2026-12-18; an archived post of
  2013 says the same).
- No registry is involved in the beta, so there is no two-factor authentication and there are no owner settings beyond those of the GitHub
  repository.

#### 2. Is the name free?

`net install` from GitHub has no name registry, but choose the name as if for SSC now, because renaming a command later breaks users' do-files.
SSC's rules: file names in the archive must be unique, command names must be lower case and must not be common English words
([SSC submission page](http://repec.org/bocode/s/sscsubmit.html)). `bartmachine` meets them.

Checked on 2026-12-18 (2026-12-17 23:06 UTC): the SSC archive had no file of that name (a known package answered 200, so the check works):

```sh
curl -s -o /dev/null -w "%{http_code}\n" http://fmwww.bc.edu/repec/bocode/b/bartmachine.ado     # 404
curl -s -o /dev/null -w "%{http_code}\n" http://fmwww.bc.edu/repec/bocode/b/bartmachine.pkg     # 404
curl -s -o /dev/null -w "%{http_code}\n" http://fmwww.bc.edu/repec/bocode/p/psmatch2.ado        # 200
```

Repeat the `curl` lines for every file you ship (`bartmachine_p.ado` and so on, under the folder of its first letter): each file name must be
free, not only the package name. The check in Stata that the SSC page prescribes is in Part 2; ask the first tester to run it.

#### 3. Prebuilt binaries

None in the Stata package. It consists of text files (`.ado`, `.sthlp`, perhaps `.py`); the compiled code is the Python wheel, released as
described in "Releasing the Python package". OpenMP, including the macOS question (the wheel must contain `libomp`, or the engine runs on one thread), is settled
there and nowhere else.

What the Stata side must handle instead:

- Python integration exists since Stata 16 ([Stata 16: Python integration](https://www.stata.com/stata16/python-integration/)): Python code
  can be embedded in ado-files and called with `python:`, and the `sfi` module passes data both ways. Start every program with `version 16`.
- The user needs a Python that Stata can find, with the package installed in it. The commands, with their syntax as given by
  [help python](https://www.stata.com/help.cgi?python):

  ```stata
  python query                                      // the Python Stata uses now; stores r(execpath), r(version)
  python search                                     // the Python installations Stata can find
  python set exec "/path/to/python", permanently    // syntax: python set exec pyexecutable [, permanently]
  python which bartmachine                          // syntax: python which modulename
  ```

  `permanently` makes Stata remember the setting. `set python_exec` is a synonym for `python set exec`. `python set exec` issues an error if
  the executable is below Stata's minimum Python version; the help page does not state that version (could not verify). The wheels need
  Python 3.11 or later (`requires-python` in `python/pyproject.toml`).
- `bartmachine.ado` should run `python which bartmachine` first and stop with a message that names the pip command, and should check the
  version of the Python package it finds: the two are installed separately and will drift apart.

#### 4. Trusted publishing or tokens

Neither exists. `net install` reads whatever is at the URL, so the only setting is which URL users are told to install from: a tag, so that
the beta is a fixed set of files (section 5).

#### 5. The beta release, step by step

1. Write the version into every file: first line of each ado-file (`*! version 0.1.0-beta  18dec2026`; a convention that `which` shows:
   not checked), each help file, and the two files below.
2. `stata/stata.toc` ([help usersite](https://www.stata.com/help.cgi?usersite): `v` version line, first `d` line the title, further `d` lines
   text, `p pkgname description` one line per package):

   ```text
   v 3
   d bartMachine: Bayesian additive regression trees for Stata (0.1.0-beta)
   d Beta. Not yet run in Stata by its authors. Reports: https://github.com/kapelner/bartMachine/issues
   p bartmachine Bayesian additive regression trees (BART), through Python. Version 0.1.0-beta
   ```

   `stata/bartmachine.pkg` (one `f` line per file; files with an installable suffix such as `.ado`, `.sthlp`, `.py` go to the ado path, other
   files such as an example `.do` or `.dta` are ancillary and are fetched with `net get`):

   ```text
   v 3
   d bartmachine. Bayesian additive regression trees (BART). Version 0.1.0-beta
   d Beta: not yet run in Stata by its authors. Reports: https://github.com/kapelner/bartMachine/issues
   d Requires Stata 16 or later and the Python package bartmachine (pip install bartmachine)
   d Distribution-Date: 20261218
   f bartmachine.ado
   f bartmachine.sthlp
   f bartmachine_p.ado
   f bartmachine_example.do
   ```

   `d Distribution-Date: yyyymmdd` is what `ado update` compares to decide whether a user's copy is out of date
   ([help ado update](https://www.stata.com/help.cgi?ado+update)). Change it at every release.
3. Check without Stata what can be checked: every file named on an `f` line exists, and nothing in the folder is left out by mistake.

   ```sh
   cd stata
   for f in $(awk '$1 == "f" || $1 == "F" {print $2}' bartmachine.pkg); do [ -f "$f" ] || echo "missing: $f"; done
   ls
   ```
4. Commit, tag, push. The prefix `stata-` keeps the tag apart from the R package's `v...` tags.

   ```sh
   git status --short            # must print nothing
   git tag -a stata-v0.1.0-beta -m "bartmachine 0.1.0-beta for Stata, not yet run in Stata"
   git push origin stata-v0.1.0-beta
   ```
5. Check that the raw URLs of `stata.toc`, `bartmachine.pkg` and every file the `.pkg` lists answer 200 at that tag:

   ```sh
   base=https://raw.githubusercontent.com/kapelner/bartMachine/stata-v0.1.0-beta/stata
   for f in stata.toc bartmachine.pkg $(awk '$1 == "f" || $1 == "F" {print $2}' bartmachine.pkg); do
     curl -s -o /dev/null -w "%{http_code} $f\n" "$base/$f"
   done
   ```

   Every line must start with 200. A 404 means the file was not committed, or the name differs in upper or lower case.
6. The commands users get. In Stata:

   ```stata
   net install bartmachine, from("https://raw.githubusercontent.com/kapelner/bartMachine/stata-v0.1.0-beta/stata/") replace
   net get bartmachine, from("https://raw.githubusercontent.com/kapelner/bartMachine/stata-v0.1.0-beta/stata/")
   python query
   ```

   in a terminal, with the executable that `python query` printed:

   ```sh
   /path/to/python -m pip install bartmachine
   ```

   and, only if Stata finds another Python than the one with the package:

   ```stata
   python set exec "/path/to/python", permanently
   python which bartmachine
   ```

   `net install pkgname [, all replace force from(directory_or_url)]` and `net get` are from
   [help net](https://www.stata.com/help.cgi?net). `net` needs only a URL under which `stata.toc` and the files are served; that
   raw.githubusercontent.com works for this is common practice and not a statement of Stata's documentation (not checked: no Stata to try it).
   The pip line is the ordinary way to install into a given Python and is not on Stata's help page.

#### 6. Dry run

There is nothing to rehearse against except the URLs themselves:

- Step 5 on a branch before tagging: replace the tag in `base=` by the branch name.
- `net describe bartmachine, from(URL)` shows the title, the description and which files are installed and which are ancillary, without
  installing. Ask the first tester for its output.
- `net install bartmachine, from("/full/path/to/bartMachine/stata") replace` installs from a local folder; `from()` accepts a directory.
  This is the test to run as soon as anybody with Stata helps.

#### 7. Review

Nobody reviews a `net install` from GitHub, and in this beta not even the authors have run it. That is the reason for the wording in the
`.toc` and `.pkg` files and in the announcement. The reviews that exist are in Part 2.

#### 8. Announcing the beta

1. **Statalist**, forum "General": one post, as a beta that has not been run in Stata, asking for testers. It should contain:
   - what the commands do, in two sentences, and that they need Stata 16 or later and the Python package;
   - the statement "this beta has not yet been run in Stata by its authors";
   - the install commands of step 6, in CODE delimiters;
   - what a tester is asked to do: install, run `bartmachine_example.do`, and report the log, the Stata version and edition, the operating
     system and the output of `python query`;
   - where reports go: https://github.com/kapelner/bartMachine/issues.

   Statalist's FAQ could not be read (HTTP 403, see section 1), so whether it has a rule on announcing untested software: could not verify. A
   search result quotes the FAQ (revised 11 April 2025) as asking posters to say where community-contributed commands come from; the post
   does that by giving the GitHub URL.
2. The repository's README: the same commands and the same statement.
3. Not yet: SSC (and with it `ssc new`), the Stata Journal.

#### 9. Later beta versions and withdrawing a bad one

- A new beta: new version (`0.1.0-beta.2` or `0.1.1-beta`), a new `Distribution-Date`, a new tag, the checks of step 5, and a reply in the
  Statalist thread with the new install line.
- Users update by repeating `net install ..., replace` with the new tag in the URL. `ado update bartmachine, update` looks at the URL the
  package was installed from; with a tag in that URL it finds the same files again, so it will report nothing new (not checked).
- Withdrawing a bad beta: do not move or delete a tag that was announced, because the announced install line would silently change or break.
  Publish the fix under a new tag and say in the thread and in the README that the old tag must not be used. Copies already installed stay on
  users' machines until they reinstall.
- If the Python package yanks a version (see "Releasing the Python package" above), Stata users meet that through pip; the version check in `bartmachine.ado`
  (section 3) is what tells them.

---

### Part 2. Before SSC

Do these in order. None of it has a date.

#### A. One run in Stata 16 or later, and the fixes

Somebody with Stata (a tester from Statalist, a colleague, or a short-term licence) runs, in the oldest Stata claimed (16) and if possible the
newest:

```stata
net install bartmachine, from("/full/path/to/bartMachine/stata") replace
net get bartmachine, from("/full/path/to/bartMachine/stata")
set varabbrev off
which bartmachine
help bartmachine
do bartmachine_example.do
```

and the name check that the [SSC submission page](http://repec.org/bocode/s/sscsubmit.html) prescribes; each command must fail or find only
your own file:

```stata
which bartmachine
which bartmachine.class
ssc type bartmachine.ado
```

`set varabbrev off` is there because SSC requires that programs work with variable abbreviation off. Fix what the run shows, release the fixes
as further betas (Part 1), and repeat until the example runs clean on Windows, macOS and Linux. Then drop "beta": version `0.1.0`.

#### B. The e-mail to SSC's maintainer

SSC (Statistical Software Components, the "Boston College archive", maintained by Christopher F. Baum) has no account and no upload form:
submission is by e-mail, to the address at the top of the [SSC submission page](http://repec.org/bocode/s/sscsubmit.html) (revision of
2 May 2022). From that page:

1. Requirements: unique lower-case file names that are not reserved words; a `version` statement in every ado-file naming the lowest Stata
   version it runs on; help files as `.sthlp`; the test with `set varabbrev off`.
2. Make a zip with the ado-files, the help files and the example do-file or dataset. Leave out `stata.toc` and the `.pkg` file: "It is not
   necessary nor desirable to generate a Stata-format package (.pkg) file", SSC generates its own.

   ```sh
   cd stata && zip ../bartmachine-stata-0.1.0.zip *.ado *.sthlp *.do && unzip -l ../bartmachine-stata-0.1.0.zip
   ```
3. The e-mail says that the materials are **new** (later: **revised**), and gives the package name `bartmachine`, the title line and a
   description of its functionality (the abstract shown by `ssc describe` and in web listings). Add the authors with affiliations and keywords
   (not asked for on the page, but shown in SSC listings: not checked). The page asks you to name other SSC packages yours depends on; a
   dependency on a Python package is not foreseen there, so state it plainly: Stata 16 or later and `pip install bartmachine`.
4. Review: a person receives the files, but "there is no review of packages' functionality required for their inclusion"; materials "are
   warranted by their authors". If problems reported on Statalist are not fixed, the package is removed.
5. When the maintainer writes that the archive was updated, the package is available "usually one day after". Check with
   `ssc describe bartmachine`, `ssc install bartmachine` and `ssc new` ([help ssc](https://www.stata.com/help.cgi?ssc)). `ssc new` and
   http://repec.org/docs/ssc.php list new and revised packages, which is SSC's "what's new"; the package also gets a page on IDEAS
   ([series page](https://ideas.repec.org/s/boc/bocode.html)).
6. Then announce on Statalist: "it is customary to announce its availability to the user community via Statalist". Give the
   `ssc install bartmachine` line and thank the maintainer (the thanks are custom: not checked).
7. Later versions and withdrawal: SSC changes only when you send the maintainer a new zip marked as revised; a fixed version replaces a bad
   one the same way, and "authors may request that their packages be removed from the archive". Users update with `ado update, update` or
   `ssc install bartmachine, replace`. GitHub will be ahead of SSC between revisions: say in the README which one is current.

#### C. The Stata Journal

From the [submission guidelines](https://www.stata-journal.com/submissions/) and the [FAQ](https://www.stata-journal.com/faq/):

- Submission is a zip file by e-mail to the address on the guidelines page, acknowledged within a week. A PDF or Word document is enough at
  first; for LaTeX the journal has its own document class (page "Getting started with the Stata Journal", linked there). Regular articles
  should be under 40 pages. The letter must declare that you have read Sage's AI policy.
- Software comes with the paper: ado-files (one command per file), a help file per command, a do-file that reproduces the examples, the
  datasets, a log file and a `readme.txt`. Stata Press reruns the code in the latest Stata, so this needs a working Stata on your side.
- Review: a preliminary check by the editors, then anonymized review, which "generally takes 3–6 months". The journal does not publish code
  "without sufficient discussion", nor statistics papers without Stata content.
- Before publication the corresponding author signs the Stata Journal Contributor Assignment Agreement. The FAQ says the copyright of the
  supporting files (programs, help files, datasets) belongs to StataCorp and that they may be copied with credit to author and journal. The
  commands are MIT-licensed on GitHub: ask the editors how the two fit before submitting (could not verify: neither page addresses software
  that is already public under an open license or already on SSC).
- Published software is installed with `net install` from the journal's site under a name such as `st0001`, and `search` points users to it.

## Releasing the Erlang application `bartmachine` to Hex

The application is in `erlang/`. It is a NIF that is compiled on the user's machine (`c_src/Makefile`, run by a rebar3 hook), so there are **no
prebuilt binaries**: users need `make` and a C++17 compiler. Elixir users get it from the same package (`{:bartmachine, "~> 0.1"}`).

Checked on 2026-12-18: `https://hex.pm/api/packages/bartmachine` answers 404, so the name is free. Hex has no reservations; the first publish
takes it.

### Once

1. An account at <https://hex.pm/signup> (user name, e-mail, password); confirm the e-mail. Turn on two-factor authentication in the dashboard.
2. The plugins are in `rebar.config` already (`{project_plugins, [rebar3_ex_doc, rebar3_hex]}`); the Hex documentation puts `rebar3_hex` in
   `~/.config/rebar3/rebar.config` instead, which works as well.
3. `rebar3 hex user auth` asks for the user name and password and for a local password that protects the stored key.
4. For CI, a key instead: `rebar3 hex user key generate` (or the dashboard), given to the job as `HEX_API_KEY`. Hex's pages also describe
   "workload identity" for GitHub Actions; I did not read that page.

### Every release

```sh
python3 bindings/vendor.py erlang/c_src/engine      # the engine's sources: git-ignored, but in the package through `files` in the .app.src
cd erlang
# the version: {vsn, "0.1.0"} in src/bartmachine.app.src; a line in CHANGELOG.md
rm -rf c_src/obj priv _build                         # no objects in the package
rebar3 eunit                                         # the reference models, exactly
rebar3 ex_doc                                        # the documentation, as hexdocs.pm will show it: look at doc/index.html
rebar3 hex build                                     # makes the package without publishing: check the list of files and the size
rebar3 hex publish                                   # shows the files and the metadata, asks, then publishes the package and its documentation
git tag erlang-v0.1.0 && git push origin erlang-v0.1.0
```

- `rebar3 hex build` is the dry run: it writes the tarball that `publish` would upload (I could not run it: the plugin could not be fetched through
  this machine's proxy). `c_src/engine` must be in its list (about 500 files), `c_src/obj` and `priv` must not.
- The metadata that Hex requires are in `src/bartmachine.app.src`: `description`, `licenses` (SPDX: `MIT`), `links`, `files`.
  (<https://hex.pm/docs/rebar3-publish>)
- Dependencies must be Hex packages; there are none.
- The documentation goes to <https://hexdocs.pm/bartmachine> with the publish (`{hex, [{doc, ex_doc}]}`); `rebar3 hex docs` publishes it alone.
- Afterwards try it from a new project: `rebar3 new lib try && cd try`, `{deps, [bartmachine]}.`, `rebar3 shell`; and from Elixir: `mix new try`,
  `{:bartmachine, "~> 0.1"}`, `iex -S mix` (Mix builds rebar3 dependencies with its own rebar3; the hook needs `make` on the PATH).

### What is checked, and by whom

Nobody reviews a package. Hex checks the metadata and that the version is new.

### Later releases, and withdrawing one

- Versions are SemVer; before 1.0, Elixir's `~> 0.1` allows 0.1.x only, so a breaking change raises the minor number.
- A published version can be **replaced or reverted only for 60 minutes** after publishing, or for 24 hours after the package's very first
  release: `rebar3 hex publish --replace`, `rebar3 hex publish --revert 0.1.1` (reverting the only version deletes the package).
  (<https://hex.pm/docs/faq>)
- After that the repository is immutable. A bad version is **retired**: `rebar3 hex retire bartmachine 0.1.1 invalid --message "predictions wrong
  for ..."` (reasons: `renamed`, `deprecated`, `security`, `invalid`, `other`); it stays downloadable, users get a warning, and the web page marks
  it. `rebar3 hex retire bartmachine 0.1.1 --unretire` undoes it. (The command's exact arguments are from the rebar3_hex documentation as I remember
  it; check `rebar3 help hex retire`.)
- A second owner: `rebar3 hex owner add bartmachine other@example.com`.

### Announcing

- Erlang Forums, <https://erlangforums.com>, category "Libraries / Announcements".
- Elixir Forum, <https://elixirforum.com>, category "Libraries" (tag `machine-learning`), with the Elixir snippet of the guide; the Elixir ML
  community (Nx, Scholar, Explorer) reads it. A mention of how to pass an Explorer data frame (`Explorer.DataFrame.to_columns/1` gives the map
  of lists that `fit` takes) helps there.
- Erlang's Slack/Discord `#announcements`; <https://github.com/h4cc/awesome-elixir> (section "Machine Learning") and
  <https://github.com/drobakowski/awesome-erlang> take pull requests.

### Checked / not checked

Checked here: `rebar3 eunit` on Erlang/OTP 27 (`erlang/TESTED.md`). Not done: `rebar3 hex build` and `publish`, `rebar3 ex_doc`, any use from
Elixir or Mix, macOS, the BSDs, Windows (the Makefile has no Windows part).

## Releasing the Swift package (`swift/`)

Package `BartMachine`, version 0.1.0. Checked on 2026-12-18 against the pages linked below. "Not checked" marks what I could not verify.

### There is no central upload

The Swift Package Manager takes packages from git repositories by URL; a version is a tag. A registry protocol exists (SE-0292), but I found
no public registry run by Apple or swift.org to upload to (no official statement either way on the pages I could read). The **Swift Package
Index** (<https://swiftpackageindex.com>) is the catalogue people search: it lists repositories, builds them on Apple platforms and Linux, and
shows which Swift versions work.

### The package must be at the root of a repository

Both the package manager and the Index need `Package.swift` "in the root folder" of the repository
([add a package](https://swiftpackageindex.com/add-a-package)). `swift/` is a subfolder, so it needs **a repository of its own**, for example
`kapelner/bartMachine-swift` (the name the README uses):

```sh
git subtree split --prefix=swift -b swift-split
git push git@github.com:kapelner/bartMachine-swift.git swift-split:main
```

The alternative, a `Package.swift` at the root of bartMachine's repository that points into `swift/`, would make every user clone the whole
repository (R package, studies and all) and tie the Swift versions to the repository's tags. I advise against it.

### The engine's sources must be in the release

The package compiles the engine itself if `Sources/CBartEngine` holds its sources; that folder is git-ignored in the main repository. For a
release, the workflow runs `python3 bindings/vendor.py swift/Sources/CBartEngine` and commits the result **in the split repository** (whose
`.gitignore` must not ignore it) before tagging. Then users need nothing but Swift. Consequences to know:

- That build has no OpenMP (the package manager cannot ask for it without `unsafeFlags`, and a package with unsafe flags cannot be used by
  other packages), so it uses one thread. Results are the same.
- There are no prebuilt binaries to make. A binary target (`.xcframework`) would be the way to ship a threaded engine to Apple platforms; it
  is not done and not needed for a first release.
- The vendored sources carry Eigen (MPL 2.0) and Boost headers: keep `Sources/CBartEngine/LICENSES` and the package's `THIRD_PARTY`.

### One-time setup

Nothing but the repository. No account, token or signing.

### The release

```sh
cd swift
swift build && swift test                 # with the sources in Sources/CBartEngine, or -Xlinker -L<dir of libbart> without
swift package dump-package > /dev/null    # the Index requires that this gives valid JSON
# split and push as above, commit Sources/CBartEngine in the split repository, then there:
git tag 0.1.0 && git push origin 0.1.0
```

Tags must be semantic versions (`0.1.0`). Users then write `.package(url: "https://github.com/kapelner/bartMachine-swift.git", from: "0.1.0")`.

### Adding it to the Swift Package Index

Requirements ([add a package](https://swiftpackageindex.com/add-a-package),
[PackageList](https://github.com/SwiftPackageIndex/PackageList)): a public repository on GitHub, `Package.swift` in the root, Swift 5.0 or
later, at least one release tagged as a semantic version, valid output of `swift package dump-package`, compiles without errors, a URL with
`https` and `.git`, and the Swift code of conduct. Then open the "Add Package(s)" issue form:

<https://github.com/SwiftPackageIndex/PackageList/issues/new?template=add_package.yml&title=Add+BartMachine&list=https%3A%2F%2Fgithub.com%2Fkapelner%2FbartMachine-swift.git>

Open it in the browser yourself: the PackageList README asks that the issue is not created through the API or `gh`, because labels are lost.
A maintainer's bot checks the list and merges; the package shows up within hours (the time is my recollection, not checked).

To have the Index build and host the DocC documentation, add `.spi.yml` to the root of the split repository:

```yaml
version: 1
builder:
  configs:
    - documentation_targets: [BartMachine]
```

(The format is from the SPIManifest project; I did not read its "common use cases" page, so check it there before relying on this.)

### A dry run

There is no test index. The dry run is to use the split repository as a dependency before tagging:
`.package(url: "https://github.com/kapelner/bartMachine-swift.git", branch: "main")` in a new package, `swift build`, run a fit. Do it on a Mac
too: nothing of this package was built on an Apple platform here.

### What reviewers check

The Index's check is mechanical (the list above). After that its build matrix is the review everyone sees: a red column for iOS or for an
old Swift version costs trust. Expect to fix things there that Linux did not show, the `CoreGraphics` part first.

### Announcing

- The Swift Forums, category "Community Showcase" (<https://forums.swift.org/c/community-showcase/>), whose purpose is "to announce things
  that may be of broad interest to other Swift programmers".
- The README and `CHANGELOG.md`; a GitHub release in the split repository; the bartMachine site.

### Later releases, and a bad one

- A new tag is a new version; the Index finds it by itself.
- A bad one: delete the tag and the GitHub release if nobody can have resolved it yet. Otherwise leave it and tag a fixed version: `Package.resolved`
  files pin the commit, and a moved tag breaks them. Never move a tag.
- To leave the Index, use the "remove" issue form of PackageList.
