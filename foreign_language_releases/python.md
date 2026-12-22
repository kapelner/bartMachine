# Releasing the Python package `bartmachine` to PyPI

Part of [Releasing bartMachine for other languages](README.md), whose rules apply to every language.

## Start here

```sh
foreign_language_releases/ready_releases.sh --check python
```

It leaves the sdist `temp_install/python/out/bartmachine-X.Y.Z.tar.gz` (with the engine inside, checked) and a wheel
`temp_install/python/out/bartmachine-X.Y.Z-cpXY-cpXY-linux_x86_64.whl` for this machine's Python; `--check` runs `twine check --strict` on both
and imports the wheel in a fresh virtual environment. Neither file is uploaded: the wheel is `linux_x86_64`, not manylinux, and
`release-python.yml` builds the sdist and every wheel again from the tagged commit. Run it on the release commit (version set in
`python/pyproject.toml`, entry in `python/CHANGELOG.md`, committed, `git status --short` empty); every step below assumes it ran cleanly there.

## Release, step by step

1. First release only: create the PyPI and TestPyPI accounts, verify their e-mail addresses and turn on two-factor authentication ("Accounts
   and one-time setup" below).
2. First release only: in the repository settings on GitHub, create the environments `testpypi` and `pypi`, the second with a required reviewer.
3. First release only: add the pending trusted publisher on pypi.org and on test.pypi.org ("Trusted publishing or tokens" below).
4. First release only: check that the name is still free (the `curl` commands under "The name" below).
5. Build on CI without publishing, from the release branch, and wait for it to pass:

   ```sh
   gh workflow run release-python.yml --ref <release branch>          # testpypi left unticked: build only
   gh run download <run-id> -p 'cibw-*' -D wheelhouse
   unzip -l wheelhouse/*/bartmachine-X.Y.Z-cp312-*manylinux*x86_64*.whl | grep -i gomp   # the OpenMP library is inside
   unzip -l wheelhouse/*/bartmachine-X.Y.Z-cp312-*win_amd64.whl | grep -i vcomp           # whether delvewheel copied vcomp140.dll
   ```

   `gh run download` puts each artifact (`cibw-sdist`, `cibw-wheels-<platform>`) in a folder of its own name. Do not tick `testpypi` here:
   a version can be uploaded to TestPyPI only once, and the tag's run (next step) uploads there again.
6. Tag and push, with `foreign_language_releases/tag_release.sh X.Y.Z python` (it checks the clean tree and the versions, shows the tag
   `python-vX.Y.Z`, asks, then pushes it; `--dry-run` first to see). The tag starts `release-python.yml`: it checks the tag against
   `python/pyproject.toml` and that version's major.minor against `bartMachine/DESCRIPTION`, builds the sdist and the wheels, tests every
   wheel against the reference models (below), publishes to TestPyPI, and then waits for your approval of the `pypi` environment.
7. While it waits, install from TestPyPI and use it:

   ```sh
   python3 -m pip install --index-url https://test.pypi.org/simple/ --no-deps --only-binary=:all: bartmachine==X.Y.Z
   python3 -m pip install numpy                                 # the dependency, from the real PyPI
   python3 -c "import bartmachine; print(bartmachine.__version__)"
   ```

   Then approve the `pypi` deployment in the workflow run on GitHub.
8. Only if CI cannot publish (token route): download the CI artifacts and upload them with a token; never the local `linux_x86_64` wheel:

   ```sh
   gh run download <run-id> -p 'cibw-*' -D dist
   pipx run twine upload dist/*/*
   ```
9. After the upload: `pip install bartmachine==X.Y.Z` in a fresh environment on each platform, and look at https://pypi.org/project/bartmachine/.
10. Create the GitHub release of the tag with the changelog entry (`gh release create python-vX.Y.Z --verify-tag --latest=false --notes-file
    <the entry>`, so that the R package's release stays the repository's latest), and announce ("Announcing" below).

11. First release only, once the package page is up: add its download badges at the top of the repository's `README.md`,
   after the CRAN download badges, and to `python/README.md`, then check that they show a number, not "package not found":

   ```markdown
   [![PyPI downloads per month](https://img.shields.io/pypi/dm/bartmachine?label=PyPI%20downloads%2Fmonth)](https://pypi.org/project/bartmachine/)
   [![PyPI downloads, total](https://static.pepy.tech/badge/bartmachine)](https://pepy.tech/projects/bartmachine)
   ```

## Explanations

### The package and the sources of this file

Package: `python/` in kapelner/bartMachine, distribution `bartmachine` 2.3.0 (pybind11, scikit-build-core, C++17, OpenMP). Everything here was
checked against the linked pages on 2026-12-18 unless a sentence is marked "(not checked)" or "(could not verify: ...)". Registry rules change:
re-read the linked page before you rely on a step. The wheels are built by `.github/workflows/release-python.yml` (not run on GitHub yet).
(`README.md` and `CHANGELOG.md` exist since 2026-12-18.)

### What the script does for Python

`ready_releases.sh python` copies the engine into `python/engine` (`bindings/vendor.py`, which needs R with RcppEigen, BH and dqrng, or
`BART_INCLUDE_DIRS`: see the top of `bindings/vendor.py`), deletes `python/build` so the build is not incremental, runs `uv build --sdist
--wheel`, and fails if the sdist has no `engine/`. The engine copy is git-ignored and must be in the sdist (`sdist.include = ["engine"]`;
scikit-build-core otherwise leaves out what `.gitignore` names:
[configuration](https://scikit-build-core.readthedocs.io/en/latest/configuration/index.html)). `release-python.yml` does the same in its `sdist`
job (`pipx run build --sdist`, then checks that `engine/VERSION`, `engine/LICENSES` and `engine/CMakeLists.txt` are inside); that job is the
only one that needs R.

`twine check` verifies that the long description will render on PyPI; `--strict` turns warnings into failures
([twine](https://twine.readthedocs.io/en/stable/)). It does not test the code: in `release-python.yml` cibuildwheel's test command does, on every
wheel before anything is uploaded: `tests/test_reference.py`, `test_wrappers.py` and `test_multiclass.py` (the reference models of
`bindings/reference`, compared exactly) run against the installed wheel, read from a sparse checkout of the repository (the Linux containers see it
under `/host`); the workflow sets `CIBW_TEST_COMMAND`, `CIBW_TEST_REQUIRES` and `CIBW_TEST_ENVIRONMENT` (`BARTMACHINE_REFERENCE`), replacing the
quick fit that `[tool.cibuildwheel]` in `python/pyproject.toml` runs when cibuildwheel is used by hand. The pandas test of `test_reference.py` is
skipped there (pandas is not installed into the test environment).

To build the manylinux wheels on this machine (needs only Docker, [setup](https://cibuildwheel.pypa.io/en/stable/setup/)), give cibuildwheel the
sdist; it accepts one as its package argument ([options](https://cibuildwheel.pypa.io/en/stable/options/)):

```sh
pipx run cibuildwheel --platform linux --output-dir wheelhouse foreign_language_releases/temp_install/python/out/bartmachine-X.Y.Z.tar.gz
```

### Accounts and one-time setup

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
5. On GitHub, the two environments `pypi` and `testpypi`, with a manual approval for `pypi`. The packaging guide recommends exactly this
   ([Publishing with GitHub Actions](https://packaging.python.org/en/latest/guides/publishing-package-distribution-releases-using-github-actions-ci-cd-workflows/)).

### The name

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

A pending trusted publisher does not reserve the name
([Creating a project through OIDC](https://docs.pypi.org/trusted-publishers/creating-a-project-through-oidc/)).

### Prebuilt binaries

Users of a compiled package expect `pip install bartmachine` to download a wheel and not to need a compiler. The sdist is the fallback. Wheels are
built with [cibuildwheel](https://cibuildwheel.pypa.io/en/stable/), which builds one wheel per Python version and platform and copies the shared
libraries the extension needs into the wheel: auditwheel on Linux, delocate on macOS, delvewheel on Windows (the default on Windows since
cibuildwheel 4.0; [options](https://cibuildwheel.pypa.io/en/stable/options/)). `release-python.yml` builds the wheels from the sdist artifact, so
that what users compile is what was tested: one job per runner below runs `pypa/cibuildwheel@v4.4.0` (the version the CI page showed on
2026-12-18) and uploads `wheelhouse/*.whl` as an artifact named `cibw-wheels-<platform>`; the sdist is the artifact `cibw-sdist`.

What `[tool.cibuildwheel]` in `python/pyproject.toml` asks for: CPython 3.11 to 3.14, no 32-bit builds (`skip = "*_i686 *-win32"`).

| Platform | Runner (from the [cibuildwheel CI page](https://cibuildwheel.pypa.io/en/stable/ci-services/)) | Notes |
|---|---|---|
| Linux x86_64 | `ubuntu-latest` | manylinux and musllinux wheels, built in containers |
| Linux aarch64 | `ubuntu-24.04-arm` | native ARM runner |
| Windows x86_64 | `windows-latest` | |
| Windows ARM64 | `windows-11-arm` | cibuildwheel calls Windows arm64 support experimental; `release-python.yml` does not build it, so those users get the sdist |
| macOS x86_64 | `macos-15-intel` | |
| macOS arm64 | `macos-15` or `macos-14` | `release-python.yml` uses `macos-15` |

- The musllinux wheels (Alpine) are built on purpose (the reasons are in the header of `release-python.yml`: without them `pip install` on
  Alpine compiles the engine). Add `*-musllinux*` to `skip` if you do not want them.
- Build each macOS architecture on a runner of that architecture; cibuildwheel says this is the easiest way
  ([platforms](https://cibuildwheel.pypa.io/en/stable/platforms/)). Do not build `universal2`: Homebrew "will not install the right arch for cross
  compilation" ([FAQ](https://cibuildwheel.pypa.io/en/stable/faq/)).

### OpenMP on macOS, Linux and Windows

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
really copies `vcomp140.dll` (it leaves out some of the MSVC runtime's DLLs) shows only on the first run: look inside the first Windows wheel
(step 5). (The native library of Java, C# and PHP is built differently on Windows: MinGW with static runtimes, `native-libraries.yml`; on macOS it
too is single-threaded.)

### Trusted publishing or tokens

PyPI supports both. Use trusted publishing (OIDC from GitHub Actions): no token is stored anywhere, and `pypa/gh-action-pypi-publish` then also
uploads signed attestations by default ([Producing attestations](https://docs.pypi.org/attestations/producing-attestations/)).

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

A publishing job needs `permissions: id-token: write`, set on the job, and its environment
([Using a publisher](https://docs.pypi.org/trusted-publishers/using-a-publisher/)). The jobs `testpypi` and `pypi` of `release-python.yml` are
built that way, after the job in [cibuildwheel: delivering to PyPI](https://cibuildwheel.pypa.io/en/stable/deliver-to-pypi/): they download the
`cibw-*` artifacts into `dist/` and run `pypa/gh-action-pypi-publish@release/v1`, the TestPyPI one with `repository-url:
https://test.pypi.org/legacy/` and environment `testpypi`. The `pypi` job runs only on tags `python-v*`, after the `testpypi` job. On
`workflow_dispatch` the workflow only builds, and publishes to TestPyPI if `testpypi` is ticked.

Token route, if CI is not ready: create an API token under account settings, "API tokens", scoped to the project once it exists (the first upload
needs an account-wide token). Upload with user name `__token__` and the token, including its `pypi-` prefix, as the password
([Publishing to PyPI](https://docs.pypi.org/publishing/publishing-to-pypi/)). Delete the account-wide token after the first upload. Upload the
wheels from CI ([cibuildwheel: delivering to PyPI](https://cibuildwheel.pypa.io/en/stable/deliver-to-pypi/)), never the local one.

### Tags

The tag is `python-vX.Y.Z`: the repository's existing tags (`v1.4.4`) are versions of the R package, and the other language packages need tags of
their own ([README.md](README.md)). `release-python.yml` refuses a tag that does not match the version in `python/pyproject.toml`.

### Dry run: TestPyPI

TestPyPI is a separate instance of PyPI for trying an upload. Its database may be pruned at any time, accounts included
([Using TestPyPI](https://packaging.python.org/en/latest/guides/using-testpypi/)). The tag's run publishes there before PyPI (steps 6 and 7);
by hand it is `pipx run twine upload --repository testpypi dist/*`.

- Use `--no-deps` when installing from it: TestPyPI may lack numpy or hold an unrelated package of that name. Do not use `--extra-index-url` to
  mix the two indexes.
- A file name can be uploaded only once on TestPyPI too (not checked for TestPyPI; on PyPI see "Later releases" below). For a second trial use a
  version such as `2.3.0rc2`. The same holds for a `workflow_dispatch` run with `testpypi` ticked: after it, the tag's run of the same version
  cannot upload to TestPyPI again (that it then fails, and holds back the `pypi` job, is what the workflow's `needs` implies: not tried).

### Review and automated checks

PyPI has no human review. The upload is accepted or refused by the server. What it checks, as far as the documentation says:

- the name (see "The name") and that the file name was never used before in the project (see "Later releases");
- the size: 100 MB per file and 10 GB per project by default
  ([Storage limits](https://docs.pypi.org/project-management/storage-limits/));
- the metadata, including the license expression and classifiers ([Project metadata](https://docs.pypi.org/project_metadata/); not checked in
  detail). `twine check` covers only the rendering of the description.

Afterwards a project or release can be quarantined by the administrators on suspicion of malware or spam
([troubleshooting](https://docs.pypi.org/project-management/troubleshooting/)).

### Announcing

1. PyPI: the project page is the announcement most users see. It shows `README.md` and the links of `[project.urls]`.
2. GitHub: a release for the tag `python-vX.Y.Z` with the changelog entry.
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

### Later releases and withdrawing a bad one

- Every release needs a new version number. A file name that was once uploaded cannot be uploaded again, also after deletion: "Deleted files
  cannot be re-uploaded" ([troubleshooting](https://docs.pypi.org/project-management/troubleshooting/)). So a wrong 2.3.0 is replaced by 2.3.1,
  never by a new 2.3.0.
- Keep `python/CHANGELOG.md`; `pyproject.toml` links to it. Make the new release commit, run the script again, and repeat the steps from step 5.
- Bad release: **yank** it. On the project's release page click "Options" next to the release, then "Yank", and give a reason. Installers then
  ignore it unless a user pins exactly that version with `==`; the files stay, and the reason is shown
  ([Yanking](https://docs.pypi.org/project-management/yanking/)). The page does not say whether a yank can be undone (could not verify).
- **Delete** only for what must not stay public (a leaked secret, a file that should never have been uploaded). Deletion of a file, a release or
  the project is "permanent and irreversible, without exception", breaks pinned installs, and deleting the project frees the name for anybody
  ([troubleshooting](https://docs.pypi.org/project-management/troubleshooting/)). Yanking does not free storage; deletion does
  ([Storage limits](https://docs.pypi.org/project-management/storage-limits/)).
- Policy to write into the changelog: yank a release that gives wrong results or does not install; otherwise fix forward.
