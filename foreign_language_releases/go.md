# Releasing the Go module `github.com/kapelner/bartMachine/go/v2`

Part of [Releasing bartMachine for other languages](README.md), whose rules apply to every language.

## Start here

```sh
foreign_language_releases/ready_releases.sh --check go
```

It runs `go/vendor_engine.py`, which writes the engine's sources into `go/` (git-ignored there), runs `go vet .` and, under `--check`,
`go test .`, and copies the result to `foreign_language_releases/temp_install/go/out/go/`: the content of `go/` on the release branch, the
engine's sources included, without build output. It tags and pushes nothing. Every step below assumes the script ran cleanly on the release
commit of the default branch (version entry added to `go/CHANGELOG.md`, committed, clean `git status`).

## Release, step by step

There is no account and no upload: a release is a branch with one commit that adds the engine's sources, and a tag `go/vX.Y.Z` on that commit.
`.github/workflows/release-go.yml` makes both.

1. Push a tag `go-vX.Y.Z` on the release commit. X.Y is the major.minor of `bartMachine/DESCRIPTION` (the module carries the engine's version;
   the patch number is the module's own). This starts `release-go.yml` (or start it from the Actions tab with the version, on the branch or tag
   to release):
   ```sh
   v=$(sed -n 's/^Version: *//p' bartMachine/DESCRIPTION)     # or a later patch of it, such as 2.3.1
   git tag -a go-v$v -m "Go module $v"
   git push origin go-v$v
   ```
   The workflow refuses to run if X.Y is not DESCRIPTION's major.minor, if `go/go.mod` does not have the module path `.../go/vX` of the
   major version, if `go/vX.Y.Z` or `go-release-vX.Y.Z` exists, or if `go/CHANGELOG.md` does not mention the version. It makes
   the branch `go-release-vX.Y.Z`, runs `go/vendor_engine.py`, stages the engine's files with `git add -f` and checks that none is missing,
   runs `go vet .` and `go test .`, commits, tags the commit `go/vX.Y.Z`, pushes the branch and the tag, and asks the Go module proxy for the
   version.
2. Check from the outside that the proxy has it (the workflow tries for three minutes and leaves a warning if not):
   ```sh
   GOPROXY=https://proxy.golang.org go list -m github.com/kapelner/bartMachine/go/v2@v$v
   ```
3. Check <https://pkg.go.dev/github.com/kapelner/bartMachine/go/v2>; if the version is missing, use "Request" there.
4. Announce (below).

The same by hand, if the workflow cannot be used (the script's output is the release branch's `go/`):

```sh
V=$(sed -n 's/^Version: *//p' bartMachine/DESCRIPTION)      # or a later patch of it
git worktree add ../bartMachine-go-release -b go-release-v$V <the release commit>
cp -a foreign_language_releases/temp_install/go/out/go/. ../bartMachine-go-release/go/
cd ../bartMachine-go-release
git add -f go/internal/engine go/zengine.go go/zengine_*.cpp       # -f: they are git-ignored
# nothing may be missing: the repository's .gitignore has patterns such as log* and *.o
test "$(git ls-files go/internal/engine | wc -l)" = "$(find go/internal/engine -type f | wc -l)" && echo complete
git status --short | grep -v '^A '              # must print nothing: only the engine's files are added
git commit -m "go: the engine's sources for go/v$V"
git tag -a go/v$V -m "Go module github.com/kapelner/bartMachine/go/v2 v$V"
git push origin go-release-v$V go/v$V
cd - && git worktree remove ../bartMachine-go-release
```

then steps 2 to 4.

## Explanations

There is no registry to upload to and no account: a release is a **git tag** that the Go module proxy can fetch. Nothing reviews it.

### The one thing that is unusual: the engine's sources must be in the tagged commit

`go get` downloads files and runs no script, and cgo compiles only the C/C++ files in the package directory. So a release commit must contain what
`go/vendor_engine.py` makes and what ordinary branches ignore (`go/.gitignore`): `go/internal/engine/` (about 570 files, 6 MB: the engine, Eigen's and
Boost's headers, and a `stub.go` per directory so that `go mod vendor` of a user copies them), `go/zengine*.cpp` and `go/zengine.go`.
These commits live on a branch of their own, never merged back.

`go/vendor_engine.py` runs `bindings/vendor.py`, so it needs what that needs (R's RcppEigen, BH, dqrng, or `BART_INCLUDE_DIRS`); the workflow
installs those R packages. The reference tests are skipped outside the repository; in the script, the workflow and the worktree above they run.

The alternative, a library found with pkg-config, was rejected as the default: no distribution packages `libbart`, so every user would have to build
it first. It remains possible with the build tag `bart_system` (see `go/README.md`).

### Tags and the module path

- Two tags: `go-vX.Y.Z` on the default branch's commit (the `<folder>-vX.Y.Z` scheme of README.md) only starts the workflow; `go/vX.Y.Z` on the
  release branch's commit is the release that Go sees.
- The prefix of the second is required: "each tag name must be prefixed with the module subdirectory, followed by a slash"
  (<https://go.dev/ref/mod#vcs-version>).
- The tag need not be on the default branch, but keep the branch `go-release-v…`: a commit that only a tag points to is fine for Go, and the branch
  keeps it from looking orphaned on GitHub.
- The module zip holds only `go/`; directories named `vendor` and directories with their own `go.mod` are left out; limit 500 MiB. `go/LICENSE`
  must exist in the tagged commit (it does), or Go copies the repository's `LICENSE`; pkg.go.dev shows documentation only for a license it
  recognizes (MIT is).
- The import path has a capital M (`bartMachine`): that is allowed (only the host must be lowercase) and is stored as `bart!machine` by proxies.
  Users must type it exactly as in `go.mod`.
- `go.mod` says `go 1.24` (needed for `runtime.AddCleanup`); the Go team supports the two latest releases.
- pkg.go.dev picks the version up after the `go list` above, or use "Request" on <https://pkg.go.dev/github.com/kapelner/bartMachine/go/v2>
  (<https://pkg.go.dev/about#adding-a-package>).
- The module path is `github.com/kapelner/bartMachine/go/v2` (Go requires the major version in the path from 2 on), with tags `go/v2.3.0` and
  so on, whose major and minor numbers follow the R package's `DESCRIPTION`. A new major version of the engine (3.0) changes the path to `/v3`
  in `go.mod`, in every import of `go/` and in its documentation; `release-go.yml` checks that the path matches the version.

### Versions, and withdrawing one

- **A tag is for ever**: the proxy and the checksum database keep what they saw first. Never move or delete a pushed tag; a changed tag gives
  users a checksum error. Test the release commit before tagging (the script does, and the workflow again).
- Versions follow the engine: 2.3.x holds the engine of bartMachine 2.3 and gives its results for a seed; a new engine that only adds may keep the minor number (README.md, "Versions");
  the patch number is the module's own. The API stays compatible within v2.
- A bad version is **retracted**, not deleted: add to `go/go.mod`

  ```
  retract v2.3.1 // predictions wrong for factors with missing values
  ```

  and release a higher version (v2.3.2) with it; a version may retract itself. `go get` then skips it and `go list -m -u` warns
  (<https://go.dev/ref/mod#go-mod-file-retract>). If no new version can be published, pkg.go.dev can hide a page on request.

### Announcing

- <https://pkg.go.dev> is where Go users look; a good `doc.go` and examples are the announcement.
- golang-nuts (<https://groups.google.com/g/golang-nuts>), r/golang, the Gophers Slack channel `#data-science`; a pull request to
  <https://github.com/avelino/awesome-go> (section "Machine Learning") — its rules ask for tests, documentation and some history, read CONTRIBUTING.md
  there first. Golang Weekly takes submissions by e-mail.

### Checked / not checked

Checked here: `go vet`, the tests, and that a second module can use this one through `go mod vendor` (`go/TESTED.md`). Not done: pushing a tag, the
proxy, pkg.go.dev, macOS and Windows builds, `release-go.yml` (not yet run on GitHub).
