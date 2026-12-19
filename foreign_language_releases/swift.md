# Releasing the Swift package (`swift/`)

Part of [Releasing bartMachine for other languages](README.md), whose rules apply to every language.

## Start here

```sh
foreign_language_releases/ready_releases.sh --check swift
```

It leaves in `temp_install/swift/out/split/` what the split repository's release tag will hold: the files of `swift/` that git would commit,
plus the engine's sources in `Sources/CBartEngine`. In that folder it runs `swift build`, `swift package dump-package` (the Swift Package
Index requires valid output) and, with `--check`, `swift test`. That folder is a preview: the release commit in the split repository is made by
CI. Every step below assumes the script ran cleanly on the release commit (version in `CHANGELOG.md`, clean `git status`).

## Release, step by step

1. First release only: create the empty public repository `kapelner/bartMachine-swift` on GitHub. Say in its description that issues and
   pull requests go to the main repository.
2. First release only: add a deploy key with write access to that repository and put its private key in the secret
   `SWIFT_SPLIT_DEPLOY_KEY` of kapelner/bartMachine (top of `.github/workflows/split-php-swift.yml`; without the secret the job warns and does
   nothing).
3. First release only, on a Mac: build `temp_install/swift/out/split/` there too (`swift build && swift test`), or use the split repository's
   `main` as a dependency (see "A dry run"). Nothing of this package was built on an Apple platform here.
4. Tag and push the release in this repository:

   ```sh
   v=$(sed -n 's/^Version: *//p' bartMachine/DESCRIPTION)   # the engine's version, 2.3.0
   patch=0                                                   # this package's own patch number: 0, then 1, 2, ...
   git tag swift-v${v%.*}.$patch && git push origin swift-v${v%.*}.$patch
   ```

   `split-php-swift.yml` then splits `swift/`, commits `Sources/CBartEngine` on top of the split (after `swift package dump-package` and `swift
   build` on Linux), and tags that commit `2.3.0` (for `swift-v2.3.0`) in the split repository. It refuses if `swift/CHANGELOG.md` does not mention
   the version or if the tag exists there already. It also refuses a tag whose major.minor is not that of `bartMachine/DESCRIPTION`: the package
   carries the engine's major.minor, and only the patch is its own. Watch the run.
5. First release only: add the package to the Swift Package Index with the "Add Package(s)" issue form, opened in the browser yourself (see
   "Adding it to the Swift Package Index"):
   <https://github.com/SwiftPackageIndex/PackageList/issues/new?template=add_package.yml&title=Add+BartMachine&list=https%3A%2F%2Fgithub.com%2Fkapelner%2FbartMachine-swift.git>
6. Check the Index's build matrix for the package once it shows up, and fix what it reports (iOS and old Swift versions first).
7. Check the release as a user: a new package with
   `.package(url: "https://github.com/kapelner/bartMachine-swift.git", from: "2.3.0")`, `swift build`, run a fit.
8. Make a GitHub release in the split repository, and announce (see "Announcing").

## Explanations

Package `BartMachine`, version 2.3.0. Checked on 2026-12-18 against the pages linked below. "Not checked" marks what I could not verify.

### There is no central upload

The Swift Package Manager takes packages from git repositories by URL; a version is a tag. A registry protocol exists (SE-0292), but I found
no public registry run by Apple or swift.org to upload to (no official statement either way on the pages I could read). The **Swift Package
Index** (<https://swiftpackageindex.com>) is the catalogue people search: it lists repositories, builds them on Apple platforms and Linux, and
shows which Swift versions work. There is no account, token or signing: one-time setup is the split repository and its deploy key.

### The package must be at the root of a repository

Both the package manager and the Index need `Package.swift` "in the root folder" of the repository
([add a package](https://swiftpackageindex.com/add-a-package)). `swift/` is a subfolder, so it needs **a repository of its own**,
`kapelner/bartMachine-swift` (the name the README uses). By hand the split is:

```sh
git subtree split --prefix=swift -b swift-split
git push git@github.com:kapelner/bartMachine-swift.git swift-split:main
```

`split-php-swift.yml` does this on every push to master that touches `swift/` (to the branch `main` of the split repository), and on a tag
`swift-vX.Y.Z` makes the release commit and tag of step 4; `main` stays the plain split.

The alternative, a `Package.swift` at the root of bartMachine's repository that points into `swift/`, would make every user clone the whole
repository (R package, studies and all) and tie the Swift versions to the repository's tags. I advise against it.

### The engine's sources must be in the release

The package compiles the engine itself if `Sources/CBartEngine` holds its sources; that folder is git-ignored in the main repository. For a
release, the workflow copies the engine's sources (those of `bindings/vendor.py`) into `Sources/CBartEngine` and commits them **in the split
repository**, after removing that line from its `.gitignore`, before tagging. The script does the same in its preview folder. Then users need
nothing but Swift. Consequences to know:

- That build has no OpenMP (the package manager cannot ask for it without `unsafeFlags`, and a package with unsafe flags cannot be used by
  other packages), so it uses one thread. Results are the same.
- There are no prebuilt binaries to make. A binary target (`.xcframework`) would be the way to ship a threaded engine to Apple platforms; it
  is not done and not needed for a first release.
- Without the sources, the package links a system `libbart`: `swift build -Xlinker -L<dir of libbart>`.
- The vendored sources carry Eigen (MPL 2.0) and Boost headers: keep `Sources/CBartEngine/LICENSES` and the package's `THIRD_PARTY`.

Tags must be semantic versions (`2.3.0`). Users then write `.package(url: "https://github.com/kapelner/bartMachine-swift.git", from: "2.3.0")`.

### Adding it to the Swift Package Index

Requirements ([add a package](https://swiftpackageindex.com/add-a-package),
[PackageList](https://github.com/SwiftPackageIndex/PackageList)): a public repository on GitHub, `Package.swift` in the root, Swift 5.0 or
later, at least one release tagged as a semantic version, valid output of `swift package dump-package`, compiles without errors, a URL with
`https` and `.git`, and the Swift code of conduct. Then open the "Add Package(s)" issue form (the link in step 5).

Open it in the browser yourself: the PackageList README asks that the issue is not created through the API or `gh`, because labels are lost.
A maintainer's bot checks the list and merges; the package shows up within hours (the time is my recollection, not checked).

To have the Index build and host the DocC documentation, add `.spi.yml` to the root of the split repository:

```yaml
version: 1
builder:
  configs:
    - documentation_targets: [BartMachine]
```

(The format is from the SPIManifest project; I did not read its "common use cases" page, so check it there before relying on this.) Since
the split repository is made from `swift/`, the file belongs in `swift/.spi.yml`; it is not there yet.

### A dry run

There is no test index. The dry run is to use the split repository as a dependency before tagging:
`.package(url: "https://github.com/kapelner/bartMachine-swift.git", branch: "main")` in a new package, `swift build`, run a fit. Do it on a Mac
too: nothing of this package was built on an Apple platform here. Note that `main` is the plain split, without `Sources/CBartEngine`, so it
builds only against a system `libbart`; the script's `temp_install/swift/out/split/` is the content with the sources, and can be used as a
local dependency (`.package(path: ...)`) instead.

### What reviewers check

The Index's check is mechanical (the list above). After that its build matrix is the review everyone sees: a red column for iOS or for an
old Swift version costs trust. Expect to fix things there that Linux did not show, the `CoreGraphics` part first.

### Announcing

- The Swift Forums, category "Community Showcase" (<https://forums.swift.org/c/community-showcase/>), whose purpose is "to announce things
  that may be of broad interest to other Swift programmers".
- The README and `CHANGELOG.md`; a GitHub release in the split repository; the bartMachine site.

### Later releases, and a bad one

- A new tag `swift-vX.Y.Z` here makes a new tag `X.Y.Z` in the split repository, which is a new version; the Index finds it by itself.
- A bad one: delete the tag and the GitHub release in the split repository if nobody can have resolved it yet. Otherwise leave it and tag a
  fixed version: `Package.resolved` files pin the commit, and a moved tag breaks them. Never move a tag (the workflow refuses to).
- To leave the Index, use the "remove" issue form of PackageList.
