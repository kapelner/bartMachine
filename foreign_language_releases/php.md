# Releasing the PHP package (`php/`) to Packagist

Part of [Releasing bartMachine for other languages](README.md), whose rules apply to every language.

## Start here

```sh
foreign_language_releases/ready_releases.sh --check php
```

It runs `composer validate --strict` and the package's tests (`vendor/bin/phpunit` against the Linux `libbart.so` of `java/build_native.sh`),
and leaves in `temp_install/php/out/split/` what the split repository's archive will hold: `php/` without the files that `.gitattributes`
marks `export-ignore`, plus `engine/` (the engine's sources) and `lib/linux-x86_64/libbart.so`. That folder is a preview to look through: the
release commit in the split repository is made by CI, with all five libraries. Every step below assumes the script ran cleanly on the release
commit (version in `CHANGELOG.md`, clean `git status`).

## Release, step by step

1. First release only: create the empty repository `kapelner/bartmachine-php` on GitHub. Say in its description that issues and pull
   requests go to the main repository, and turn its issues off.
2. First release only: add a deploy key with write access to that repository and put its private key in the secret `PHP_SPLIT_DEPLOY_KEY`
   of kapelner/bartMachine (top of `.github/workflows/split-php-swift.yml`; without the secret the job warns and does nothing).
3. Check `temp_install/php/out/split/`: `composer.json` at the top, `src/`, `bin/`, `engine/`, `lib/linux-x86_64/`, and no `tests/`, `docs/`
   or `TESTED.md`.
4. Tag and push the release in this repository:

   ```sh
   v=$(sed -n 's/^Version: *//p' bartMachine/DESCRIPTION)   # the engine's version, 2.3.0
   patch=0                                                   # this package's own patch number: 0, then 1, 2, ...
   git tag php-v${v%.*}.$patch && git push origin php-v${v%.*}.$patch
   ```

   `split-php-swift.yml` then builds the five libraries (`native-libraries.yml`), splits `php/`, commits `lib/<os>-<arch>/` and `engine/` on top of
   the split, and tags that commit `2.3.0` (for `php-v2.3.0`) in the split repository. It refuses if `php/CHANGELOG.md` does not mention the
   version or if the tag exists there already. It also refuses a tag whose major.minor is not that of `bartMachine/DESCRIPTION`: the package
   carries the engine's major.minor, and only the patch is its own. Watch the run.
5. First release only: log in at <https://packagist.org> through GitHub, submit `https://github.com/kapelner/bartmachine-php` at
   <https://packagist.org/packages/submit>, and check that the package's page says "This package is auto-updated" (see "One-time setup on
   Packagist" below).
6. Check what Composer downloads, in a clone of the split repository: `git archive 2.3.0 --format zip -o check.zip`, then `unzip -l check.zip`.
7. Check the install as a user, in an empty folder: `composer require kapelner/bartmachine:2.3.0`, then run a fit (FFI enabled).
8. Make a GitHub release in the split repository, and announce (see "Announcing").

9. First release only, once the package page is up: add its download badges at the top of the repository's `README.md`,
   after the CRAN download badges, and to the README of the split repository, then check that they show a number, not "package not found":

   ```markdown
   [![Packagist downloads per month](https://img.shields.io/packagist/dm/kapelner/bartmachine?label=Packagist%20downloads%2Fmonth)](https://packagist.org/packages/kapelner/bartmachine)
   [![Packagist downloads, total](https://img.shields.io/packagist/dt/kapelner/bartmachine?label=Packagist%20downloads)](https://packagist.org/packages/kapelner/bartmachine)
   ```

## Explanations

### The name

Package name: `kapelner/bartmachine`, version 2.3.0. Checked on 2026-12-18 against the documentation of Packagist, Composer and PHP (links
below). "Not checked" marks what I could not verify.

`https://repo.packagist.org/p2/kapelner/bartmachine.json` answered 404 and `https://packagist.org/packages/list.json?vendor=kapelner` an
empty list on 2026-12-18: neither the package nor the vendor `kapelner` exists. A vendor name is protected once a package is published under
it: the first package takes it.

### The package must be at the root of a repository

Packagist reads `composer.json` "at the top of your package's git repository" ([about](https://packagist.org/about)), and nothing in its
documentation lets it read a subfolder. `php/` is a subfolder of bartMachine's repository, so it needs **a repository of its own**, split
from this one, `kapelner/bartmachine-php`. By hand the split is:

```sh
git subtree split --prefix=php -b php-split          # a history of php/ alone, with its files at the root
git push git@github.com:kapelner/bartmachine-php.git php-split:main
```

A split of the same commits gives the same history, so every push is a fast-forward. `split-php-swift.yml` does this on every push to master
that touches `php/` (to the branch `main` of the split repository), and on a tag `php-vX.Y.Z` makes the release commit and tag described in
step 4; `main` stays the plain split. Issues and pull requests stay in the main repository.

### Prebuilt binaries: the hard part for PHP

Packagist stores no files; Composer downloads the tag's archive from GitHub, and **Composer does not run the scripts of a dependency**
([scripts](https://getcomposer.org/doc/articles/scripts.md)), so nothing can be compiled or downloaded at `composer require`. Three ways, in
my order of preference:

1. **Commit the libraries into the split repository's tags.** The release workflow builds the engine on five runners and commits
   `lib/linux-x86_64/libbart.so`, `lib/linux-aarch64/libbart.so`, `lib/darwin-aarch64/libbart.dylib`, `lib/darwin-x86_64/libbart.dylib`,
   `lib/windows-x86_64/bart.dll` (about 1.4 MB each) and the engine's sources `engine/` to the split before tagging. `php/.gitignore` ignores
   `lib/` and `engine/` in the main repository; the workflow removes those two lines from the split repository's `.gitignore`. Then
   `composer require` is enough.
2. **Sources only**: commit `engine/` (made by `bindings/vendor.py`) and tell users to run `vendor/bin/bartmachine-build`, which needs CMake and
   a compiler on the server.
3. A system package (`libbart`), found on the library path. Nobody ships one yet.

Only way 2's script on Linux x86-64 and an explicit `BARTMACHINE_LIBRARY` were exercised here. PHP has PIE for installing *extensions* with
prebuilt binaries, but its package types (`php-ext`) are for extensions written in C, which this is not.

The script's `temp_install/php/out/split/` holds only the Linux x86-64 library (from `java/build_native.sh`); the other four exist only in CI.

### One-time setup on Packagist

1. An account at <https://packagist.org>, logged in through GitHub, so that Packagist can install its hook.
2. Submit: <https://packagist.org/packages/submit>, with `https://github.com/kapelner/bartmachine-php`. Packagist crawls it at once.
3. Check that the GitHub hook is there (the package's page says "This package is auto-updated"); otherwise it is crawled once a week. By hand
   the hook's payload URL is `https://packagist.org/api/github?username=<PACKAGIST USER>` with the API token from your profile as the secret.

No tokens are needed to release after that: there is no upload. A release is a tag.

### Versions and the archive

`composer.json` has no `version` on purpose: Packagist takes versions from tags (`2.3.0` or `v2.3.0`). `.gitattributes` keeps the tests and
docs out of the archive that Composer downloads (`export-ignore`); the script applies the same rules to its preview, and
`git archive 2.3.0 --format zip -o check.zip` in the split repository shows the real archive.

### A dry run and a test registry

Packagist has no test instance. The dry run is Composer itself, from the split repository before it is submitted, in an empty folder:

```json
{"repositories": [{"type": "vcs", "url": "https://github.com/kapelner/bartmachine-php"}], "require": {"kapelner/bartmachine": "dev-main"}}
```

`composer install`, then run a fit. This is exactly what users will get. (Not run here: the split repository does not exist.) Note that
`main` is the plain split, without `lib/` and `engine/`, so `dev-main` needs `vendor/bin/bartmachine-build` or `BARTMACHINE_LIBRARY`; only
the tags hold the libraries.

### What reviewers check

Nobody reviews. Packagist requires a valid `composer.json` with a lowercase `vendor/name` and a description, both present, and refuses
names that look like spam. What people judge on the page: the README, the license (`MIT`, and those of the headers in `engine/`), `require` (`php >=8.1`, `ext-ffi`), and whether it
installs. Say plainly on top of the README that FFI must be enabled and that web servers need preloading, or the first issue will be that.

### Announcing

- The README and `CHANGELOG.md`; a GitHub release in the split repository.
- Where PHP people look: r/PHP, the weekly newsletters (PHP Weekly, "PHP Annotated" of JetBrains take suggestions), `awesome-php` (a pull
  request under "Machine Learning"), and Rubix ML's community, the nearest neighbour. (My suggestion; no official place exists.)

### Later releases, and a bad one

- A new tag `php-vX.Y.Z` here makes a new tag `X.Y.Z` in the split repository, which is a new version; Packagist sees it through the hook.
- A bad one: **delete the tag** (`git push --delete origin 2.3.0` in the split repository) if nobody can have installed it yet, and Packagist
  drops the version on its next crawl; a version that people have in their `composer.lock` should stay, and get a fixed successor instead.
  Never move a tag: Composer's caches and lock files hold the old commit (the workflow refuses to). To withdraw the whole package, mark it
  abandoned on its Packagist page (optionally naming a replacement); Packagist's rules on deleting a package with installs are not on the
  pages I read (not checked).
