# Releasing the npm package `bartmachine`

Part of [Releasing bartMachine for other languages](README.md), whose rules apply to every language.

## Start here

```sh
foreign_language_releases/ready_releases.sh --check javascript
```

It leaves `temp_install/javascript/out/bartmachine-X.Y.Z.tgz`, the npm tarball with the engine, the WebAssembly files and one Node prebuild,
`prebuilds/linux-x64`, compiled against this machine's glibc; `--check` also runs `npm test` and `npm publish --dry-run`. That tarball is for
checking, not for upload: the one published is the artifact `npm-tarball` of `release-js.yml`, which holds the prebuilds of all five platforms.
Run the script on the release commit (`version` set in `javascript/package.json`, entry in `javascript/CHANGELOG.md`, committed,
`git status --short` empty); every step below assumes it ran cleanly there.

## Release, step by step

1. Check what the script does not: the type tests, and the real tarball installed into an empty project, with the prebuild and compiled from
   source:

   ```sh
   (cd javascript && npm run test:types)
   mkdir /tmp/bm-npm && cd /tmp/bm-npm && npm init -y
   npm install <repo>/foreign_language_releases/temp_install/javascript/out/bartmachine-X.Y.Z.tgz
   node -e "import('bartmachine').then(m => console.log(Object.keys(m)))"
   npm install <repo>/foreign_language_releases/temp_install/javascript/out/bartmachine-X.Y.Z.tgz --build-from-source
   ```
2. First release only: the npm account with two-factor authentication, npm 11.5.1 or later (11.15.0 for `npm trust` and `npm stage`) and
   Node 22.14.0 or later, then `npm login && npm whoami` ("Accounts and one-time setup" below).
3. First release only: check that the name is still free (`npm view bartmachine`, or the `curl` commands under "The name" below).
4. Tag and push. The tag starts `release-js.yml`: it checks the tag against `javascript/package.json`, builds the prebuilds on five runners and
   the WebAssembly files, packs the tarball, installs it on every platform with install scripts off, and publishes it only when the repository
   variable `NPM_TRUSTED_PUBLISHING` is `true` (from the second release on):

   ```sh
   git tag -a javascript-vX.Y.Z -m "bartmachine X.Y.Z for JavaScript"
   git push origin javascript-vX.Y.Z
   ```
5. First release only: publish CI's tarball by hand (asks for the second factor):

   ```sh
   gh run download <run-id> -n npm-tarball -D npm-tarball
   tar -tzf npm-tarball/bartmachine-X.Y.Z.tgz | grep -E '^package/(prebuilds|wasm)/'      # five prebuild folders and the two wasm files
   npm publish --dry-run npm-tarball/bartmachine-X.Y.Z.tgz
   npm publish --access public npm-tarball/bartmachine-X.Y.Z.tgz
   ```

   Or staged, which lets you look at the package on the registry before anybody can install it ("Staged publishing" below). Whether
   `npm stage publish` takes a tarball as `npm publish` does was not checked; run from `javascript/` it would pack that folder, which holds only
   the linux-x64 prebuild unless CI's `prebuilds/` folders are copied in first.
6. First release only, after the publish: on npmjs.com set "Require two-factor authentication and disallow tokens" under the package's
   "Publishing access". Just before the second release (a new trusted publisher must publish within 2 days), add the trusted publisher
   (`release-js.yml`, environment `npm`), create the environment `npm` in the repository settings, and set the variable:

   ```sh
   npm trust github bartmachine --file release-js.yml --repo kapelner/bartMachine --allow-publish
   gh variable set NPM_TRUSTED_PUBLISHING --body true
   ```

   From then on step 4 publishes and step 5 is skipped.
7. After the publish: look at https://www.npmjs.com/package/bartmachine, run `npm install bartmachine` in an empty project on each platform, and
   open the CDN URLs of "Announcing" below once.
8. Create the GitHub release of the tag with the changelog entry (`gh release create javascript-vX.Y.Z --verify-tag --latest=false --notes-file
   <the entry>`, so that the R package's release stays the repository's latest), publish the TypeDoc pages (`npm run docs`), and announce.

9. First release only, once the package page is up: add its download badges at the top of the repository's `README.md`,
   after the CRAN download badges, and to `javascript/README.md`, then check that they show a number, not "package not found":

   ```markdown
   [![npm downloads per month](https://img.shields.io/npm/dm/bartmachine?label=npm%20downloads%2Fmonth)](https://www.npmjs.com/package/bartmachine)
   [![npm downloads, total](https://img.shields.io/npm/dt/bartmachine?label=npm%20downloads)](https://www.npmjs.com/package/bartmachine)
   ```

## Explanations

### The package and the sources of this file

Package: `javascript/` in kapelner/bartMachine, npm package `bartmachine` 2.3.0: ESM, a Node addon (node-addon-api, node-gyp, `prebuilds/` made
by prebuildify and loaded by node-gyp-build) and a WebAssembly build (Emscripten, `wasm/`). Everything here was checked against the linked pages
on 2026-12-18 unless a sentence is marked "(not checked)" or "(could not verify: ...)". npm changed its publishing rules several times in 2025
and 2026: re-read the linked page before you rely on a step.

`README.md` (the package page on npmjs.com), `CHANGELOG.md` and `TESTED.md`, which `package.json` lists in `files`, exist. The machine these
notes were written on has npm 9.2.0, which is too old for trusted publishing, `npm trust` and staged publishing.

### What the script does for JavaScript

`ready_releases.sh javascript` copies the engine into `javascript/engine` (`bindings/vendor.py`, which needs python3, g++ and R with RcppEigen,
BH and dqrng, or `BART_INCLUDE_DIRS`: see the top of `bindings/vendor.py`), runs `npm install`, `npm run build` (the addon with node-gyp),
`npm run build:wasm` (needs Emscripten's `emcc`) and `npm run prebuild` (`prebuildify --napi --strip`, this platform only), with `--check` also
`npm test` and `npm publish --dry-run`, and finally `npm pack`. It does not run `npm run test:types` (step 1).

`engine/`, `prebuilds/` and `wasm/` are git-ignored; the `files` list in `package.json` is what puts them into the package. To see what a
tarball made from `javascript/` will contain:

```sh
npm pack --dry-run                      # lists every file, the size and the file count
npm pack --dry-run --json | grep -c '"path": "engine/'
npm pack --dry-run --json | grep -E '"path": "(wasm|prebuilds)/'
```

On 2026-12-18, with the engine copied but no prebuilds, no wasm build and no README, the dry run (npm 9.2.0) reported 519 files, 1.06 MB packed
and 6.3 MB unpacked, 507 of the files under `engine/`: the git-ignored engine is included. There must be no `build/`, `node_modules/` or `*.tgz`
in the list, and no file with a secret
([Creating and publishing unscoped public packages](https://docs.npmjs.com/creating-and-publishing-unscoped-public-packages)). The `pack` job of
`release-js.yml` checks exactly this: the five prebuild folders, `wasm/bartmachine.mjs`, `wasm/bartmachine.wasm`, `engine/VERSION`,
`engine/LICENSES` and `binding.gyp` present, no `build/`, `node_modules/` or `.tgz`.

### Accounts and one-time setup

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

### The name

Checked on 2026-12-18 (2026-12-17 22:58 UTC): both answered HTTP 404, so no package `bartmachine` or `bart-machine` existed:

```sh
curl -s -o /dev/null -w "%{http_code}\n" https://registry.npmjs.org/bartmachine      # 404
curl -s -o /dev/null -w "%{http_code}\n" https://registry.npmjs.org/bart-machine     # 404
```

Check again on the day of the release, with the commands above or `npm view bartmachine` (prints an E404 error when the name is free: not
checked against a docs page). A 404 is not a guarantee: for an unscoped package npm also asks that the name "is not spelled in a similar way to
another package name" ([Package name guidelines](https://docs.npmjs.com/package-name-guidelines)), and the registry can refuse the first publish
for that reason (how it decides: not documented on that page). If it does, the fallback is a scoped name such as `@kapelner/bartmachine`. Names
must be lower case.

### Prebuilt binaries and the wasm files

The npm tarball should contain everything, so that `npm install bartmachine` needs no compiler and no second download:

- **Node prebuilds.** [prebuildify](https://github.com/prebuild/prebuildify) compiles the addon and writes it to `./prebuilds/<platform>-<arch>/`
  (for example `prebuilds/linux-x64`); all prebuilds "are shipped inside the package that is published to npm". With `--napi` the binary is built
  against Node-API, so one file per platform serves all supported Node versions. The install script `node-gyp-build`
  ([node-gyp-build](https://github.com/prebuild/node-gyp-build)) does nothing when a matching prebuild is in the package and otherwise runs
  `node-gyp rebuild`, for which the user needs a C++17 compiler and Python. `npm install --build-from-source` forces a compile.
- **Platforms to cover:** `linux-x64`, `linux-arm64`, `darwin-x64`, `darwin-arm64`, `win32-x64`. `release-js.yml` builds each on a GitHub runner of
  that platform (`ubuntu-latest`, `ubuntu-24.04-arm`, `macos-15-intel`, `macos-15`, `windows-latest`; runner names as listed by the
  [cibuildwheel CI page](https://cibuildwheel.pypa.io/en/stable/ci-services/) on 2026-12-18) with `npm run prebuild`, uploads each `prebuilds/`
  folder as an artifact `js-prebuild-<platform>`, and merges them before packing. prebuildify's README does not describe the merging; it is a copy
  of folders. The Linux prebuilds are compiled in a Debian 11 container (glibc 2.31), so that they load on older distributions than the runner's,
  and link GCC's `libgomp` dynamically. For Alpine (musl) one would build in an Alpine container with `--tag-libc`; the workflow leaves it out,
  so those users compile.
- **WebAssembly.** `npm run build:wasm` (Emscripten's `emcc` must be on the path) writes `wasm/bartmachine.mjs` and `wasm/bartmachine.wasm`. They
  are the same for every platform, are listed in `files`, and are what browsers and the CDNs serve. The wasm build runs on one thread (comment
  in `scripts/build_wasm.sh`).

### OpenMP on macOS

Apple's compiler has OpenMP switched off and Apple ships no `libomp` ([R for macOS: OpenMP](https://mac.r-project.org/openmp/)). So the macOS
prebuild either contains the library or runs on one thread. `binding.gyp` with `scripts/openmp.cjs` links Homebrew's static `libomp.a` into the
addon when it is found (`brew install libomp`, or `LIBOMP_PREFIX`), so no dylib has to be shipped; when it is not found, the addon is built
without OpenMP and gives the same results on one thread. `release-js.yml` runs `brew install libomp` on the macOS runners before
`npm run prebuild` and prints what the prebuild links; on the first run, check that `otool -L prebuilds/darwin-arm64/*.node` has no
`libomp.dylib` line and that a test with two threads passes. Homebrew builds libomp for the runner's macOS version while `binding.gyp` sets
`MACOSX_DEPLOYMENT_TARGET` to 11.0: whether the prebuild then loads on a macOS older than the runner's was not checked. A user who compiles from
source on macOS without Homebrew's libomp gets the single-threaded addon.

### Trusted publishing or tokens

What npm supports on 2026-12-18:

- **Trusted publishing** (OIDC) from GitHub Actions on GitHub-hosted runners; self-hosted runners are not supported. With it npm also publishes
  provenance attestations automatically ([Trusted publishers](https://docs.npmjs.com/trusted-publishers)).
- **Tokens:** only granular access tokens exist; legacy tokens were removed in November 2025. Direct publishing with a bypass-2FA token "will be
  removed in January 2027" ([About access tokens](https://docs.npmjs.com/about-access-tokens)). Do not build the release on a token.
- **No pending publishers.** A trusted publisher is configured in the settings of a package, and the `npm trust` page states that the package must
  already exist. So the first version is published by a person (step 5), and CI takes over from the second.

Settings on npmjs.com after the first publish:

1. Packages, `bartmachine`, Settings, "Trusted Publisher", choose GitHub Actions.
2. Organization or user `kapelner`, Repository `bartMachine`, Workflow filename (file name only, with `.yml`: `release-js.yml`), Environment name
   (optional on npm's side; `release-js.yml` publishes from the environment `npm`).
3. Or from the command line (npm 11.15.0 or later, 2FA on the account): the `npm trust` command of step 6.

Things the page warns about: npm does not verify the configuration when you save it; a new configuration "must complete its first successful
publish within 2 days", so create it just before the second release, not months ahead; a connection cannot be edited, only deleted and recreated;
`repository.url` in `package.json` must exactly match the GitHub repository (it is `git+https://github.com/kapelner/bartMachine.git`; the match
is case-sensitive, [Provenance](https://docs.npmjs.com/generating-provenance-statements)).

The `publish` job of `release-js.yml` follows the example on the trusted publishers page: `permissions: id-token: write`, Node 24 with
`registry-url: https://registry.npmjs.org`, `npm install -g npm@latest` (trusted publishing needs npm 11.5.1 or later), then
`npm publish --access public` of the `npm-tarball` artifact. It runs only on tags `javascript-v*` and when `NPM_TRUSTED_PUBLISHING` is `true`.

### Staged publishing

Staged publishing uploads a version that nobody can install until it is approved
([Staged publishing](https://docs.npmjs.com/staged-publishing)):

```sh
npm stage publish                 # for a new package this publishes a public placeholder version 0.0.0-stage
npm stage list bartmachine
npm stage download <stage-id>     # the tarball as the registry holds it
npm stage approve <stage-id>      # asks for the second factor; now it is public
```

### Tags

The tag is `javascript-vX.Y.Z`: the folder's name, as for every language; plain `v...` tags are versions of the R package, and `release-js.yml`
starts on `javascript-v*` ([README.md](README.md)).

### Dry run

npm has no public test registry (the documentation names none; could not verify that none exists). What there is:

- `npm pack --dry-run` and `npm publish --dry-run`: report what would be done and change nothing
  ([npm publish](https://docs.npmjs.com/cli/v11/commands/npm-publish), [npm pack](https://docs.npmjs.com/cli/v11/commands/npm-pack)). The script
  runs `npm publish --dry-run` with `--check`.
- `npm pack` and installing the tarball (the script and step 1; the `check` job of `release-js.yml` on every platform): tests everything but the
  upload.
- `npm stage publish`: the upload happens, the release does not.
- A local registry. [Verdaccio](https://verdaccio.org/docs/what-is-verdaccio/) is a private npm registry that runs on `http://localhost:4873`:

  ```sh
  npx verdaccio                                                         # starting it this way: not checked
  npm adduser --registry http://localhost:4873 --auth-type=legacy
  npm publish --registry http://localhost:4873
  npm install bartmachine --registry http://localhost:4873
  ```

  ([Verdaccio with npm](https://verdaccio.org/docs/setup-npm/); that page says `adduser` exists in npm 10 and 11 and was removed in npm 12.)

### Review and automated checks

There is no human review. The registry checks the name, that the version was never used (see "Later releases"), and the authentication. With
trusted publishing a wrong workflow file name, environment or `repository.url` shows up only as an authentication error at publish time. After
publication, users and scanners see: the provenance statement (from the second release on), verified with `npm audit signatures`
([Provenance](https://docs.npmjs.com/generating-provenance-statements)); the `install` script, which security tools point out in every package
that has one (not checked); and the file list.

### Announcing

1. npmjs.com: the package page shows the README, the keywords and the repository link.
2. The CDNs serve the files of public npm packages without registration, so the wasm build is available once the version is published:

   ```text
   https://cdn.jsdelivr.net/npm/bartmachine@2.3.0/wasm/bartmachine.mjs
   https://cdn.jsdelivr.net/npm/bartmachine@2.3.0/wasm/bartmachine.wasm
   https://unpkg.com/bartmachine@2.3.0/wasm/bartmachine.mjs
   ```

   URL forms from [jsDelivr](https://github.com/jsdelivr/jsdelivr) and [UNPKG](https://unpkg.com/). jsDelivr does not serve packages over 150 MB
   (and names 20 MB for single files "in the case of GitHub"). Put these URLs, with an exact version, in the README's browser example, and open
   them once after the release. That `lib/browser.js` finds the `.wasm` file when it is loaded from a CDN was not checked.
3. A GitHub release for the tag `javascript-vX.Y.Z` (`release-js.yml` makes none), and the TypeDoc pages (`npm run docs`) wherever the
   documentation is hosted.
4. Newsletters such as JavaScript Weekly and Node Weekly: how they take submissions was not checked.

### Later releases and withdrawing a bad one

- Bump the version (semantic versioning), add the changelog entry, run the script on the new release commit and repeat the steps; from the
  second release the tag publishes.
- A version can be published once: "that specific name and version combination can never be used again", also after an unpublish
  ([npm publish](https://docs.npmjs.com/cli/v11/commands/npm-publish)).
- Withdrawing a bad release, in order of preference ([Unpublish policy](https://docs.npmjs.com/policies/unpublish),
  [npm deprecate](https://docs.npmjs.com/cli/v11/commands/npm-deprecate)):
  1. Publish the fix as a new version, then deprecate the bad one. It stays installable, and every install prints your message:

     ```sh
     npm deprecate bartmachine@2.3.0 "wrong results in ...; use 2.3.1"
     npm deprecate bartmachine@2.3.0 ""          # takes the deprecation back
     ```
  2. Unpublish, only for what must not stay public. Within 72 hours of publishing it is allowed if no other public package depends on it; after
     72 hours only if, in addition, the package had fewer than 300 downloads in the last week and has a single owner:

     ```sh
     npm unpublish bartmachine@2.3.0
     ```

     It cannot be undone. `npm unpublish bartmachine --force` removes every version; after that no version can be published under the name for
     24 hours.
- If a token or another secret was in the tarball, change the secret first: unpublishing does not recall copies already downloaded.
