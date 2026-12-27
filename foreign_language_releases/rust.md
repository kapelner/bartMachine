# Releasing the Rust crates (`bartmachine-sys`, `bartmachine`) to crates.io

Part of [Releasing bartMachine for other languages](README.md), whose rules apply to every language.

## Start here

```sh
foreign_language_releases/ready_releases.sh --check rust
```

It copies the engine into `rust/bartmachine-sys/engine/`, runs `cargo test --all-features` and `cargo publish --dry-run -p bartmachine-sys
--allow-dirty` (under `--check`), and leaves `bartmachine-sys-X.Y.Z.crate` (from `cargo package`) in
`foreign_language_releases/temp_install/rust/out/`. `cargo publish` packs the crate again from `rust/` rather than uploading that file, but the
engine the script copied is what it packs. The script makes nothing for `bartmachine`, which cannot be packaged before `bartmachine-sys` of the
same version is on crates.io. Every step below assumes the script ran cleanly on the release commit (versions set, entries added to the
`CHANGELOG.md` files, committed, clean `git status`).

## Release, step by step

1. First release only: log in at <https://crates.io> with GitHub, confirm the e-mail address, create a token with the scopes `publish-new` and
   `publish-update`, and run `cargo login` ("Once" below). Check that both names are still free
   (`https://index.crates.io/ba/rt/bartmachine` and `.../bartmachine-sys` answer 404). Create the environment `crates-io` in the repository
   settings on GitHub.
2. Look at what docs.rs will show (the script does not build the documentation):
   ```sh
   cd rust
   cargo doc --all-features --no-deps
   ```
3. First release only, by hand (crates.io can set up trusted publishing only for a crate that exists): publish `bartmachine-sys`, then
   `bartmachine`, from `rust/`, then set up trusted publishing for each of the two crates ("Once" below):
   ```sh
   cargo publish -p bartmachine-sys --allow-dirty
   cargo publish --dry-run -p bartmachine          # works only when bartmachine-sys of that version is on crates.io
   cargo publish -p bartmachine
   cd ..
   ```
4. Tag and push the tag: `foreign_language_releases/tag_release.sh X.Y.Z rust` (`--dry-run` first). The tag `rust-vX.Y.Z` starts
   `.github/workflows/release-rust.yml`, which
   - checks that the tag is `rust-v` + the version of `rust/Cargo.toml`, that `bartmachine` asks for `bartmachine-sys` of that version, that its
     major.minor is `bartMachine/DESCRIPTION`'s and that `rust/CHANGELOG.md` mentions it;
   - vendors the engine and runs `cargo package --workspace` (both crates, each built from its packaged sources);
   - unpacks the two `.crate` files into a workspace of their own (`bartmachine-sys` patched in from its `.crate`), adds the reference tests
     of the repository (`tests/reference.rs`, `wrappers.rs`, `multiclass.rs`, which the crate leaves out) and runs them on Linux, macOS and
     Windows;
   - then, after the approval of the environment `crates-io` if you gave it a reviewer, checks that `cargo publish` packs the same files,
     publishes `bartmachine-sys`, then `bartmachine` by trusted publishing (a crate already on crates.io, as after step 3, is skipped), and
     makes the GitHub release of the tag (not marked latest) with the two `.crate` files.
5. Check the docs.rs builds at <https://docs.rs/crate/bartmachine/latest/builds> (and the same for `bartmachine-sys`).
6. First release only: add a second owner (`cargo owner --add <github-handle>`), and revoke the token once trusted publishing has worked.
7. Announce (below).

8. First release only, once the package page is up: add its download badges at the top of the repository's `README.md`,
   after the CRAN download badges, and to the README of the `bartmachine` crate, then check that they show a number, not "package not found":

   ```markdown
   [![crates.io downloads, recent](https://img.shields.io/crates/dr/bartmachine?label=crates.io%20downloads%20(90%20days))](https://crates.io/crates/bartmachine)
   [![crates.io downloads, total](https://img.shields.io/crates/d/bartmachine?label=crates.io%20downloads)](https://crates.io/crates/bartmachine)
   ```

## Explanations

The crates are in `rust/` (a Cargo workspace). `bartmachine-sys` holds the C++ engine and compiles it on the user's machine with the `cc` crate,
so there are **no prebuilt binaries to make**: users need a C++17 compiler. docs.rs builds the documentation by itself after a publish.

### Names

Checked on 2026-12-18: both names are free (`https://index.crates.io/ba/rt/bartmachine` and `.../bartmachine-sys` answer 404). The crate `bart` exists
and is something else. Names are first-come, first-served and cannot be reused, so nothing reserves them until the first publish.

### Once

1. Log in at <https://crates.io> with GitHub (kapelner) and confirm the e-mail address under Account Settings; without it publishing is refused.
2. Create a token at <https://crates.io/settings/tokens> with the scopes `publish-new` and `publish-update`, and run `cargo login` (it is stored in
   `~/.cargo/credentials.toml`). Revoke it after trusted publishing works.
3. Trusted publishing (no token in CI) can be set up only **after** the first release, which must be made by hand: on crates.io, crate → Settings →
   Trusted Publishing → add GitHub: owner `kapelner`, repository `bartMachine`, workflow `release-rust.yml`, environment `crates-io`. It must be
   configured for each of the two crates. `.github/workflows/release-rust.yml` gets a short-lived token with `rust-lang/crates-io-auth-action@v1`
   (`permissions: id-token: write`), which revokes it at the end of the job.
   (Source: <https://blog.rust-lang.org/2025/07/11/crates-io-development-update-2025-07>, RFC 3691 and the action's README; I could not read
   <https://crates.io/docs/trusted-publishing> itself, which needs JavaScript.) `languages.yml` also runs `cargo publish --workspace --dry-run`
   on changes to `rust/`.
4. The environment `crates-io` in the repository settings on GitHub, with yourself as a required reviewer: a published version can never be
   deleted.

### What the script does, and the details of publishing

- The engine's sources (`python3 bindings/vendor.py rust/bartmachine-sys/engine`) are git-ignored, but in the crate through `include`. The
  script leaves them in `rust/bartmachine-sys/engine/`, where the `cargo publish` of step 3 finds them.
- Versions: `[workspace.package] version` in `rust/Cargo.toml`, and the version of the dependency `bartmachine-sys` in `rust/bartmachine/Cargo.toml`.
- `cargo test --all-features` compares the reference models exactly. `cargo publish --dry-run` packs, unpacks and compiles the packed crate, so a
  clean dry run also shows that `engine/` (about 500 files) is in it; `cargo package --list -p bartmachine-sys --allow-dirty` lists the files.
- `--allow-dirty` is needed for `bartmachine-sys` only, because `engine/` is not committed. Run it in a clean checkout so nothing else differs.
  (Verified here: see "Checked on this machine" below.)
- `cargo publish --workspace` (Cargo 1.90 and later; present in the Cargo 1.93 used here) publishes both in the right order in one command; the
  steps above show the order explicitly.
- The `.crate` file may be 10 MB at most (<https://doc.rust-lang.org/cargo/reference/publishing.html>). `bartmachine-sys` is about 1 MB packed.
- `license = "MIT AND MPL-2.0 AND BSL-1.0 AND CC0-1.0 AND BSD-3-Clause AND Apache-2.0 AND Bitstream-Vera"` of `bartmachine-sys` names the vendored headers of Eigen, Boost and xoshiro and the font of the plots too (`engine/LICENSES`).
- The tests of `bartmachine` need `bindings/reference`, which is not in the crate, so `/tests` is left out of the package. `cargo publish` verifies
  by building, not by testing; `release-rust.yml` adds the reference tests to the unpacked crate and runs them before it publishes.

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
- `cargo yank --version 2.3.1 bartmachine` hides a broken version from new resolutions; projects with a `Cargo.lock` keep working;
  `cargo yank --version 2.3.1 --undo bartmachine` reverses it. A yank removes no code: a leaked secret must be revoked, not yanked.
- Version rules: both crates carry the engine's major.minor (DESCRIPTION's, written by `scripts/sync_version.py`): 2.3.x holds the engine of
  bartMachine 2.3, a new engine that only adds may be a patch release of both crates (README.md, "Versions"), and the patch number is their own. `bartmachine` pins `bartmachine-sys` by
  `version = "2.3.0"` (caret), so a breaking `-sys` release needs a new `bartmachine` too. `links = "bart"` allows one version of `bartmachine-sys` per program.
- Add `cargo owner --add <github-handle>` for a second maintainer (crates.io recommends at least two).

### Checked on this machine / not checked

See `rust/TESTED.md`. Not done anywhere: an actual publish; the run of `release-rust.yml` on GitHub. Its test of the packaged crates (the two
`.crate` files unpacked, the workspace with the `[patch]`, the three reference tests added) was run on this machine on 2026-12-22 and passed,
and a second `cargo package` of the same tree gave byte-identical `.crate` files.
