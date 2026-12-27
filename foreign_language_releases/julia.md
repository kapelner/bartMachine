# Releasing `BartMachine.jl` to Julia's General registry, and its binaries through Yggdrasil

Part of [Releasing bartMachine for other languages](README.md), whose rules apply to every language.

## Start here

```sh
foreign_language_releases/ready_releases.sh --check julia
```

The script compiles nothing for Julia: the General registry takes `BartMachine` from the repository, and Yggdrasil builds `bartmachine_jll`. It
leaves the recipe for Yggdrasil in `temp_install/julia/out/build_tarballs.jl`, with the hash of the commit that is checked out. With `--check` it runs `Pkg.test()` in `julia/`. Until step 4 below that tests against the stand-in for the JLL in `julia/dev/`, which uses the library
in `julia/dev/lib/`; the script does not rebuild it, so run `julia julia/dev/build.jl` first for the tests to use the release commit's engine.
The steps start directly.

### To do for the first release (as of 2026-12-23)

The maintainer's part, in this order; the step numbers are those of "Release, step by step" below.

1. Push the release commit, then run `foreign_language_releases/ready_releases.sh julia` on it with a clean `git status` (step 1). The commit must
   have `bindings/LICENSES`, which the recipe installs.
2. Open the Yggdrasil pull request with the recipe that it leaves (step 3).
3. Install the Registrator app, and add the deploy key and its `DOCUMENTER_KEY` secret (step 5). The repository has neither the key nor the secret
   yet, and TagBot and the manual's deployment both need them.

`julia-tagbot.yml` and the step of `pkgdown.yaml` that adds the manual to the site run only from `master`, so they have not run on GitHub yet: watch their
first runs.

## Release, step by step

Two things are released, in this order: the binaries (`bartmachine_jll`, made by BinaryBuilder on Yggdrasil's servers) and then the package
(`BartMachine`, in `julia/`), which depends on them.

1. Check out the released commit, pushed to GitHub, with a clean `git status`, and run `foreign_language_releases/ready_releases.sh julia`: it
   writes the recipe with that commit's hash to `temp_install/julia/out/build_tarballs.jl`, and stops if `version` in
   `julia/yggdrasil/build_tarballs.jl` is not the engine's. (The file in the repository keeps an older hash: a commit cannot hold its own.)
2. Do not build the recipe here: Yggdrasil's servers build it for every platform in the pull request ("No local builds of the recipe" below).
3. Fork <https://github.com/JuliaPackaging/Yggdrasil>, copy the recipe of step 1 to `B/bartmachine/build_tarballs.jl` on a fresh branch (not the fork's
   default branch), and open a pull request titled `[bartmachine] New recipe, v2.3.0` (the engine's version, as `version` in the recipe; for
   later engine versions, a pull request that changes version and commit hash). Answer the reviewers until it is merged; `bartmachine_jll` is
   then registered in General by itself.
4. In `julia/Project.toml` delete the `[sources]` section, and delete `julia/dev/` (the stand-in) and the git-ignored `julia/Manifest.toml`,
   which records the stand-in's path. Set `[compat] bartmachine_jll` to the engine version the JLL has. Test against the real JLL and commit:

   ```sh
   julia --project=julia -e 'using Pkg; Pkg.test()'
   ```
5. First release only: install the Registrator GitHub app on `kapelner/bartMachine`, and make the documentation's deploy key: the public key of
   `DocumenterTools.genkeys(user = "kapelner", repo = "bartMachine")` as a deploy key with write access, the private one as the secret
   `DOCUMENTER_KEY`.
6. Comment on the commit to release (on the default branch; another needs `branch=`). It must not change a file in `.github/workflows/`, so not the
   merge of the version branch into `master`, but a later commit, such as that of step 4: GitHub refuses TagBot's release of a commit that does
   ("Tags and releases: TagBot" below).

   ```
   @JuliaRegistrator register subdir=julia

   Release notes:

   First release: BART for regression and classification, ...
   ```
7. Watch the pull request Registrator opens in <https://github.com/JuliaRegistries/General>: a new package waits 3 days, a new version 15
   minutes. First release only: ask there (and in `#pkg-registration` on the Julia Slack) for the manual merge that the repository URL rule
   needs ("Registry rules" below).
8. After the merge, TagBot (`julia-tagbot.yml`) creates the tag `BartMachine-vX.Y.Z` and a GitHub release, and the tag starts `julia-docs.yml`,
   which deploys the manual. Check both.
9. Announce ("Announcing" below).

10. First release only, once the package is published: its download badge. Nothing to set: `scripts/badges/counts.json` already has the
    package's UUID, and the weekly `download-badges.yml` finds it in the package servers' logs once it is registered. Once the file
    `julia.json` is on the branch `badges`, add the badge at the top of the repository's `README.md`, after the CRAN download badges, and to
    `julia/README.md`, and check that it shows a number:

    ```markdown
    [![Julia downloads](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fkapelner%2FbartMachine%2Fbadges%2Fjulia.json)](https://juliahub.com/ui/Packages/General/BartMachine)
    ```

## Explanations

### The name

Checked on 2026-12-18 in `Registry.toml` of General: there is no `BartMachine`; the nearest names are `BartIO` and `BART_jll` (far enough for the
automatic name check).

### What the script does for Julia

Nothing is built: there is no artifact to upload. `ready_releases.sh --check julia` runs `julia --project=julia -e 'using Pkg; Pkg.test()'` with
its own depot (`temp_install/.cache/julia`), holding a compute slot. While `julia/Project.toml` has the `[sources]` section, `bartmachine_jll` is
the stand-in in `julia/dev/bartmachine_jll`, which has no binaries and points to the library `julia/dev/build.jl` compiles (it copies the engine
with `bindings/vendor.py` and builds it with CMake; it needs python3 with R's RcppEigen, BH and dqrng or `BART_INCLUDE_DIRS`, CMake and a C++17
compiler).

### The binaries: Yggdrasil

The engine must be reachable at a commit: the recipe names a commit of `kapelner/bartMachine` by its hash (it has a placeholder of zeros now, and
says "NOT RUN YET").

Their CI builds it for every platform (Linux glibc and musl on x86-64, i686, aarch64, armv6l/7l, ppc64le, riscv64; macOS x86-64 and arm64;
Windows; FreeBSD), each with both C++ string ABIs. Reviewers check: sources pinned by hash, the license installed (`install_license`), no "Linked
library ... could not be resolved" in the audit, the oldest GCC that works (`preferred_gcc_version`; C++17 needs 8 or so; they ask to avoid 11+),
and `julia_compat`. On merge, the JLL package `bartmachine_jll` is created at `JuliaBinaryWrappers/bartmachine_jll.jl` and registered in General
by itself (JLL registrations wait 15 minutes).

The UUID of `bartmachine_jll` is fixed by its name (BinaryBuilder derives it): `3513d0db-115a-5979-9504-ad8b877d5bef`, which `julia/Project.toml`
already has. If Yggdrasil's maintainers want another name (they usually keep upstream's spelling, which would be `bartMachine`), the UUID changes:
compute it as `julia/yggdrasil/README.md` shows and change `Project.toml` and `src/BartMachine.jl`.

Every later engine version needs a new Yggdrasil pull request (version and commit hash), before the Julia package that needs it.

`[compat] bartmachine_jll` in `julia/Project.toml` is `"2.3"`, which fits the recipe's `version`, 2.3.0. If the JLL is registered with another version, set it to that.

### No local builds of the recipe

The maintainer's decision, 2026-12-23: the recipe is not built on this machine any more, since BinaryBuilder downloads about 20 GB of toolchains and
Yggdrasil's servers build every platform anyway. An error shows in the checks of the pull request there; fix the recipe and push again. The last local
build was of 84a3c1d (`julia/yggdrasil/README.md`).

### Registry rules

Rules that the automatic merge checks (<https://juliaregistries.github.io/RegistryCI.jl/stable/guidelines/>): the name is an identifier starting
with a capital, at least 5 characters, no "julia", not ending in "jl", not within Damerau-Levenshtein distance 3 of an existing name; every
dependency and `julia` have an upper-bounded `[compat]` entry (they have; JLLs are exempt); version without pre-release; the package installs and
loads; an OSI license **in the package's own directory**: for a subdirectory package a copy, not a link (`julia/LICENSE` is one).

One rule fails and needs a human: "Repo URL must end with `/PackageName.jl.git`". The repository is `bartMachine.git`. Either ask in the
registration pull request (and in `#pkg-registration` on the Julia Slack) for a manual merge, which is given for subdirectory packages of
multi-language repositories, or mirror `julia/` into a repository `kapelner/BartMachine.jl` (a `git subtree split`) and register that. I could not
check which the maintainers prefer today.

Registering is done by Registrator (<https://github.com/JuliaRegistries/Registrator.jl>). People do comment on names and on missing
documentation during the waiting period.

### Tags and releases: TagBot

`.github/workflows/julia-tagbot.yml` (TagBot's `example.yml`) runs TagBot with

```yaml
        with:
          token: ${{ secrets.GITHUB_TOKEN }}
          subdir: julia
          ssh: ${{ secrets.DOCUMENTER_KEY }}   # so that the tag starts the documentation build (a tag pushed with GITHUB_TOKEN starts no workflow)
```

TagBot then creates the tag `BartMachine-vX.Y.Z` and a GitHub release after the registration is merged. If the tagged commit changes a workflow
file, `GITHUB_TOKEN` may not make the release (the tag, pushed with the deploy key, still works); TagBot then opens an issue that says how to make
it by hand, for which the workflow has `issues: write`. This is one of the tag exceptions in
[README.md](README.md): no `julia-vX.Y.Z` tag is made by hand.

### Documentation

`julia/docs/make.jl` builds the Documenter site and deploys it with `deploydocs(dirname = "julia", tag_prefix = "BartMachine-", ...)`;
`.github/workflows/julia-docs.yml` runs it. It needs the deploy key (`DocumenterTools.genkeys`: the public key as a deploy key with write access,
the private one as the secret `DOCUMENTER_KEY`). The R package's pkgdown site already uses `gh-pages`, hence the subdirectory `julia`, so the two
do not overwrite each other. GitHub Pages of this repository is built by a workflow and does not serve the branch `gh-pages`: the step "Add the Julia manual" of
`pkgdown.yaml` takes the folder `julia/` of that branch into the site, at <site>/julia/, and `julia-docs.yml` starts `pkgdown.yaml` after each deployment.
The deployment has not run yet.

### Later releases, and withdrawing one

- Raise `version` in `Project.toml`, comment `@JuliaRegistrator register subdir=julia` again. Versions must be the next patch, minor or major
  (2.3.0 to 2.3.1, 2.4.0 or 3.0.0; nothing skipped). A breaking release must say "breaking" in its release notes or the automatic merge refuses.
- Versions follow the engine: 2.3.x holds the engine of bartMachine 2.3 (DESCRIPTION's major.minor); a new engine that only adds may
  keep the minor number (README.md, "Versions"), and the patch number is the package's own (`scripts/sync_version.py` writes `Project.toml`).
- A broken version is **yanked** by a pull request to General that adds `yanked = true` under that version in `B/BartMachine/Versions.toml`; Pkg
  then does not choose it, existing manifests still install it. Release a fixed patch version as well. A version can never be registered again
  with other contents.

### Announcing

<https://discourse.julialang.org> category "Package Announcements" (the usual place; tag `ann`), the `#statistics` and `#machine-learning`
channels of the Julia Slack/Zulip, and JuliaHub indexes the documentation by itself. Julia's ML users ask for an MLJ interface first: the package has one
(`BartRegressor`, `BartClassifier`), which MLJ's `@load` and `models()` find once it is in MLJ's model registry ("MLJ's model registry" below).

### MLJ's model registry

First release only, after `BartMachine` is in General (MLJ's registry installs it from there). Until then, and without it, the models work with MLJ after
`import BartMachine`; what is missing is `@load BartRegressor pkg=BartMachine` and the search by `models()`. The procedure as of 2026-12-24, from the README of
[MLJModels.jl](https://github.com/JuliaAI/MLJModels.jl), which hosts the registry, and the manual of
[MLJModelRegistryTools.jl](https://juliaai.github.io/MLJModelRegistryTools.jl/stable/registry_management_tools/):

1. Either ask: open an issue at <https://github.com/JuliaAI/MLJModels.jl/issues> with a link to `julia/src/mlj.jl` (MLJModelInterface's manual, "How to add models to the MLJ
   model registry"); an administrator reviews the implementation and adds the models. Or prepare the pull request, steps 2 to 5.
2. In a clone of MLJModels.jl, activate the environment `src/registry`, `Pkg.update()`, and keep the output of `Pkg.status(outdated = true)`. Then `Pkg.add("BartMachine")`,
   update again and compare the two: a package that BartMachine holds back is a reason to refuse it, and is mended in `[compat]` of `julia/Project.toml`.
3. In a new session with MLJModelRegistryTools installed:

   ```julia
   using MLJModelRegistryTools
   setpath("MLJModels.jl/src/registry")
   update("BartMachine")     # must return both BartRegressor and BartClassifier
   update()                  # the metadata of all packages, ten minutes or so
   ```
4. Commit the changes of `src/registry` (`Project.toml`, `Metadata.toml`), and open the pull request to MLJModels.jl with the output of `Pkg.status(outdated = true)`.
5. After it is merged, a pull request to [MLJ.jl](https://github.com/JuliaAI/MLJ.jl) that adds the two models to `docs/ModelDescriptors.toml`, for the model browser of its manual.

The registry holds the document strings, traits and hyperparameters. After a release that changes them, `update("BartMachine")` and a pull request again. Then the note on
`@load` in `julia/docs/src/mlj.md` can go.

### Checked / not checked

Checked here: the package's tests on Julia 1.13.5 against a library built on this machine (`julia/TESTED.md`). The recipe was built with
BinaryBuilder for four platforms (`julia/yggdrasil/README.md`). Not done: running the package on any
platform but Linux x86-64, Julia 1.10 (the declared minimum), Registrator, TagBot, deploying the documentation.
