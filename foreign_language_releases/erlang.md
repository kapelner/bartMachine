# Releasing the Erlang application `bartmachine` to Hex

Part of [Releasing bartMachine for other languages](README.md), whose rules apply to every language.

## Start here

```sh
foreign_language_releases/ready_releases.sh --check erlang
```

It copies the engine's sources into `erlang/c_src/engine`, runs `rebar3 eunit` (the reference models, exactly), and leaves the Hex tarball
that `rebar3 hex build` makes, `temp_install/erlang/out/bartmachine-X.Y.Z.tar`, to look through. Every step below assumes the script ran
cleanly on the release commit (version in `src/bartmachine.app.src`, a line in `CHANGELOG.md`, clean `git status`). The publishing is done by
`.github/workflows/release-erlang.yml`, started by the tag `erlang-vX.Y.Z`.

## Release, step by step

1. First release only: an account at <https://hex.pm/signup>, e-mail confirmed, two-factor authentication on; an API key in the repository
   secret `HEX_API_KEY`, and the environment `hex` (see "Accounts and keys").
2. Check the tarball's file list: `tar -xOf temp_install/erlang/out/bartmachine-*.tar contents.tar.gz | tar -tzf - | less`. `c_src/engine`
   must be in it (about 500 files), `c_src/obj` and `priv` must not.
3. Look at the documentation as hexdocs.pm will show it:

   ```sh
   cd erlang
   rebar3 ex_doc                                        # then open doc/index.html
   ```

4. Tag and push the tag: `foreign_language_releases/tag_release.sh X.Y.Z erlang` (`--dry-run` first). The tag `erlang-vX.Y.Z` starts
   `.github/workflows/release-erlang.yml`, which
   - checks that the tag is `erlang-v` + the `vsn` of `src/bartmachine.app.src`, that its major.minor is `bartMachine/DESCRIPTION`'s and that
     `CHANGELOG.md` mentions it;
   - vendors the engine, runs `rebar3 hex build` and checks the package's files (the engine in, no build products);
   - unpacks what Hex would get into a folder of its own, adds the reference tests of the repository (`bartmachine_tests`,
     `bartmachine_wrappers_tests`, `bartmachine_multiclass_tests`) and runs `rebar3 eunit` there (compiling the NIF from the package) on
     Linux and macOS;
   - then, after the approval of the environment `hex` if you gave it a reviewer, checks that a new `rebar3 hex build` has the same files,
     runs `rebar3 hex publish --repo hexpm --yes` with `HEX_API_KEY` (the package and its documentation), and makes the GitHub release of
     the tag (not marked latest) with the package attached.

   By hand instead, if the workflow cannot publish: `rebar3 hex user auth` once, then `rebar3 hex publish` in `erlang/` of the release commit
   after the script (it needs the `c_src/engine` the script left there; it shows the files and the metadata and asks before it uploads).

5. Check the package page <https://hex.pm/packages/bartmachine> and the documentation <https://hexdocs.pm/bartmachine>.

6. Check the install from a new project: `rebar3 new lib try && cd try`, `{deps, [bartmachine]}.` in its `rebar.config`, `rebar3 shell`; and
   from Elixir: `mix new try`, `{:bartmachine, "~> 2.3"}`, `iex -S mix`. A mistake found here can still be replaced within 60 minutes (24 hours
   after the very first release): see "Later releases".
7. Announce (see "Announcing").

8. First release only, once the package page is up: add its download badges at the top of the repository's `README.md`,
   after the CRAN download badges, and to `erlang/README.md`, then check that they show a number, not "package not found":

   ```markdown
   [![Hex downloads per week](https://img.shields.io/hexpm/dw/bartmachine?label=Hex%20downloads%2Fweek)](https://hex.pm/packages/bartmachine)
   [![Hex downloads, total](https://img.shields.io/hexpm/dt/bartmachine?label=Hex%20downloads)](https://hex.pm/packages/bartmachine)
   ```

## Explanations

### The package

The application is in `erlang/`. It is a NIF that is compiled on the user's machine (`c_src/Makefile`, run by a rebar3 hook), so there are **no
prebuilt binaries**: users need `make` and a C++17 compiler. Elixir users get it from the same package (`{:bartmachine, "~> 2.3"}`).

Checked on 2026-12-18: `https://hex.pm/api/packages/bartmachine` answers 404, so the name is free. Hex has no reservations; the first publish
takes it.

### Accounts and keys

1. An account at <https://hex.pm/signup> (user name, e-mail, password); confirm the e-mail. Turn on two-factor authentication in the dashboard.
2. The plugins are in `rebar.config` already (`{project_plugins, [rebar3_ex_doc, rebar3_hex]}`); the Hex documentation puts `rebar3_hex` in
   `~/.config/rebar3/rebar.config` instead, which works as well. The script fetches `rebar3_hex` from hex.pm the first time.
3. `rebar3 hex user auth` asks for the user name and password and for a local password that protects the stored key.
4. For CI, a key instead: `rebar3 hex user key generate` (or the dashboard, Keys) with write access to the API, stored as the repository (or
   environment `hex`) secret `HEX_API_KEY`; `release-erlang.yml` publishes with it. A key can create a package, so the first release can
   come from the workflow too. Hex also offers "workload identity" (OIDC, no stored key) for GitHub Actions, but a workload identity cannot
   create a public package ([rebar3_hex publish](https://rebar3-hex.hexdocs.pm/rebar3_hex_publish.html)); after the first release the key
   could be replaced by one (not done: the workflow uses the key).
5. The environment `hex` in the repository settings on GitHub, with yourself as a required reviewer: after 60 minutes (24 hours after the
   first release) a version can only be retired.

### What the script does, and what it leaves

- The engine's sources go to `c_src/engine` (`bindings/vendor.py`): git-ignored, but in the package through `files` in the `.app.src`.
- `rebar3 hex build` is the dry run: it writes the tarball that `publish` would upload, without publishing. The script copies it to
  `temp_install/erlang/out/`. The old instruction to `rm -rf c_src/obj priv _build` first is not needed for the package's content:
  `exclude_patterns` in the `.app.src` leaves out `c_src/obj`, and `priv` and `_build` are not in `files`; the file list in step 2 is the check.
- It does not run `rebar3 ex_doc`, so step 3 stays.

### Metadata and documentation

- The metadata that Hex requires are in `src/bartmachine.app.src`: `description`, `licenses` (SPDX: `MIT`, and those of the headers in `c_src/engine`), `links`, `files`.
  (<https://hex.pm/docs/rebar3-publish>)
- Dependencies must be Hex packages; there are none.
- The documentation goes to <https://hexdocs.pm/bartmachine> with the publish (`{hex, [{doc, ex_doc}]}`); `rebar3 hex docs` publishes it alone.
- Mix builds rebar3 dependencies with its own rebar3; the hook needs `make` on the PATH.

### What is checked, and by whom

Nobody reviews a package. Hex checks the metadata and that the version is new.

### Later releases, and withdrawing one

- Versions follow the engine: 2.3.x holds the engine of bartMachine 2.3 (DESCRIPTION's major.minor), and the patch number is the package's own.
  Elixir's `~> 2.3` allows 2.3 and later 2.x; a new engine raises the minor number of every package.
- A published version can be **replaced or reverted only for 60 minutes** after publishing, or for 24 hours after the package's very first
  release: `rebar3 hex publish --replace`, `rebar3 hex publish --revert 2.3.1` (reverting the only version deletes the package).
  (<https://hex.pm/docs/faq>)
- After that the repository is immutable. A bad version is **retired**: `rebar3 hex retire bartmachine 2.3.1 invalid --message "predictions wrong
  for ..."` (reasons: `renamed`, `deprecated`, `security`, `invalid`, `other`); it stays downloadable, users get a warning, and the web page marks
  it. `rebar3 hex retire bartmachine 2.3.1 --unretire` undoes it. (The command's exact arguments are from the rebar3_hex documentation as I remember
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

Checked here: `rebar3 eunit` on Erlang/OTP 27 (`erlang/TESTED.md`). Not done when this was written: `rebar3 hex build` and `publish` (the plugin
could not be fetched through this machine's proxy), `rebar3 ex_doc`, any use from Elixir or Mix, macOS, the BSDs, Windows (the Makefile has no
Windows part). The script now runs `rebar3 hex build`; whether it has succeeded on this machine is not recorded here.
