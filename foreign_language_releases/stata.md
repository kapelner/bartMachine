# Releasing the Stata commands `bartmachine`

Part of [Releasing bartMachine for other languages](README.md), whose rules apply to every language.

## Start here

```sh
foreign_language_releases/ready_releases.sh --check stata
```

It builds the plugin for this computer and leaves two things in `temp_install/stata/out/`: `net/`, the folder that `net install` reads (`stata.toc`,
`bartmachine.pkg`, every file the `.pkg` lists and this computer's plugin), and `bartmachine.zip`, the zip for SSC. With `--check` it runs
`stata/tests` with that plugin, and installs `net/` in Stata where there is one. Every step below assumes the script ran cleanly on the release
commit, with a clean `git status`.

## Release, step by step

### Before the release commit

1. `scripts/sync_version.py` writes the version into every file; change `d Distribution-Date: yyyymmdd` in `stata/bartmachine.pkg` and `CHANGELOG.md` by
   hand. Commit, then run the script (above).

### The beta from GitHub (now)

2. Try the release: start `release-stata.yml` by hand on the release commit (`gh workflow run release-stata.yml --ref <branch>`). It builds the plugin for
   the four platforms, runs `stata/tests` with each, and publishes nothing. Download its artifact `stata-net`, the folder users will install from,
   and install it in a Stata: `net install bartmachine, from("<that folder>") replace`, `bart_machine_build_info`, `do bartmachine_example.do`.
3. Tag and push. The prefix `stata-` keeps the tag apart from the R package's `v...` tags.

   ```sh
   git status --short            # must print nothing
   git tag -a stata-v2.3.0-beta -m "bartmachine 2.3.0-beta for Stata, run in StataNow 19.5 MP on Linux"
   git push origin stata-v2.3.0-beta
   ```

   The workflow runs again and, as it was started by a tag, puts the folder on the branch `stata-net` (one commit, the latest release only) and, as a
   zip, on a GitHub release.
4. In a Stata: `net install bartmachine, from("https://raw.githubusercontent.com/kapelner/bartMachine/stata-net/") replace`, then `bart_machine_build_info`.
5. First release only: register on Statalist (see "Accounts").
6. Announce the beta on Statalist and in the repository's README, with the install commands of "The commands users get" (see "Announcing the
   beta").

### SSC (later)

7. The tests pass in Stata 19.5 on Linux and on Windows (see "A. Runs in Stata"); repeat them if the package changed, and fix what they show, as further
   betas. Then drop "beta": version `2.3.0`, written into the files as in step 1, committed, and the script run
   again. Stata 14 to 18 and macOS are not required: the package says that they are untested.
8. Tag `stata-v2.3.0` and check the raw URLs as in steps 3 and 4.
9. E-mail `temp_install/stata/out/bartmachine.zip` to SSC's maintainer, marked as **new** (later **revised**), with the package name, title
   line and description, and ask for one plugin per platform (see "B. The e-mail to SSC's maintainer").
10. When the maintainer writes that the archive was updated, check `ssc describe bartmachine`, `ssc install bartmachine` and `ssc new`, then
    announce on Statalist.

11. First release only, once the package is published: its download badge. Set `stata.repec_handle` in `scripts/badges/counts.json` to the
    package's RePEc handle (`RePEc:boc:bocode:sNNNNNN`, on its IDEAS page; replace HANDLE in the link below with its last part), commit it
    to `master` and start `download-badges.yml` by hand (`gh workflow run download-badges.yml`). Once the file `stata.json` is on the branch
    `badges`, add the badge at the top of the repository's `README.md`, after the CRAN download badges, and to `stata/README.md`, and check
    that it shows a number:

    ```markdown
    [![SSC downloads](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fkapelner%2FbartMachine%2Fbadges%2Fstata.json)](https://ideas.repec.org/c/boc/bocode/HANDLE.html)
    ```

## Explanations

Notes for the maintainer. Package: `stata/` in kapelner/bartMachine: `bart_machine.ado` and postestimation commands, `.sthlp` help files,
`stata.toc` and `bartmachine.pkg`. The engine is in a plugin, `stata/plugin/` (Stata 14.1 or later).

The project has one Stata, StataNow 19.5 on Linux and Windows, where all tests pass. The release has two parts:

- **Part 1, now:** a beta, version `2.3.0-beta`, installed with `net install` from GitHub, announced on Statalist as run in one Stata only (19.5 MP on
  Linux and Windows).
- **Part 2, later:** the submission to SSC, and then a Stata Journal article.

Stata 14 to 18 and macOS stay untested (decided by the maintainer on 2026-12-22); the package's files and the announcements say so.

Everything below was checked against the linked pages on 2026-12-18 unless a sentence is marked "(not checked)" or
"(could not verify: ...)". No Stata command below was run.

### Part 1. The beta release from GitHub

#### Accounts

- **GitHub:** nothing new. The repository is public, and `net install` reads the files over HTTPS without an account.
- **Statalist** (https://www.statalist.org): register on the forum to announce. Its FAQ (https://www.statalist.org/forums/help) asks members to
  register with their full real name (could not verify: the page refused automated requests with HTTP 403 on 2026-12-18; an archived post of
  2013 says the same).
- No registry is involved in the beta, so there is no two-factor authentication and there are no owner settings beyond those of the GitHub
  repository.

#### Is the name free?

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
free, not only the package name. The check in Stata that the SSC page prescribes is in Part 2.

#### Prebuilt binaries

One plugin per platform, built by `scripts/build_stata_plugin.sh` in `release-stata.yml`: Windows and Linux on x86-64, macOS on Apple Silicon and
Intel (Stata runs on no other). They are in no branch but `stata-net`. The `g` lines of `bartmachine.pkg` say which file belongs to which platform
([help usersite](https://www.stata.com/help.cgi?usersite)); each is installed as `bartmachine.plugin`, and the `h` line refuses the installation where there
is none. `WIN64A` and `WIN64` are the names of 64-bit Windows in older and newer Stata.

Not signed: on macOS Gatekeeper may stop a plugin that a browser downloaded; whether it stops one that Stata's `net install` wrote was not checked
(nobody has tried a Mac yet). Signing needs an Apple developer account.

#### Trusted publishing or tokens

Neither exists. `net install` reads whatever is at the URL: the branch `stata-net`, which only `release-stata.yml` writes, with the token of its run.

#### The version, `stata.toc` and `bartmachine.pkg`

The `*! version 2.3.0-beta  18dec2026` first line of an ado-file is a convention that `which` shows (not checked). The format of the two
files ([help usersite](https://www.stata.com/help.cgi?usersite)): in `stata.toc`, a `v` version line, the first `d` line the title, further
`d` lines text, and `p pkgname description`, one line per package; in `bartmachine.pkg`, `d` lines of description and one `f` line per file.
Files with an installable suffix such as `.ado`, `.sthlp`, `.plugin` go to the ado path; other files such as an example `.do` or `.dta` are
ancillary and are fetched with `net get`. The files in `stata/` follow this; a minimal example of each:

```text
v 3
d bartMachine: Bayesian additive regression trees for Stata (2.3.0-beta)
d BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS. Reports: https://github.com/kapelner/bartMachine/issues
p bartmachine Bayesian additive regression trees (BART), with the engine of bartMachine. Version 2.3.0-beta
```

```text
v 3
d bartmachine. Bayesian additive regression trees (BART). Version 2.3.0-beta
d BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS. Reports: https://github.com/kapelner/bartMachine/issues
d Requires Stata 14.1 or later
d Distribution-Date: 20261218
f bart_machine.ado
f bartmachine.sthlp
f bartmachine_p.ado
f bartmachine_example.do
g LINUX64 bartmachine_linux64.plugin bartmachine.plugin
```

`d Distribution-Date: yyyymmdd` is what `ado update` compares to decide whether a user's copy is out of date
([help ado update](https://www.stata.com/help.cgi?ado+update)). Change it at every release. The real `.pkg` lists every ado-file and help
file, the two do-files and the plugins.

`net install` takes at most 100 files (measured in StataNow 19.5; more fail with "package file too long", r(640)): the `f` lines, with the licenses' help
file that `scripts/place_stata_package.sh` adds, and the plugin of the user's computer. The package has 99. A command needs an ado file of its own, and
`help <command>` a help file of its own. That script and `stata/tests/test_static.py` fail above 100.

The script's check that every listed file exists replaces the old by-hand loop; looking through `temp_install/stata/out/net/` (step 2) is
the check that nothing is left out.

#### The commands users get

In Stata:

```stata
net install bartmachine, from("https://raw.githubusercontent.com/kapelner/bartMachine/stata-net/") replace
net get bartmachine, from("https://raw.githubusercontent.com/kapelner/bartMachine/stata-net/")
bart_machine_build_info
```

`net install pkgname [, all replace force from(directory_or_url)]` and `net get` are from
[help net](https://www.stata.com/help.cgi?net). `net` needs only a URL under which `stata.toc` and the files are served; that
raw.githubusercontent.com works for this is common practice and not a statement of Stata's documentation (not checked).

#### Dry run

Step 2: the workflow by hand, and its artifact installed from a local folder; `from()` accepts a directory.

#### Review

Nobody reviews a `net install` from GitHub, and the authors have run this beta in one Stata only. That is the reason for the wording in the
`.toc` and `.pkg` files and in the announcement. The reviews that exist are in Part 2.

#### Announcing the beta

1. **Statalist**, forum "General": one post, as a beta run in one Stata only. It should contain:
   - what the commands do, in two sentences, and that they need Stata 14.1 or later and nothing else;
   - the statement "this beta runs in StataNow 19.5 MP on Linux and Windows, where its test suite passes; it has not yet been tried in Stata 14 to 18
     or on macOS";
   - the install steps, in CODE delimiters: the lines of "The commands users get";
   - where to report problems: https://github.com/kapelner/bartMachine/issues.

   Statalist's FAQ could not be read (HTTP 403, see "Accounts"), so whether it has a rule on announcing beta software: could not verify.
   A search result quotes the FAQ (revised 11 April 2025) as asking posters to say where community-contributed commands come from; the post
   does that by giving the GitHub URL.
2. The repository's README: the same commands and the same statement.
3. Not yet: SSC (and with it `ssc new`), the Stata Journal.

#### Later beta versions and withdrawing a bad one

- A new beta: new version (`2.3.0-beta.2` or `2.3.1-beta`), a new `Distribution-Date`, the script, a new tag, the checks of step 4, and a
  reply in the Statalist thread with the new install line.
- Users update with `ado update bartmachine, update` or by repeating `net install ..., replace`, and restart Stata: the plugin in memory stays that of
  before (the commands say so).
- Withdrawing a bad beta: publish the fix under a new tag, which replaces the files on `stata-net`. Do not move or delete a tag that was announced. Copies
  already installed stay on users' machines until they update.

### Part 2. Before SSC

Do these in order. None of it has a date.

#### A. Runs in Stata, and the fixes

**Done in StataNow 19.5 MP on Linux (2026-12-19).** `python stata/tests/run_in_stata.py` (from a checkout) installs the package with `net install` into a scratch folder (its own `PLUS` and `PERSONAL`, so
nothing goes into the user's ado folders), turns `set varabbrev off` (SSC requires that programs
work with variable abbreviation off), and runs `stata/tests/stata_*.do` in batch mode: every command, the reference models exactly (bytes,
predictions, R's summary), the models built on the fits, every help file through `translate`, `bartmachine_example.do` and
`bartmachine_vignette.do` with its numbers compared with R's. All six tests passed; the two bugs it found were in the vignette do-file (data
imported as floats, and the names `import delimited` gives to `ph.ecog`), fixed. `stata/TESTED.md` has the details.

**Done in StataNow/MP 19.5 for Windows (2026-12-26)**, with the same do-files and checks but without the runner (`stata/TESTED.md`, "Run in Stata for Windows").

On Windows the runner works with a Python for Windows (`py -3.13 stata\tests\run_in_stata.py --keep`), the plugin of `release-stata.yml` and the wheel
of `release-python.yml`; `stata/TESTED.md` ("Running them in Stata for Windows") has the steps. That part of the runner is written from Stata's manuals and has not
run on Windows yet.

Still to do before SSC: the package as a user installs it, without a checkout:

```stata
net install bartmachine, from("/full/path/to/net") replace
net get bartmachine, from("/full/path/to/net")
set varabbrev off
which bartmachine
help bartmachine
do bartmachine_example.do
```

and the name check that the [SSC submission page](http://repec.org/bocode/s/sscsubmit.html) prescribes (it needs the network); each command
must fail or find only your own file:

```stata
which bart_machine
which bartmachine.class
ssc type bart_machine.ado
```

Fix what the runs show, release the fixes as further betas (Part 1), and repeat until the tests pass on Windows and Linux. Then drop "beta":
version `2.3.0`, and update the sentence on what was tried in `stata.toc`, `bartmachine.pkg`, `bartmachine_example.do` and `stata/TESTED.md`; it keeps
saying that Stata 14 to 18 and macOS are untested.

#### B. The e-mail to SSC's maintainer

SSC (Statistical Software Components, the "Boston College archive", maintained by Christopher F. Baum) has no account and no upload form:
submission is by e-mail, to the address at the top of the [SSC submission page](http://repec.org/bocode/s/sscsubmit.html) (revision of
2 May 2022). From that page:

1. Requirements: unique lower-case file names that are not reserved words; a `version` statement in every ado-file naming the lowest Stata
   version it runs on; help files as `.sthlp`; the test with `set varabbrev off`.
2. The zip holds the ado-files, the help files, the example do-files and the four plugins under the names of `bartmachine.pkg` (take them from the
   artifact `stata-net` of the release: the script's zip has only this computer's), and leaves out `stata.toc` and the `.pkg` file: "It is not
   necessary nor desirable to generate a Stata-format package (.pkg) file", SSC generates its own. Ask the maintainer for the `g` lines of
   `stata/bartmachine.pkg`, which install one plugin per platform as `bartmachine.plugin`; other packages of the archive with plugins have them.
3. The e-mail says that the materials are **new** (later: **revised**), and gives the package name `bartmachine`, the title line and a
   description of its functionality (the abstract shown by `ssc describe` and in web listings). Add the authors with affiliations and keywords
   (not asked for on the page, but shown in SSC listings: not checked). The page asks you to name other SSC packages yours depends on: none.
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
