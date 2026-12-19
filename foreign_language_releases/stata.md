# Releasing the Stata commands `bartmachine`

Part of [Releasing bartMachine for other languages](README.md), whose rules apply to every language.

## Start here

```sh
foreign_language_releases/ready_releases.sh --check stata
```

It checks that every file named on an `f` or `F` line of `stata/bartmachine.pkg` exists, and leaves two things in `temp_install/stata/out/`:
`net/`, the net-install folder (`stata.toc`, `bartmachine.pkg` and every file the `.pkg` lists), and `bartmachine.zip`, the zip for SSC (the
files the `.pkg` lists, `bartmachine_stata.py` included, without `stata.toc` and the `.pkg`). With `--check` it runs the tests of the Python
part (`stata/tests`, with pytest; no Stata is involved). Every step below assumes the script ran cleanly on the release commit: the version
and `Distribution-Date` already written into the files (step 1 of "Before the release commit" below), clean `git status`.

## Release, step by step

The Python package must be on PyPI first ([python.md](python.md)): every Stata user needs `pip install bartmachine`.

### Before the release commit

1. Write the version into every file: the first line of each ado-file (`*! version 2.3.0-beta  18dec2026`), each help file, `stata.toc`
   and `bartmachine.pkg`; change `d Distribution-Date: yyyymmdd` in the `.pkg`. Commit, then run the script (above).

### The beta from GitHub (now)

2. Look through `temp_install/stata/out/net/`: everything users should get is there, nothing is left out by mistake.
3. Tag and push. The prefix `stata-` keeps the tag apart from the R package's `v...` tags.

   ```sh
   git status --short            # must print nothing
   git tag -a stata-v2.3.0-beta -m "bartmachine 2.3.0-beta for Stata, run in StataNow 19.5 MP on Linux"
   git push origin stata-v2.3.0-beta
   ```

4. Check that the raw URLs of `stata.toc`, `bartmachine.pkg` and every file the `.pkg` lists answer 200 at that tag:

   ```sh
   cd stata
   base=https://raw.githubusercontent.com/kapelner/bartMachine/stata-v2.3.0-beta/stata
   for f in stata.toc bartmachine.pkg $(awk '$1 == "f" || $1 == "F" {print $2}' bartmachine.pkg); do
     curl -s -o /dev/null -w "%{http_code} $f\n" "$base/$f"
   done
   ```

   Every line must start with 200. A 404 means the file was not committed, or the name differs in upper or lower case.
5. First release only: register on Statalist (see "Accounts").
6. Announce the beta on Statalist and in the repository's README, with the install commands of "The commands users get" (see "Announcing the
   beta").

### SSC (later, after a run in Stata)

7. Run `python stata/tests/run_in_stata.py` in every Stata at hand and fix what it shows, as further betas (see "A. Runs in Stata": done in
   StataNow 19.5 MP on Linux on 2026-12-19, all tests passed; Stata 16 and Windows or macOS are still open). Then drop "beta": version `2.3.0`,
   written into the files as in step 1, committed, and the script run again.
8. Tag `stata-v2.3.0` and check the raw URLs as in steps 3 and 4.
9. E-mail `temp_install/stata/out/bartmachine.zip` to SSC's maintainer, marked as **new** (later **revised**), with the package name, title
   line, description and the dependency on Python (see "B. The e-mail to SSC's maintainer").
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

Notes for the maintainer. Package: `stata/` in kapelner/bartMachine: `bartmachine.ado` and postestimation commands, `.sthlp` help files,
`stata.toc` and `bartmachine.pkg`. The commands call the Python package `bartmachine` through Stata's Python integration (Stata 16 or later).

There is no Stata licence on the project's side, so nobody has run these commands in Stata. The release therefore has two parts:

- **Part 1, now:** a beta, version `2.3.0-beta`, installed with `net install` from GitHub, announced on Statalist as run in one Stata only (19.5 MP on Linux), with a call for
  testers.
- **Part 2, later:** after one run of the example do-file in Stata and the fixes that follow, the submission to SSC, and then a Stata Journal
  article.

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
free, not only the package name. The check in Stata that the SSC page prescribes is in Part 2; ask the first tester to run it.

#### Prebuilt binaries, and Python

None in the Stata package. It consists of text files (`.ado`, `.sthlp`, `.py`); the compiled code is the Python wheel, released as described
in [python.md](python.md). OpenMP, including the macOS question (the wheel must contain `libomp`, or the engine runs on one thread), is
settled there and nowhere else.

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

#### Trusted publishing or tokens

Neither exists. `net install` reads whatever is at the URL, so the only setting is which URL users are told to install from: a tag, so that
the beta is a fixed set of files.

#### The version, `stata.toc` and `bartmachine.pkg`

The `*! version 2.3.0-beta  18dec2026` first line of an ado-file is a convention that `which` shows (not checked). The format of the two
files ([help usersite](https://www.stata.com/help.cgi?usersite)): in `stata.toc`, a `v` version line, the first `d` line the title, further
`d` lines text, and `p pkgname description`, one line per package; in `bartmachine.pkg`, `d` lines of description and one `f` line per file.
Files with an installable suffix such as `.ado`, `.sthlp`, `.py` go to the ado path; other files such as an example `.do` or `.dta` are
ancillary and are fetched with `net get`. The files in `stata/` follow this; a minimal example of each:

```text
v 3
d bartMachine: Bayesian additive regression trees for Stata (2.3.0-beta)
d Beta. Not yet run in Stata by its authors. Reports: https://github.com/kapelner/bartMachine/issues
p bartmachine Bayesian additive regression trees (BART), through Python. Version 2.3.0-beta
```

```text
v 3
d bartmachine. Bayesian additive regression trees (BART). Version 2.3.0-beta
d Beta: not yet run in Stata by its authors. Reports: https://github.com/kapelner/bartMachine/issues
d Requires Stata 16 or later and the Python package bartmachine (pip install bartmachine)
d Distribution-Date: 20261218
f bartmachine.ado
f bartmachine.sthlp
f bartmachine_p.ado
f bartmachine_example.do
```

`d Distribution-Date: yyyymmdd` is what `ado update` compares to decide whether a user's copy is out of date
([help ado update](https://www.stata.com/help.cgi?ado+update)). Change it at every release. The real `.pkg` lists every ado-file and help
file, `bartmachine_stata.py` as `F`, and the two do-files.

The script's check that every listed file exists replaces the old by-hand loop; looking through `temp_install/stata/out/net/` (step 2) is
the check that nothing is left out.

#### The commands users get

In Stata:

```stata
net install bartmachine, from("https://raw.githubusercontent.com/kapelner/bartMachine/stata-v2.3.0-beta/stata/") replace
net get bartmachine, from("https://raw.githubusercontent.com/kapelner/bartMachine/stata-v2.3.0-beta/stata/")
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

#### Dry run

There is nothing to rehearse against except the URLs themselves:

- Step 4 on a branch before tagging: replace the tag in `base=` by the branch name.
- `net describe bartmachine, from(URL)` shows the title, the description and which files are installed and which are ancillary, without
  installing. Ask the first tester for its output.
- `net install bartmachine, from("/full/path/to/bartMachine/foreign_language_releases/temp_install/stata/out/net") replace` (or the same
  with `stata/`) installs from a local folder; `from()` accepts a directory. This is the test to run as soon as anybody with Stata helps.

#### Review

Nobody reviews a `net install` from GitHub, and in this beta not even the authors have run it. That is the reason for the wording in the
`.toc` and `.pkg` files and in the announcement. The reviews that exist are in Part 2.

#### Announcing the beta

1. **Statalist**, forum "General": one post, as a beta run in one Stata only, asking for testers. It should contain:
   - what the commands do, in two sentences, and that they need Stata 16 or later and the Python package;
   - the statement "this beta runs in StataNow 19.5 MP on Linux, where its test suite passes; it has not yet been tried in Stata 16 to 18, on
     Windows or on macOS";
   - the install steps, in CODE delimiters, as in `stata/README.md` ("Installing"): `python query` / `python search` / `python set exec` to see
     and choose the Python; `"<that python>" -m pip install "bartmachine==2.3.*"` in a terminal (a virtual environment where the system Python
     is externally managed: Debian, Ubuntu, Fedora, Homebrew; Windows not tried); the `net install` line of "The commands users get"; then
     `bartmachine, setup`, which checks each step and prints the fix for a failure;
   - what a tester is asked to do: install, run `bartmachine, setup` and `bartmachine_example.do`, and report the log, the Stata version and
     edition, the operating system and the output of `python query`;
   - where reports go: https://github.com/kapelner/bartMachine/issues.

   Statalist's FAQ could not be read (HTTP 403, see "Accounts"), so whether it has a rule on announcing untested software: could not verify.
   A search result quotes the FAQ (revised 11 April 2025) as asking posters to say where community-contributed commands come from; the post
   does that by giving the GitHub URL.
2. The repository's README: the same commands and the same statement.
3. Not yet: SSC (and with it `ssc new`), the Stata Journal.

#### Later beta versions and withdrawing a bad one

- A new beta: new version (`2.3.0-beta.2` or `2.3.1-beta`), a new `Distribution-Date`, the script, a new tag, the checks of step 4, and a
  reply in the Statalist thread with the new install line.
- Users update by repeating `net install ..., replace` with the new tag in the URL. `ado update bartmachine, update` looks at the URL the
  package was installed from; with a tag in that URL it finds the same files again, so it will report nothing new (not checked).
- Withdrawing a bad beta: do not move or delete a tag that was announced, because the announced install line would silently change or break.
  Publish the fix under a new tag and say in the thread and in the README that the old tag must not be used. Copies already installed stay on
  users' machines until they reinstall.
- If the Python package yanks a version (see [python.md](python.md)), Stata users meet that through pip; the version check in
  `bartmachine.ado` (see "Prebuilt binaries, and Python") is what tells them.

### Part 2. Before SSC

Do these in order. None of it has a date.

#### A. Runs in Stata, and the fixes

**Done in StataNow 19.5 MP on Linux (2026-12-19).** `python stata/tests/run_in_stata.py` (from a checkout; `--python` names a Python with
`bartmachine`) installs the package with `net install bartmachine, from(stata/)` into a scratch folder (its own `PLUS` and `PERSONAL`, so
nothing goes into the user's ado folders), sets `python set exec` for the session only, turns `set varabbrev off` (SSC requires that programs
work with variable abbreviation off), and runs `stata/tests/stata_*.do` in batch mode: every command, the reference models exactly (bytes,
predictions, R's summary), the models built on the fits, every help file through `translate`, `bartmachine_example.do` and
`bartmachine_vignette.do` with its numbers compared with R's. All six tests passed; the two bugs it found were in the vignette do-file (data
imported as floats, and the names `import delimited` gives to `ph.ecog`), fixed. `stata/TESTED.md` has the details.

Still to do before SSC: the same runner in the oldest Stata claimed (16), and on Windows and macOS (a tester from Statalist, a colleague, or a
short-term licence), which needs a checkout; or, without one:

```stata
net install bartmachine, from("/full/path/to/bartMachine/stata") replace
net get bartmachine, from("/full/path/to/bartMachine/stata")
set varabbrev off
which bartmachine
help bartmachine
do bartmachine_example.do
```

and the name check that the [SSC submission page](http://repec.org/bocode/s/sscsubmit.html) prescribes (it needs the network); each command
must fail or find only your own file:

```stata
which bartmachine
which bartmachine.class
ssc type bartmachine.ado
```

Fix what the runs show, release the fixes as further betas (Part 1), and repeat until the tests pass on Windows, macOS and Linux. Then drop
"beta": version `2.3.0`.

#### B. The e-mail to SSC's maintainer

SSC (Statistical Software Components, the "Boston College archive", maintained by Christopher F. Baum) has no account and no upload form:
submission is by e-mail, to the address at the top of the [SSC submission page](http://repec.org/bocode/s/sscsubmit.html) (revision of
2 May 2022). From that page:

1. Requirements: unique lower-case file names that are not reserved words; a `version` statement in every ado-file naming the lowest Stata
   version it runs on; help files as `.sthlp`; the test with `set varabbrev off`.
2. The zip holds the ado-files, the help files, the Python module `bartmachine_stata.py` (the `.pkg` ships it as `F`; the commands do not run
   without it) and the example do-files, and leaves out `stata.toc` and the `.pkg` file: "It is not necessary nor desirable to generate a
   Stata-format package (.pkg) file", SSC generates its own. The script makes exactly that, `temp_install/stata/out/bartmachine.zip`, from the
   files the `.pkg` lists; `unzip -l` it before sending. (This file used to name the zip `bartmachine-stata-2.3.0.zip`; the name is not a rule
   of SSC's page, rename it if you like.)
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
