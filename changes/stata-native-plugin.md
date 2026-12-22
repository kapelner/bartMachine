# The Stata package is native: a plugin with the engine, no Python

## NEWS: Other
* bartMachine for Stata (`stata/`) no longer runs on the Python package: the engine is in a plugin, which `net install` chooses for the computer. It needs
  Stata 14.1 or later and nothing else.

## FINISHED: 2.3.0
- [x] **The Stata package as a native one.** A Stata plugin (`stata/plugin/`, C++ on `bindings/c/bart.h`) replaces `bartmachine_stata.py`, Python, the
      package `bartmachine` and `python set exec`. The commands, options, messages and results are the same. A plugin cannot create variables or
      matrices nor read value labels, so a command says what it needs and one helper (`_bartmachine_run.ado`) provides it. Graphs are Stata's own, from the
      engine's figures. `bartmachine.pkg` has a plugin per platform (Windows and Linux x86-64, macOS arm64 and x86-64), built and tested by
      `.github/workflows/release-stata.yml`, which publishes them on the branch `stata-net` on a tag. The models outlive `clear all` and
      `discard`, which unload a plugin, because it pins itself in memory; after an update the commands ask for a restart.
      Evidence: in real Stata (StataNow 19.5 MP, SE and BE, Linux) every do-file of `stata/tests/` passes, the reference models exactly (bytes, predictions, R's
      summary); the vignette's 72 numbers are digit for digit those of the package on Python with the same engine. Without Stata, 193 tests drive
      the compiled plugin through a stand-in for Stata's plugin interface (`stata/tests/host.py`). Not tried: Stata 14 to 18, Windows, macOS
      (`stata/TESTED.md`).
      StataCorp's `stplugin.h` and `stplugin.c` are not in the repository: CMake downloads them from stata.com and checks their SHA-256.

## ROADMAP
- Remove "Rewrite the Stata package as a native one".
- In the table of languages, Stata's row ("the Python package, through Stata's Python integration (16 or later)") becomes "a plugin (Stata 14.1 or later)".
- New item, 2.3.x: run `stata/tests/run_in_stata.py` in Stata 14 to 18, on Windows and on macOS. Only StataNow 19.5 on Linux was tried.
