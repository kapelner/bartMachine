# stata/tests/run_in_stata.py can run on Windows

## FINISHED: In the bindings (done by the bindings session)
- [x] **The Stata tests' runner on Windows**: `stata/tests/run_in_stata.py` finds Stata in `C:\Program Files\StataNow<N>` or `Stata<N>`, runs it with
      `/e do`, gives it paths with forward slashes, copies `bindings/` instead of linking it, and takes the plugin of `release-stata.yml` and the
      Python that runs it. `stata/tests/test_run_in_stata.py` tests this without Stata; no Stata for Windows has run it yet. The steps are in
      `stata/TESTED.md`.

## ROADMAP
- "Stata's leftovers from the native package" now reads:
  - [ ] **Stata's leftovers from the native package**: run `stata/tests/run_in_stata.py` in Stata 19.5 on Windows (the steps are in
        `stata/TESTED.md`) and fix what it shows. Stata 14 to 18 and macOS stay untested, and the documents say so.
