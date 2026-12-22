# Printed summaries of the other model kinds in the 13 languages

## FINISHED: 2.5.0: GPU backend and other languages / Bindings for the major languages
- [x] **Printed summaries of the other model kinds in every language**: R's `print()` of causal, survival, competing risks, recurrent events
      and hurdle models (`bart_wrapper_summary_text()`) as `summary_text` in the language's casing (`summary` already gave the numbers), and R's
      `summary()` of a multiclass model (`bart_multiclass_summary()`) as `summary`; Erlang's `summary/1` and `print/1` take every kind.
      `print` / `puts` / `disp` / the Julia REPL show it, and Stata after a fit, `bartmachine_use` and the replay of three or more classes (Stata
      has no recurrent-event models). Evidence: each package's tests compare the text of the fitted and the loaded model with
      `bindings/reference/{wrappers,multiclass}/summary_*.txt`, whole, only the build time of a fitted multiclass model masked;
      `scripts/dev/run test-lang` for each language, and also WebAssembly, MATLAB R2026b (59 tests) and real Stata (`stata_wrappers.do`).

## ROADMAP
- Remove "Printed summaries of the other model kinds" (done).
- `stata/bartmachine_vignette.sthlp` and `stata/tests/vignette_run.py` (claimed by "Bart vignette audit and interoperability"): the shown output of
  `bartmachine_causal`, `_survival`, `_competing_risks` and `_hurdle` now ends with R's `print()` of the model; `wrapper_model()` of the runner has
  to call `summary` after its header, as `display()` does, and the help file to be built again.
- `scripts/dev/test_lang.sh` (claimed by the agent-awareness session): `copy` leaves out `scripts/vignette/`, which `stata/tests/vignette_run.py`
  imports, so `test-lang stata` fails its vignette test where Stata is installed; with the folder added, every number equals R's.
