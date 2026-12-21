# Agents can find and use the 13 other languages; one command tests them all

## NEWS: Other (a new section of 2.3.0, after "Changes in results")
* `bindings/LANGUAGES.md` says how to install bartMachine in each of its 14 languages, what each can do compared with R, and what each
  calls R's functions and arguments. `llms.txt` lists the 13 packages, every language's README has a section for coding agents, and the
  Agent Skill has tested recipes in Python, Julia and JavaScript besides R.

## FINISHED: Agents (a new heading under 2.3.0)
- [x] **The other languages for agents**: `bindings/LANGUAGES.md` (install, what every package has, what only R has, where the 13
      differ, names), from a survey of the 13 packages' sources (2026-12-20). It found that ROADMAP's list of the languages whose
      cross-validation picks the best grid point lacked Java and PHP, and a broken example in `erlang/README.md` (`summary/1` on a causal
      model; now `wrapper_summary/1`). `scripts/dev/build_llms_txt.R` adds the 13 packages and the tools for agents to `llms.txt`, and
      LANGUAGES.md to `llms-full.txt`; its "functions most tasks need" now list `bart_machine_save` / `bart_machine_load` and the
      causal, survival, competing-risks and hurdle fits. A "For AI coding agents" section in the 13 READMEs. The skill
      (`skills/bartmachine/`, plugin 0.2.0) has `references/recipes_python.md`, `recipes_julia.md` and `recipes_javascript.md`, the same
      ten tasks as R's, each run by `test-lang` in the environment it builds (`scripts/dev/extract_recipes.py`).
- [x] **`scripts/dev/run test-lang LANG|all`** (`scripts/dev/test_lang.sh`): a language's tests as CI runs them, from a copy of the
      checkout (nothing is written into the working tree), under compute slots, then its recipes; a missing toolchain is skipped.
      In a sandbox it uses a writable uv cache and Julia depot. AGENTS.md lists it, and its new section "Engine changes and the
      bindings" says what an engine change must update in the 13 packages.

## ROADMAP
- Under "The other languages: what R does that they don't yet", cross-validation: the languages that pick the best grid point are
  C#, Java, PHP, Swift and Stata; Python, Julia, JavaScript, MATLAB, Ruby, Rust, Go and Erlang return the out-of-fold predictions only.
- New item (2.3.x): recipes for the other ten languages in `skills/bartmachine/references/`, each run by `test-lang`.
