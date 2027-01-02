# Recipes of the Agent Skill for all features in all 14 languages, run on GitHub

## NEWS: Other
* The Agent Skill has recipes, in R and the 13 other languages, for models of the logarithm of a positive response, interactions and constraints on them, posterior draws, averaged models and the training rows behind a prediction, and
  predictions on a GPU. R's recipes now cover groups, linear terms, censored and ordinal responses and noise that varies, which only the other languages had, and those of the others missing predictor values. Tuning by the log density, the
  hazard ratio and all checks of a fitted model are in every language.

## FINISHED: 2.4.0: for CRAN and the registries of the other languages
- [x] **Recipes of the Agent Skill for all features, in all 14 languages, run on GitHub** (`skills/bartmachine/references/`). New everywhere: models of log(y), interactions, constraints and the linearity test, posterior draws with averaged
      models and projection weights, the GPU, tuning by the log density, the coverage of the intervals by quarter of the prediction, and which question each importance function answers. R got groups, linear terms, censored and ordinal
      responses and varying noise, the 13 others missing values; the hazard ratio and all seven checks are in each. The 13 files have the same recipes under the same numbers. `languages.yml` runs them after the tests of each language on Linux, with
      MATLAB and with Octave, and R's in the job `r`, also when only `skills/` changes (`scripts/dev/run_recipes.sh`): it fails unless every block ran. Stata's run there without Stata: `stata/tests/recipes_run.py` interprets the
      ado files with the plugin and the stand-in, but draws no graphs. Run 53166613568 on 28ac1fd2: all pass, 6 to 62 seconds per language; run 53161079168, with a recipe broken on purpose, failed as it should. In
      StataNow 19.5 on Linux all 24 blocks passed too.
