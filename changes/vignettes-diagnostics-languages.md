# The vignettes of the other languages show the checks of the predictions

(A guide for whoever writes the code of the remaining languages. Remove it, or keep only a NEWS section, before the entries of `changes/` are merged.)

R's vignette has these since 2.4.0: `R/vignettes/bartMachine.Rnw`, the section "Checking the Predictions" and the paragraphs on `check_calibration()` (Pima),
`check_causal_assumptions()` (causal effects) and `check_survival_predictions()` (lung).

## What is done, and what is left

Done for every language: the data, the text, the names, the figures' lines, R's outputs, the comparison tables. Go is complete: it is the pattern.
Left for each of the 12 others (Rust, Java, C#, PHP, Erlang, Ruby, JavaScript, Swift, Python, MATLAB, Stata, Julia): **the code of the nine blocks below**. Each has a line

    <!-- TODO <language> <block>: R <lines> -->

in `bindings/vignette/vignette.src.md` (Julia: in `julia/docs/src/vignette.md`), inside a region `<!-- only <language> -->` of its own. Replace that line by the code; change
nothing else, so that several agents can work at once and their changes merge. A language is finished when

    grep -n 'TODO <language> ' bindings/vignette/vignette.src.md julia/docs/src/vignette.md

finds nothing and its check passes. The text around the blocks is finished: it is the same in all languages, so report a mistake in it instead of changing it.

## The nine blocks

Every model has R's settings: `seed` 1 and the defaults. **Leave `num_chains` at its default (a chain per thread) and fit on 4 threads**, as R's vignette does on 4 cores; don't
set it to 4. The model is the same, but the models of a check's folds are not: they have one chain if the model's number was left to the default, and otherwise the number that was
given. This holds for the automobile model (fitted much earlier), both count models, the regression of `error_regions`, the Pima model and the lung model. The causal check is not concerned. Every check has `seed` 1 and the defaults. Show what the
column "Shown" says: the numbers are compared with those that R prints, so a number that R does not print makes the check fail. "Text" is what the result prints (R's text).

| Block | R's lines | Where | What to run | Shown | Figure |
|---|---|---|---|---|---|
| `calibration_automobile` | 1769 | Calibration | `check_calibration` of the cross-validated automobile model and its data | text | none |
| `calibration_counts` | 1790 | Calibration | read `data/counts.csv` (x1, x2; response y); `bart_machine_count` twice, the default family (Poisson) and `negative_binomial`; `check_calibration` of both | text of the Poisson model only | `calibration_poisson`, `calibration_negative_binomial` |
| `posterior_predictive` | 1848 | Simulated against observed | `check_posterior_predictive` of the Poisson model | text | none |
| `log_density` | 1868 | Simulated against observed | `log_predictive_density` of the Poisson model, then of the negative binomial one | one table with a row per model, in this order, with R's digits: `log_density`, `se`, `mean`, `n` (two texts would have other digits than R's one table) | none |
| `error_regions` | 1890 | Where the model is wrong | read `data/error_regions.csv` (x1, x2, x3; response y); a regression of y on **x1 alone**; `check_systematic_error_regions` with `search_in` = x1, x2, x3 | of the table only `region`, `n`, `mean_error`, `p_value`, with R's digits | none |
| `extrapolation` | 1921 | New rows | the first three rows of the training data (complete cases) with `horsepower` = 100, 200, 600 and `width` = 66, 66, 90; `check_extrapolation` of the automobile model | text | none |
| `calibration_pima` | 3648 | Classification | `check_calibration` of the cross-validated model of Pima.te | text | `calibration_pima` |
| `causal_assumptions` | 3953, 3962, 3970 | Causal effects | `check_causal_assumptions` of the causal model | `balance`: `covariate`, `difference`, `weighted_difference`; first row (ATE) of `sensitivity`: `estimate`, `lower`, `strength_estimate`, `strength_interval`; `benchmarks`: all four columns | `causal_sensitivity` (the third of the result's figures: overlap, balance, sensitivity) |
| `survival_predictions` | 4134 | Survival times | `check_survival_predictions` of the lung model | text | none |

The columns that are not shown whole need R's digits: the helper of the block on normal residuals does it (`columnOfTests` in Go, `test_column` in Rust and Julia,
`Tests.column` in Java, C# and PHP, `TestColumn` in Erlang, `column` inside `printTests` in Swift). It gives a column the decimals that 7 significant digits of all its numbers need.

Other numbers of the text (52.5%, 81.2%, 91.9%; 67%, 94%, p = 0.90; smallest p 0.79; 389 and 49; 0.865; p = 0.33; 200 and 71.7) are not printed by any block, in R neither. They
were computed once in R from the CSV files, and all agree.

## Where the blocks find their models

All of these exist where the block stands:

| Language | Automobile: model, data | Data folder | Pima: model, data | Causal: model, data | Survival: model, data |
|---|---|---|---|---|---|
| Go (pattern) | `bartMachineCV.Model`, `x` | `data` | `model`, `x` | `causal`, `causalData` without z, y | `surv`, `lung` without time, status |
| Rust | `bart_machine_cv.model`, `x` | `data` | `model`, `x` | `causal`, `x` | `surv`, `x` |
| Java | `bartMachineCv`, `x` | `data` | `bartMachinePima`, `xPima` | `causal`, `causalData` without z, y | `surv`, `lungX` |
| C# | `bartMachineCv`, `x` | `data` | `bartMachinePima`, `xPima` | `causal`, `causalData` without z, y | `surv`, `lungX` |
| PHP | `$bartMachineCv`, `$x` | `$data` | `$bartMachinePima`, `$xPima` | `$causal`, `$causalData` without z, y | `$surv`, `$lungX` |
| Erlang | `CVModel`, `X` | `Data` | `PimaModel`, `XP` | `Causal`, `CausalData` without z, y | `Surv`, `XLung` |
| Ruby | `bart_machine_cv`, `x` | `read("counts.csv")` | `bart_machine_cv`, `x` | `causal`, `causal_data.slice("x1", "x2")` | `surv`, `x` |
| JavaScript | `bartMachineCv`, `X` | `DATA` | `bartMachineCv`, `X` | `causal`, `causalData` | `surv`, `lungX` |
| Swift | `bartMachineCv`, `x` | `data` | `bartMachinePima`, `xPima` | `causal`, `causalData` without z, y | `surv`, `lungX` |
| Python | `bart_machine_cv`, `X` | `DATA` | `bart_machine_cv`, `X` | `causal`, `X` | `surv`, `X` |
| MATLAB | `bart_machine_cv`, `X` | `DATA` | `bart_machine_cv`, `X` | `causal`, `causalData` | `surv`, `lungX` |
| Stata | `estimates restore cv` | `` `data' `` | `estimates restore pima` | the model `causal` | `surv`, fitted last |
| Julia | `bm_cv.model`, `X` | `data_dir` | `model`, `X` | `causal`, `(x1 = causal_data.x1, x2 = causal_data.x2)` | `surv`, `X` |

Don't reuse a name that a later block needs: `X`, `x`, `y`, `test` and the automobile model are used after the first six blocks. Names such as `counts`, `n` or `summary` are
declared by later blocks of some languages; Go's names (`countData`, `poisson`, `negativeBinomial`, `regionData`, `newCars`) are free.

## How a block is laid out in the source

In the region of the language, in this order (copy the block of R's line 913, "Mean-zero and normal noise", if in doubt):

- **Rust, Erlang** (as Go): the code; directly after it `<!-- output -->`; `<!-- R: 1769 -->`; a blank line.
- **Java, C#, PHP, Swift**: `<!-- R: 1769 -->`; the code; `<!-- output -->`; a blank line. Their `R:` comment takes **one** line of R, so `causal_assumptions` becomes three
  blocks, one each for 3953 (which runs the check), 3962 and 3970 (which also saves the figure).
- **Python, Stata**: the code; `<!-- R: 1769 -->`; a blank line. One line of R per block, so `causal_assumptions` is three blocks here too.
- **MATLAB**: as Python, but one comment may have several lines: `<!-- R: 3953 3962 3970 -->`.
- **Ruby, JavaScript**: the code and a blank line, no comment.
- **Julia**: ```` ```@example vignette ````, `text = ...`, `println(text)`, `r_check(1769, text) # hide`; `r_check([3953, 3962, 3970], text)` for several; a figure is the value of a
  block of its own (`calibration.figure`).

`assemble` writes the outputs' places; the outputs themselves come from the language's runner. Never write an output by hand.

### Python, Ruby, JavaScript, MATLAB, Stata: `check(line, name...)`

These compare by a table `SPEC`, which has the entries already. Record the numbers unrounded, row by row, under these names:

| Line | Name | Numbers of a row |
|---|---|---|
| 1769, 1790, 3648 | `table` | statistic, df (only where the test has one), p_value, n: what their `table_rows` / `tableRows` helper gives |
| 1848 | `table` | observed, mean, lower, upper, p_value, num_draws |
| 1868 | `table` | log_density, se, mean, n; the Poisson model, then the negative binomial one |
| 1890 | `table` | n, mean_error, p_value |
| 1921 | `table` | dissimilarity, nearest **counted from 1** (add 1 in Python, Ruby and JavaScript) |
| 3953 | `balance` | difference, weighted_difference |
| 3962 | `sensitivity` | estimate, lower, strength_estimate, strength_interval of the first row |
| 3970 | `benchmarks` | difference, effect, bias |
| 4134 | `concordance` | estimate, lower, upper of the first row of `summary` |
| 4134 | `brier` | estimate of the other three rows of `summary` |
| 4134 | `risk_groups` | n, observed, expected, statistic, p_value |

Until a block exists, the comparison reports its entries as MISSING and fails; that is the list of what is left.

## Figures

The lines that show them are in the source for all languages; the code must save them under these names:

| Languages | File | Size in Go, for comparison |
|---|---|---|
| Go, Erlang, Rust | `go/docs/vignette/NAME.png`, `erlang/guides/vignette/NAME.png`, `rust/docs/vignette/NAME.png` | 800 x 600 |
| Java, C#, PHP | `<language>/docs/vignette-figures/NAME.png` | |
| Swift | `swift/Sources/BartMachine/BartMachine.docc/Resources/NAME.png` (`Report.save(figure, "NAME.png", ...)`) | |
| JavaScript | `javascript/docs/images/NAME.png` | |
| Ruby | `ruby/guide/images/vignette_NAME.png` (`picture(figure, "NAME", ...)` adds the prefix) | |
| Python, MATLAB, Julia | in the page itself: draw them where the block is | |
| Stata | a help file shows none; the command draws the graph. Use `name(...)`, and `noplot` for the checks without a figure in the table above | |

NAME is `calibration_poisson`, `calibration_negative_binomial`, `calibration_pima` or `causal_sensitivity`. In Python, MATLAB and Stata a check draws by default: turn the plot off
(`plot=False`, `'Plot', false`, `noplot`) where the first table says "none". Commit the PNG files with the vignette.

## The files of each language, and the commands

Always first, after an edit of the source: `python3 scripts/vignette/vignette_source.py assemble LANG`, which writes the first file below (never edit it), then the language's
runner, which writes the others. `scripts/dev/vignettes.sh LANG` does what CI does, in a copy (`KEEP=1` keeps it). On this machine only Go was run; run the others on GitHub
when you may push: `gh workflow run language-vignettes.yml --ref BRANCH`, then take the written files from the artifact `vignette-LANG`.

| Language | Written by `assemble` | Written by its runner | Runner |
|---|---|---|---|
| Rust | `rust/docs/vignette.md` | `rust/bartmachine/tests/vignette.rs`, outputs, `rust/docs/vignette/` | in `rust/`: `python3 docs/vignette_tool.py test`; `VIGNETTE_OUTPUTS=FILE cargo test --release --test vignette -- --ignored`; `python3 docs/vignette_tool.py outputs FILE`; the test again; `python3 docs/vignette_tool.py figures target/tmp/vignette` |
| Erlang | `erlang/guides/vignette.md` | outputs, `erlang/guides/vignette/` | in `erlang/`: `BARTMACHINE_VIGNETTE=1 VIGNETTE_OUTPUTS=FILE rebar3 eunit --module=bartmachine_vignette_tests`; `python3 guides/vignette_tool.py outputs FILE`; again |
| Java, C#, PHP | `<language>/docs/vignette.md` | outputs in the same file, `docs/vignette-figures/` | `python3 <language>/docs/run_vignette.py` |
| Swift | `swift/Sources/BartMachine/BartMachine.docc/Vignette.md` | outputs in the same file, `Resources/` | in `swift/`: `python3 Scripts/run_vignette.py -c release` |
| Ruby | `ruby/guide/vignette.src.md` | `ruby/guide/vignette.md`, `images/` | in `ruby/`: `python3 guide/check_vignette.py` |
| JavaScript | `javascript/docs/vignette.src.md` | `javascript/docs/vignette.md`, `images/` | in `javascript/`: `python3 scripts/check_vignette.py` |
| Python | `python/docs/vignette.src.md` | `python/docs/vignette.ipynb` | `python python/docs/check_vignette.py` |
| MATLAB | `matlab/doc/vignette.src.md` | `matlab/doc/Vignette.m` | `python3 matlab/doc/make_vignette.py`; then `matlab/doc/check_vignette.py` (Octave) |
| Stata | `stata/tests/vignette.src.md` | `stata/tests/vignette_help.smcl`, `stata/bartmachine_vignette.sthlp` | `python stata/tests/vignette_run.py` |
| Julia | none: edit `julia/docs/src/vignette.md` | nothing: the manual is built on GitHub (`julia-docs.yml`) | `julia --project=julia/docs julia/docs/run_vignette.jl` |

At the end: `python3 scripts/vignette/vignette_source.py check LANG`, `python3 scripts/vignette/r_lines.py check aec12948` (no old block changed its block of R) and
`scripts/dev/run checks`.

### Stata

- The package is at its limit of files: no new file. The commands go into `stata/bartmachine_vignette.do`, a block per line of R that begins `* ==> 1769 What it does`, at the place
  of the text (after 1680, 3629, 3912 and 4102). The code in the source must be these lines without comments and blank lines (`vignette_markdown.py` compares them).
- `stata/tests/vignette_run.py` plays Stata and does not know the new commands: add `cmd_check_calibration`, `cmd_check_posterior_predictive`, `cmd_log_predictive_density`,
  `cmd_check_systematic_error_regions`, `cmd_check_extrapolation`, `cmd_check_causal_assumptions`, `cmd_check_survival_predictions` and `bart_machine_count` (as `cmd_check_assumption`
  and `cmd_bart_machine_causal` do; `stata/tests/test_model_checks.py` calls the plugin's commands already), and the new blocks to `record_all`. For real Stata, add what `record_all`
  reads to the lists at the top of `stata/tests/vignette_hook.py`.
- `check_calibration` and its relatives check the model in memory: `estimates restore` it first, with its data in memory (the text says so). `check_extrapolation` takes the new rows from
  the data in memory: append the three cars to the training data and use `if`. The help of all seven is `help check_calibration`.

## Data

`bindings/vignette/data/counts.csv` (400 rows: `x1`, `x2`, `y`) and `error_regions.csv` (500 rows: `x1`, `x2`, `x3`, `y`), written by `bindings/vignette/export_data.R` with 17
significant digits. No package copies the data; every runner reads that folder. `extrapolation` uses `automobile.csv`.

## R's outputs and line numbers

`bindings/vignette/r_outputs.txt` is of the `.Rnw` at 76461dce. Its lines had moved since aec12948; `scripts/vignette/r_lines.py` (new) moved all 2341 references in 28 files and checks
that each names a block with the same code. After the next edit of the `.Rnw`: run `run_examples.R`, then `r_lines.py remap OLD`.

## Traps

- `num_chains = 4`, set by hand, gives other numbers in every check that uses folds than R's default on 4 cores (above). Go had this mistake at first: `-4.452` for R's `-4.568` in the block 1790.
- A model does not keep its training data: give the check the same table as the fit. The regression of `error_regions` has x1 alone as training data; x2 and x3 come only by `search_in`.
- `nearest` is from 0 in Go, Rust, Java, C#, PHP, Ruby, JavaScript, Swift and Python; the text of the result counts from 1, as R does.
- `df` is NaN where a test has none; R's text says NA.
- The calibration check fits 5 models, the search for regions 5 more and 199 small trees: all blocks together add about 60 fits, seconds to a minute.
