# One source for the vignettes of the other languages

## ROADMAP (2.3.0, "Releasing the other languages: the work done once")
- [ ] **After the merge of lang-parity**: the vignettes' text about what the packages lack goes out of date (variable selection by
      cross-validation, the sampler additions and Bayesian causal forests, hyperparameter searches; `fit_cv` and R's errors and best point from
      `cross_validate`); Java, C#, PHP, Swift and Stata choose by the Brier score by default, as R does, so the Pima text that calls `errors` the
      misclassification rate needs `loss = misclassification` or new wording; a fold's regression model has one chain unless `num_chains` is set,
      so calls without it print new numbers. One pass over bindings/vignette/vignette.src.md and a rerun of every language.

## FINISHED
- [x] **One source for the vignettes of all twelve languages** (Go, Rust, Java, C#, PHP, Erlang, Ruby, JavaScript, Swift, Python, MATLAB,
      Stata). Python, MATLAB and Stata got a Markdown file each, from which their own builders make the notebook (`python/docs/make_vignette.py`),
      `Vignette.m` (`matlab/doc/make_vignette.py`) and the help template (`stata/tests/vignette_markdown.py`); each reproduced the native file
      byte for byte before its prose was aligned. `vignette_source.py add LANG` adds a language to the source as it stands. Share of each
      language's prose words that come from text shared with other languages: Rust 96%, Go 95%, Java, C#, PHP, Erlang and Swift 94%, Ruby and
      JavaScript 90%, Python 83%, MATLAB 80%, Stata 75%.
- [x] **The first nine:** `scripts/vignette/vignette_source.py`
      writes each language's vignette from `bindings/vignette/vignette.src.md`: shared paragraphs once, `{{name}}` for API names (spelled per
      language in `vignette_names.json`), `{{go rust: ...}}` spans for other words that differ, `<!-- only java -->` regions for code and for
      paragraphs about one language; Ruby, JavaScript and Swift get inline math as Unicode text (YARD and DocC show no formulas). `check` fails on
      a vignette edited by hand, and runs in `language-vignettes.yml`. First, the prose of the seven other vignettes was aligned to Go's wording
      (code, outputs, R markers and figures unchanged, checked byte for byte). Checked: the vignettes without plain math render to the same HTML
      as before the source was written, the comparisons with R pass (Java, C#, PHP, Swift: 46 blocks each), and the Go and Rust tests written from
      the vignettes are unchanged. The Java, PHP and C# runners no longer move the theory's headings a level down (the vignettes' sections are `#`
      now).
- [x] **Errors in the vignettes, found by comparing them and fixed once in the source**: Java, C#, PHP, Swift, Ruby and JavaScript said the
      Shapiro-Wilk test does not reject normality ($p = 0.06$) against their own outputs (0.049); five said the age test in the classification
      part was not significant at $p = 0.0099$; Ruby and JavaScript quoted eight numbers that their outputs contradict (25 features, coverage,
      p values, $\hat{R}$); Go, Rust and Erlang said R reads the engine's model file with `bart_machine_import()` (it is `bart_machine_load()`);
      all misnamed the nine new predictors of the missing-data model (a level of `engine_location` and of `engine_type`, two of `fuel_system`);
      the horsepower effect is R's \$2,180, not a log-price 0.17 or \$1,750; Tan et al. (2024) was cited as Tan and Roy, or Tan, Brooks and Roy;
      the competing-risks models are now described as R documents them; three intros said version 2.2.0.
- [x] **Content only some vignettes had, now in every one** (once, in the source, each fact checked against R's vignette, R's documentation or the
      engine): the citation request, random forests and boosting (Breiman 2001, Friedman 2002), the list of what bartMachine offers, the data's
      sources (Bache and Lichman 2013; Kibler, Aha and Albert 1989); why several chains beat one (Tan et al. 2024), slow mixing, R's convergence
      numbers and what thinning costs; the legends of the interval and variable-selection plots (all languages draw them with the same engine
      code); why `width` is not significant; the mean imputation behind the least-squares estimate of $\sigma^2$; the normalized covariate weights,
      R's split probabilities and flexBART (Deshpande 2025); and the methods of the models built on the fits (Hill 2011; Hahn, Murray and Carvalho
      2020; Hill and Su 2013; Sparapani et al. 2016 and 2020; Linero et al. 2020).
- [x] **The numbered equations of the theory render on the web pages**: `bindings/vignette/make_theory.py` wrote `\tag{N}` inside `aligned`,
      which MathJax (and LaTeX) refuse, so equations (3), (4), (5), (9) and three more showed as raw LaTeX; the tag now follows `\end{aligned}`,
      and every language's copy of the theory was refreshed. `scripts/vignette/build_language_pages.py` loads MathJax from its CDN, as R's web
      vignette does: pandoc's default differs between builds (Debian's points to a local file that a page opened elsewhere cannot load).
- [x] **Stata's runner lists every observation** when `list` has no `in` or `if`, as Stata does: four tables of the help file had their header
      only. **MATLAB's converter writes an escaped dollar amount** (`\$2,180`) as "2,180 dollars" (publishing reads `$...$` as LaTeX and has no
      escape), so MATLAB shares those sentences. **Python's and Stata's vignettes were run again** with the engine's corrected variable selection
      (uniform split probabilities): every number of Stata's equals R's new outputs.
- [x] **Helper code collapsed on the web pages**: a code block after a line `<!-- helper -->` in the source (reading the data, frame
      utilities, printing as R does, recording the numbers compared with R) is shown under "Show helpers" by
      `scripts/vignette/build_language_pages.py`; the vignettes and their tests keep and run every block. In a notebook the line becomes the code
      cell's tag `helper` (`python/docs/make_vignette.py`). Java's, PHP's and Swift's setup block was split in three (settings; the `Frame` and
      `Report` helpers; the engine's version), the same program, so their helpers collapse as C#'s do. Not on MATLAB's page (`publish` drops the
      line) or Stata's (its converter does not accept it).
- [x] **`scripts/dev/run vignettes LANG...|all`** (`scripts/dev/vignettes.sh`): every language's vignette end to end on the machine, as the
      jobs of `language-vignettes.yml` run them, from a copy, in compute slots on 4 threads, every number compared with R's; missing toolchains
      are skipped, MATLAB needs `BARTMACHINE_USE_MATLAB=1`. First run, 2026-12-21: Python, JavaScript, Java, Ruby, C#, Rust, Go, PHP, Stata,
      Erlang and Swift ok (MATLAB skipped); Go, Rust and Erlang only after refreshing the outputs their vignettes show, which predate the
      engine's corrected variable selection.
