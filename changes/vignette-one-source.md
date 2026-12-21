# One source for the vignettes of the other languages

## ROADMAP (2.3.0, "Releasing the other languages: the work done once")
- [ ] **The Stata runner prints only the header of a table after `preserve` / `drop if _n > 2`** (blocks 3008, 3023, 3031 and 3143 of
      `bartmachine_vignette.sthlp`): the numbers are recorded, the rows are not shown. A change to `stata/tests/vignette_run.py` and a new run.
- [ ] **MATLAB's converter (`matlab/doc/make_vignette.py`) reads `\$` as the start of math**: shared sentences with a dollar amount need a MATLAB
      variant until it writes a literal dollar.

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
