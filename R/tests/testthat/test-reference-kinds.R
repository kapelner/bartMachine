# The reference models of the other kinds, which the tests of every other language reproduce (bindings/reference/wrappers and multiclass, copied
# into fixtures/reference_kinds by fixtures/make_reference_kinds.R): R's fit of each, with the same data, settings and seed, saves the bytes of
# the reference file, and R's predictions from the reference file are the numbers of its *_predictions.txt, exactly (identical()).
# R's print() of each model, fitted and loaded, is the text of summary_<name>_fit.txt and summary_<name>_loaded.txt, which the other languages'
# summaries reproduce line for line (bindings/reference/make_kind_summary_reference.R writes them). test-model-file.R does the same for the
# regression and classification models.

reference_kinds_dir = function(group) test_path("fixtures", "reference_kinds", group)
file_bytes = function(file) readBin(file, "raw", file.size(file))
#the numbers of <name>_predictions.txt: one line per quantity, its name then the numbers (written so that as.numeric() reads them exactly)
#(their .rds copy where there is one: helper-exact-fixtures.R)
reference_numbers = function(group, name){
  exact_fixture(file.path(reference_kinds_dir(group), paste0(name, "_predictions.txt.gz")), function(file){
    connection = gzfile(file)
    on.exit(close(connection))
    l = strsplit(readLines(connection), " ")
    setNames(lapply(l, function(v) as.numeric(v[-1])), vapply(l, `[`, "", 1))
  })
}
expect_same_numbers = function(a, b, label) expect_identical(as.numeric(unlist(a)), as.numeric(unlist(b)), label = label)
#R's print() of the model is the reference text, line for line (with one core, as written; the build time depends on the machine)
expect_prints_reference = function(model, group, file){
  without_time = function(lines) sub("built in [0-9.]+ (secs|mins)", "built in <time>", lines)
  printed = with_num_cores(1, capture.output(print(model)))
  expect_identical(without_time(printed), without_time(readLines(file.path(reference_kinds_dir(group), file))), label = file)
}
#saves R's fit, checks its bytes against the reference file and returns the model loaded from the reference file
fit_saves_the_reference = function(group, name, model, ...){
  file = tempfile(fileext = ".bart")
  on.exit(unlink(file))
  bart_machine_save(model, file)
  reference = file.path(reference_kinds_dir(group), paste0(name, ".bart"))
  expect_identical(file_bytes(file), file_bytes(reference), label = paste(name, ": the file of R's fit"))
  bart_machine_load(reference, ...)
}

test_that("the copies in fixtures/reference_kinds are those of bindings/reference (in a checkout of the repository)", {
  source_dir = test_path("..", "..", "..", "bindings", "reference")
  skip_if_not(dir.exists(source_dir), "not in a checkout of the repository")
  for (group in c("wrappers", "multiclass")){
    for (file in list.files(file.path(source_dir, group))){
      copy = file.path(reference_kinds_dir(group), file)
      original = file.path(source_dir, group, file)
      if (grepl("_predictions\\.txt$", file)){
        connection = gzfile(paste0(copy, ".gz"))
        expect_identical(readLines(connection), readLines(original), label = file)
        close(connection)
      } else {
        expect_identical(file_bytes(copy), file_bytes(original), label = file)
      }
    }
  }
})

test_that("the exact copies of the fixtures hold the numbers of their text (where R parses decimal text exactly)", {
  skip_if(.Machine$sizeof.longdouble <= 8, "long double is double here, so R's parse of the text may be a unit off")
  for (group in c("wrappers", "multiclass")){
    for (copy in list.files(reference_kinds_dir(group), "\\.rds$", full.names = TRUE)){
      text = sub("\\.rds$", if (grepl("_predictions\\.rds$", copy)) ".txt.gz" else ".csv", copy)
      parsed = if (grepl("\\.csv$", text)){
        if (group == "wrappers" && basename(text) == "data.csv") utils::read.csv(text, stringsAsFactors = FALSE, colClasses = c(g = "character"))
        else utils::read.csv(text, stringsAsFactors = FALSE)
      } else {
        connection = gzfile(text)
        l = strsplit(readLines(connection), " ")
        close(connection)
        setNames(lapply(l, function(v) as.numeric(v[-1])), vapply(l, `[`, "", 1))
      }
      expect_identical(readRDS(copy), parsed, label = basename(copy))
    }
  }
})

## the models built on the fits (bindings/reference/wrappers)
wrappers_data = exact_fixture(file.path(reference_kinds_dir("wrappers"), "data.csv"),
  function(file) utils::read.csv(file, stringsAsFactors = FALSE, colClasses = c(g = "character")))
wrappers_X = data.frame(x1 = wrappers_data$x1, x2 = wrappers_data$x2, g = factor(wrappers_data$g, levels = c("a", "b", "c")))
wrappers_settings = list(num_trees = 10, num_burn_in = 50, num_samples = 100, num_chains = 2, seed = 7, sparse = TRUE) #options.txt
summary_numbers = function(frame) c(frame$estimate, frame$sd, frame$lower, frame$upper)

test_that("causal effects: R saves the reference file and predicts its numbers", {
  model = do.call(bart_machine_causal, c(list(wrappers_X, wrappers_data$treatment, wrappers_data$y), wrappers_settings))
  loaded = fit_saves_the_reference("wrappers", "causal", model)
  expect_prints_reference(model, "wrappers", "summary_causal_fit.txt")
  expect_prints_reference(loaded, "wrappers", "summary_causal_loaded.txt")
  p = predict(loaded, wrappers_X[1:10, ])
  e = reference_numbers("wrappers", "causal")
  expect_same_numbers(c(p$cate$estimate, p$cate$sd, p$cate$lower, p$cate$upper, p$cate_draws, p$mu_0, p$mu_1),
    c(e$effects.cate_mean, e$effects.cate_sd, e$effects.cate_lower, e$effects.cate_upper, e$effects.cate_draws, e$effects.mu_0, e$effects.mu_1),
    "causal effects")
})

test_that("causal effects with the sparse prior for the covariates only: R saves the reference file and predicts its numbers", {
  model = do.call(bart_machine_causal, c(list(wrappers_X, wrappers_data$treatment, wrappers_data$y, sparse_covariates_only = TRUE), wrappers_settings))
  p = predict(fit_saves_the_reference("wrappers", "causal_sparse_covariates_only", model), wrappers_X[1:10, ])
  e = reference_numbers("wrappers", "causal_sparse_covariates_only")
  expect_same_numbers(c(p$cate$estimate, p$cate$sd, p$cate$lower, p$cate$upper, p$cate_draws, p$mu_0, p$mu_1),
    c(e$effects.cate_mean, e$effects.cate_sd, e$effects.cate_lower, e$effects.cate_upper, e$effects.cate_draws, e$effects.mu_0, e$effects.mu_1),
    "causal effects")
})

for (kind in c("survival", "competing_risks")){
  test_that(paste(kind, ": R saves the reference file and predicts its numbers"), {
    fit = if (kind == "survival") bart_machine_survival else bart_machine_competing_risks
    event = if (kind == "survival") wrappers_data$event else wrappers_data$cause
    model = do.call(fit, c(list(wrappers_X, wrappers_data$time, event, num_time_points = 8), wrappers_settings))
    loaded = fit_saves_the_reference("wrappers", kind, model)
    expect_prints_reference(model, "wrappers", paste0("summary_", kind, "_fit.txt"))
    expect_prints_reference(loaded, "wrappers", paste0("summary_", kind, "_loaded.txt"))
    p = predict(loaded, wrappers_X[1:10, ])
    e = reference_numbers("wrappers", kind)
    expect_same_numbers(c(p$times, t(p$survival), t(p$survival_lower), t(p$survival_upper)),
      c(e$curves.times, e$curves.survival_mean, e$curves.survival_lower, e$curves.survival_upper), paste(kind, "survival curves"))
    expect_same_numbers(unlist(p$median_survival), c(e$curves.median_estimate, e$curves.median_lower, e$curves.median_upper),
      paste(kind, "median survival"))
    expect_same_numbers(c(summary_numbers(p$rmst), summary_numbers(p$average_rmst), p$rmst_horizon),
      c(e$curves.rmst_mean, e$curves.rmst_sd, e$curves.rmst_lower, e$curves.rmst_upper, e$curves.average_rmst_mean, e$curves.average_rmst_sd,
        e$curves.average_rmst_lower, e$curves.average_rmst_upper, e$curves.rmst_horizon), paste(kind, "rmst"))
    expect_same_numbers(unlist(p$average_survival[, -1]),
      c(e$curves.average_survival_mean, e$curves.average_survival_lower, e$curves.average_survival_upper), paste(kind, "average survival"))
    if (kind == "competing_risks"){
      expect_same_numbers(c(aperm(p$incidence, c(2, 1, 3)), aperm(p$incidence_lower, c(2, 1, 3)), aperm(p$incidence_upper, c(2, 1, 3))),
        c(e$curves.incidence_mean, e$curves.incidence_lower, e$curves.incidence_upper), "incidence")
      expect_same_numbers(c(p$average_incidence$estimate, p$average_incidence$lower, p$average_incidence$upper),
        c(e$curves.average_incidence_mean, e$curves.average_incidence_lower, e$curves.average_incidence_upper), "average incidence")
    }
    r = bart_machine_hazard_ratio(loaded, wrappers_X[1:10, ], wrappers_X[11:20, ])
    expect_same_numbers(c(r$estimate, r$median, r$lower, r$upper),
      c(e$hazard_ratio.mean, e$hazard_ratio.median, e$hazard_ratio.lower, e$hazard_ratio.upper), paste(kind, "hazard ratio"))
  })
}

test_that("recurrent events: R saves the reference file and predicts its numbers", {
  times = exact_fixture(file.path(reference_kinds_dir("wrappers"), "event_times.csv"), utils::read.csv)
  histories = lapply(seq_len(nrow(wrappers_data)), function(i) times$time[times$subject == i])
  model = do.call(bart_machine_recurrent, c(list(wrappers_X, histories, wrappers_data$end_time), wrappers_settings))
  loaded = fit_saves_the_reference("wrappers", "recurrent", model)
  expect_prints_reference(model, "wrappers", "summary_recurrent_fit.txt")
  expect_prints_reference(loaded, "wrappers", "summary_recurrent_loaded.txt")
  p = predict(loaded, wrappers_X[1:10, ], event_times = histories[1:10], end_time = wrappers_data$end_time[1:10])
  e = reference_numbers("wrappers", "recurrent")
  expect_same_numbers(c(p$records$subject - 1, p$records$num_previous, p$records$time_since, p$records$y),
    c(e$recurrent.record_subject, e$recurrent.record_num_previous, e$recurrent.record_time_since, e$recurrent.record_y), "records")
  expect_same_numbers(c(p$records$intensity, p$records$intensity_lower, p$records$intensity_upper, p$records$cumulative,
      p$records$cumulative_lower, p$records$cumulative_upper),
    c(e$recurrent.intensity_mean, e$recurrent.intensity_lower, e$recurrent.intensity_upper, e$recurrent.cumulative_mean,
      e$recurrent.cumulative_lower, e$recurrent.cumulative_upper), "intensity and cumulative intensity")
  expect_same_numbers(summary_numbers(p$expected_events),
    c(e$recurrent.expected_mean, e$recurrent.expected_sd, e$recurrent.expected_lower, e$recurrent.expected_upper), "expected events")
})

test_that("hurdle: R saves the reference file and predicts its numbers", {
  model = do.call(bart_machine_hurdle, c(list(wrappers_X, wrappers_data$y_hurdle), wrappers_settings))
  loaded = fit_saves_the_reference("wrappers", "hurdle", model)
  expect_prints_reference(model, "wrappers", "summary_hurdle_fit.txt")
  expect_prints_reference(loaded, "wrappers", "summary_hurdle_loaded.txt")
  p = predict(loaded, wrappers_X[1:10, ])$summary
  e = reference_numbers("wrappers", "hurdle")
  expect_same_numbers(c(p$y_hat, p$ci_lower, p$ci_upper, p$pi_lower, p$pi_upper, p$prob_zero, p$positive_mean),
    c(e$hurdle.mean, e$hurdle.lower, e$hurdle.upper, e$hurdle.pi_lower, e$hurdle.pi_upper, e$hurdle.prob_zero, e$hurdle.positive_mean), "hurdle")
})

## multiclass classification (bindings/reference/multiclass)
multiclass_data = exact_fixture(file.path(reference_kinds_dir("multiclass"), "data.csv"), function(file) utils::read.csv(file, stringsAsFactors = FALSE))
multiclass_X = data.frame(x1 = multiclass_data$x1, x2 = multiclass_data$x2, g = factor(multiclass_data$g, levels = c("a", "b", "c")))
multiclass_y = factor(multiclass_data$y, levels = c("hi", "lo", "mid"))

for (method in c("sequential", "probit_independent", "probit")){
  test_that(paste("multiclass", method, ": R saves the reference file and predicts its numbers"), {
    extra = switch(method, sequential = list(class_order = c("lo", "mid", "hi")), probit = list(reference_class = "lo"), list())
    model = do.call(bartMachine, c(list(multiclass_X, multiclass_y, num_trees = 10, num_burn_in = 50, num_samples = 100, num_chains = 2,
      seed = 7, multiclass_method = method, verbose = FALSE), extra))
    e = reference_numbers("multiclass", method)
    expect_same_numbers(model$p_hat_train, e$fit.p_hat_train, paste(method, "in-sample probabilities"))
    loaded = fit_saves_the_reference("multiclass", method, model)
    expect_prints_reference(model, "multiclass", paste0("summary_", method, "_fit.txt"))
    expect_prints_reference(loaded, "multiclass", paste0("summary_", method, "_loaded.txt"))
    expect_identical(loaded$y_levels, levels(multiclass_y))
    posterior = bart_machine_get_posterior(loaded, multiclass_X[1:10, ])
    expect_same_numbers(posterior$y_hat, e$probabilities.mean, paste(method, "probabilities"))
    expect_same_numbers(posterior$y_hat_posterior_samples, e$probabilities.draws, paste(method, "draws of the probabilities"))
    expect_same_numbers(calc_credible_intervals(loaded, multiclass_X[1:10, ]), e$credible_intervals, paste(method, "credible intervals"))
  })
}
