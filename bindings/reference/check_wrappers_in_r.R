# Checks the reference models of wrappers/ against R: R fits each from data.csv with the settings of options.txt and must save the same
# bytes, and predict() of R on each file must give the numbers of its *_predictions.txt, exactly.
# Rscript check_wrappers_in_r.R (with R_LIBS naming a library where bartMachine of this tree is installed)
suppressMessages(library(bartMachine))
args = commandArgs(FALSE)
here = file.path(dirname(normalizePath(sub("^--file=", "", args[grep("^--file=", args)]))), "wrappers")
d = read.csv(file.path(here, "data.csv"), stringsAsFactors = FALSE, colClasses = c(g = "character"))
X = data.frame(x1 = d$x1, x2 = d$x2, g = factor(d$g, levels = c("a", "b", "c")))
h = read.csv(file.path(here, "event_times.csv"))
histories = lapply(seq_len(nrow(d)), function(i) h$time[h$subject == i])
s = list(num_trees = 10, num_burn_in = 50, num_samples = 100, num_chains = 2, seed = 7, sparse = TRUE) #options.txt
expected = function(kind){
  l = strsplit(readLines(file.path(here, paste0(kind, "_predictions.txt"))), " ")
  setNames(lapply(l, function(v) as.numeric(v[-1])), vapply(l, `[`, "", 1))
}
failures = 0
same = function(label, a, b){
  a = as.numeric(unlist(a)); b = as.numeric(unlist(b))
  ok = identical(a, b)
  if (!ok) failures <<- failures + 1
  cat(sprintf("%-55s %s\n", label, if (ok) "identical" else "DIFFERENT"))
}
fitted = function(kind, model){
  file = tempfile(fileext = ".bart")
  bart_machine_save(model, file)
  same(paste(kind, "file of R's fit = reference file"), as.integer(readBin(file, "raw", file.size(file))),
       as.integer(readBin(file.path(here, paste0(kind, ".bart")), "raw", file.size(file.path(here, paste0(kind, ".bart"))))))
  bart_machine_load(file.path(here, paste0(kind, ".bart")))
}
summary_of = function(frame) c(frame$estimate, frame$sd, frame$lower, frame$upper)

m = fitted("causal", do.call(bart_machine_causal, c(list(X, d$treatment, d$y), s)))
p = predict(m, X[1:10, ]); e = expected("causal")
same("causal effects", c(p$cate$estimate, p$cate$sd, p$cate$lower, p$cate$upper, p$cate_draws, p$mu_0, p$mu_1),
     c(e$effects.cate_mean, e$effects.cate_sd, e$effects.cate_lower, e$effects.cate_upper, e$effects.cate_draws, e$effects.mu_0, e$effects.mu_1))

m = fitted("causal_sparse_covariates_only", do.call(bart_machine_causal, c(list(X, d$treatment, d$y, sparse_covariates_only = TRUE), s)))
p = predict(m, X[1:10, ]); e = expected("causal_sparse_covariates_only")
same("causal effects, sparse_covariates_only", c(p$cate$estimate, p$cate$sd, p$cate$lower, p$cate$upper, p$cate_draws, p$mu_0, p$mu_1),
     c(e$effects.cate_mean, e$effects.cate_sd, e$effects.cate_lower, e$effects.cate_upper, e$effects.cate_draws, e$effects.mu_0, e$effects.mu_1))

for (kind in c("survival", "competing_risks")){
  fit = if (kind == "survival") bart_machine_survival else bart_machine_competing_risks
  m = fitted(kind, do.call(fit, c(list(X, d$time, if (kind == "survival") d$event else d$cause, num_time_points = 8), s)))
  p = predict(m, X[1:10, ]); e = expected(kind)
  same(paste(kind, "times and survival curves"), c(p$times, t(p$survival), t(p$survival_lower), t(p$survival_upper)),
       c(e$curves.times, e$curves.survival_mean, e$curves.survival_lower, e$curves.survival_upper))
  same(paste(kind, "median survival"), unlist(p$median_survival), c(e$curves.median_estimate, e$curves.median_lower, e$curves.median_upper))
  same(paste(kind, "rmst, average rmst, horizon"), c(summary_of(p$rmst), summary_of(p$average_rmst), p$rmst_horizon),
       c(e$curves.rmst_mean, e$curves.rmst_sd, e$curves.rmst_lower, e$curves.rmst_upper, e$curves.average_rmst_mean, e$curves.average_rmst_sd,
         e$curves.average_rmst_lower, e$curves.average_rmst_upper, e$curves.rmst_horizon))
  same(paste(kind, "average survival"), unlist(p$average_survival[, -1]),
       c(e$curves.average_survival_mean, e$curves.average_survival_lower, e$curves.average_survival_upper))
  if (kind == "competing_risks"){
    same("competing_risks incidence", c(aperm(p$incidence, c(2, 1, 3)), aperm(p$incidence_lower, c(2, 1, 3)), aperm(p$incidence_upper, c(2, 1, 3))),
         c(e$curves.incidence_mean, e$curves.incidence_lower, e$curves.incidence_upper))
    same("competing_risks average incidence", c(p$average_incidence$estimate, p$average_incidence$lower, p$average_incidence$upper),
         c(e$curves.average_incidence_mean, e$curves.average_incidence_lower, e$curves.average_incidence_upper))
  }
  r = bart_machine_hazard_ratio(m, X[1:10, ], X[11:20, ])
  same(paste(kind, "hazard ratio"), c(r$estimate, r$median, r$lower, r$upper),
       c(e$hazard_ratio.mean, e$hazard_ratio.median, e$hazard_ratio.lower, e$hazard_ratio.upper))
}

m = fitted("recurrent", do.call(bart_machine_recurrent, c(list(X, histories, d$end_time), s)))
p = predict(m, X[1:10, ], event_times = histories[1:10], end_time = d$end_time[1:10]); e = expected("recurrent")
same("recurrent records", c(p$records$subject - 1, p$records$num_previous, p$records$time_since, p$records$y),
     c(e$recurrent.record_subject, e$recurrent.record_num_previous, e$recurrent.record_time_since, e$recurrent.record_y))
same("recurrent intensity and cumulative", c(p$records$intensity, p$records$intensity_lower, p$records$intensity_upper, p$records$cumulative,
                                             p$records$cumulative_lower, p$records$cumulative_upper),
     c(e$recurrent.intensity_mean, e$recurrent.intensity_lower, e$recurrent.intensity_upper, e$recurrent.cumulative_mean,
       e$recurrent.cumulative_lower, e$recurrent.cumulative_upper))
same("recurrent expected events", summary_of(p$expected_events),
     c(e$recurrent.expected_mean, e$recurrent.expected_sd, e$recurrent.expected_lower, e$recurrent.expected_upper))

m = fitted("hurdle", do.call(bart_machine_hurdle, c(list(X, d$y_hurdle), s)))
p = predict(m, X[1:10, ])$summary; e = expected("hurdle")
same("hurdle", c(p$y_hat, p$ci_lower, p$ci_upper, p$pi_lower, p$pi_upper, p$prob_zero, p$positive_mean),
     c(e$hurdle.mean, e$hurdle.lower, e$hurdle.upper, e$hurdle.pi_lower, e$hurdle.pi_upper, e$hurdle.prob_zero, e$hurdle.positive_mean))
cat(if (failures == 0) "RESULT all identical\n" else sprintf("RESULT %d DIFFERENT\n", failures))
quit(status = failures > 0)
