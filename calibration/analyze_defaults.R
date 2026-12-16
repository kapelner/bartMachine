#!/usr/bin/env Rscript
# Report for the bartMachine defaults study (calibration/defaults_study.sh, .github/workflows/defaults-study.yml):
# which of num_trees {50, 200} x num_burn_in {250, 1000} x dispersed_starts {FALSE, TRUE} x num_chains {1, 4, 8} x
# thin {1, 4} (48 configurations, 1000 kept draws in total each; thin = k runs k sweeps per kept draw after burn-in)
# should be bartMachine's default.
#
# Usage: Rscript calibration/analyze_defaults.R --in <dir with defaults-*.csv> [--report defaults-report.md]
#
# Input: run_study.R CSVs with the extra "config" column, t<trees>_b<burn-in>_d<TRUE|FALSE>_c<chains>_h<thin> (a
# label without _h<thin>, from before thinning was studied, is read as thin 1). Every configuration sees the same
# simulated data, replicates and folds (fixed seeds), so each is compared with the baseline, t50_b250_dFALSE_c4_h1
# (today's defaults on a 4-core machine: one chain per core, no thinning), cell by cell:
#   sim rmse_f       per simulation cell (component x setting x n, regression and misspecified regression): mean
#                    rmse_f over replicates / the baseline's; the median over cells, and the share of cells below 1
#   real RMSE        per real regression dataset: the mean over folds of rel_rmse_ranger / the baseline's. ranger's
#                    fit is the same in every configuration (same seed, data and threads), so this is the ratio of
#                    bartMachine's own RMSEs fold by fold. The median over datasets
#   Brier            per classification cell (simulations: component x setting x n, mean over replicates; real
#                    data: per dataset, mean over folds): Brier / the baseline's. Medians for simulations, real data
#                    and both pooled
#   coverage         over the well-specified simulation cells (setting "regression"): the mean over cells of
#                    |mean cov_pi_y - 0.95| and of |mean cov_ci_f - 0.95| (absolute, not relative to the baseline)
#   convergence      medians over every fit of rhat_max, rhat_sigsq (regression only), rhat_f_median and
#                    ess_bulk_f_median, and the mean of share_f_geweke_over_1.96. With one chain, R-hat compares only
#                    the two halves of that chain, and the Geweke statistic is the largest |z| over the chains, so
#                    it grows with the number of chains: read these across chain counts with care
#   time             median secs_bartmachine (reported only, but the last tie-break below: thin = 4 costs about 4
#                    times the post burn-in sampling time, so among tied configurations a thinned one wins only on
#                    convergence)
#
# Decision rule (mechanical, also printed in the report):
#   1. accuracy score = mean of (sim rmse_f ratio, real RMSE ratio, pooled Brier ratio), all medians relative to
#      the baseline; lower is better. A missing component is left out of the mean.
#   2. eligible = PI coverage error and CI coverage error each within COVERAGE_SLACK (0.01) of the best
#      configuration's.
#   3. among the eligible, those with an accuracy score within ACCURACY_TIE (0.005) of the lowest are tied; the tie
#      is broken by the lowest median rhat_max, and if those are within RHAT_TIE (0.005) of each other, by the lowest
#      median secs_bartmachine.

args <- commandArgs(trailingOnly = TRUE)
arg <- function(name, default) {
  i <- match(paste0("--", name), args)
  if (is.na(i)) default else args[i + 1]
}
in_dir <- arg("in", ".")
report <- arg("report", "defaults-report.md")

BASELINE <- "t50_b250_dFALSE_c4_h1"
COVERAGE_SLACK <- 0.01
ACCURACY_TIE <- 0.005
RHAT_TIE <- 0.005

files <- list.files(in_dir, pattern = "\\.csv$", full.names = TRUE, recursive = TRUE)
if (!length(files)) stop("no CSV files in ", in_dir)
d <- do.call(rbind, lapply(files, function(f) {
  x <- read.csv(f, stringsAsFactors = FALSE)
  if (!"config" %in% names(x)) { message("skipping ", f, ": no config column"); return(NULL) }
  x
}))
if (is.null(d) || !nrow(d)) stop("no defaults-study rows (config column) in ", in_dir)
d$value <- as.numeric(d$value)
# labels from before thinning was studied have no _h<thin>: they were not thinned
d$config <- ifelse(grepl("_h[0-9]+$", d$config), d$config, paste0(d$config, "_h1"))
errors <- d[d$metric == "error", ]
d <- d[is.finite(d$value) & d$metric != "error", ]

parse_config <- function(cfg) {
  m <- regmatches(cfg, regexec("^t([0-9]+)_b([0-9]+)_d(TRUE|FALSE)_c([0-9]+)(_h([0-9]+))?$", cfg))
  thin <- vapply(m, function(x) if (length(x) >= 7 && nzchar(x[7])) x[7] else "1", "")
  data.frame(config = cfg, num_trees = as.integer(vapply(m, `[`, "", 2)), burn_in = as.integer(vapply(m, `[`, "", 3)),
    dispersed = as.logical(vapply(m, `[`, "", 4)), chains = as.integer(vapply(m, `[`, "", 5)), thin = as.integer(thin),
    stringsAsFactors = FALSE)
}
configs <- parse_config(sort(unique(d$config)))
configs <- configs[order(configs$num_trees, configs$burn_in, configs$dispersed, configs$chains, configs$thin), ]
baseline <- BASELINE
if (!baseline %in% configs$config) {
  baseline <- configs$config[1]
  warning("baseline ", BASELINE, " not in the results; using ", baseline)
}

is_sim <- startsWith(d$component, "sim-")
cell_means <- function(sub, metric, by) {
  sub <- sub[sub$metric == metric, ]
  if (!nrow(sub)) return(NULL)
  aggregate(sub["value"], by = sub[c("config", by)], FUN = mean)
}
# per cell (or dataset): config's mean / baseline's mean, for the cells both have
ratio_to_baseline <- function(cm, by) {
  if (is.null(cm)) return(NULL)
  base <- cm[cm$config == baseline, c(by, "value")]
  names(base)[names(base) == "value"] <- "base"
  out <- merge(cm, base, by = by)
  out$ratio <- out$value / out$base
  out[is.finite(out$ratio), ]
}
# real data: per fold ratio first (paired on the same fold), then the mean over folds
fold_ratio <- function(sub, metric) {
  sub <- sub[sub$metric == metric, c("config", "component", "setting", "rep", "value")]
  if (!nrow(sub)) return(NULL)
  sub <- aggregate(sub["value"], by = sub[c("config", "component", "setting", "rep")], FUN = mean)
  base <- sub[sub$config == baseline, c("component", "setting", "rep", "value")]
  names(base)[4] <- "base"
  out <- merge(sub, base, by = c("component", "setting", "rep"))
  out$ratio <- out$value / out$base
  out <- out[is.finite(out$ratio), ]
  if (!nrow(out)) return(NULL)
  aggregate(out["ratio"], by = out[c("config", "component", "setting")], FUN = mean)
}
med_by_config <- function(x, col = "ratio") {
  if (is.null(x) || !nrow(x)) return(setNames(rep(NA_real_, nrow(configs)), configs$config))
  v <- tapply(x[[col]], x$config, median)
  setNames(v[configs$config], configs$config)
}
count_by_config <- function(x) {
  if (is.null(x) || !nrow(x)) return(setNames(rep(0L, nrow(configs)), configs$config))
  v <- tapply(x$ratio, x$config, length)
  v <- setNames(as.integer(v[configs$config]), configs$config)
  v[is.na(v)] <- 0L
  v
}

sim <- d[is_sim, ]
real <- d[!is_sim, ]
cell <- c("component", "setting", "n")

sim_rmse <- ratio_to_baseline(cell_means(sim[sim$setting %in% c("regression", "regression-misspecified"), ], "rmse_f", cell), cell)
sim_brier <- ratio_to_baseline(cell_means(sim[startsWith(sim$setting, "classification"), ], "brier", cell), cell)
real_rmse <- fold_ratio(real, "rel_rmse_ranger")
real_brier <- fold_ratio(real, "brier")

well <- sim[sim$setting == "regression", ]
coverage_error <- function(metric) {
  cm <- cell_means(well, metric, cell)
  # only the cells the baseline has, so every configuration is judged on the same cells
  if (!is.null(cm)) cm <- merge(cm, unique(cm[cm$config == baseline, cell, drop = FALSE]), by = cell)
  if (is.null(cm) || !nrow(cm)) return(setNames(rep(NA_real_, nrow(configs)), configs$config))
  v <- tapply(abs(cm$value - 0.95), cm$config, mean)
  setNames(v[configs$config], configs$config)
}
fit_median <- function(metric, fun = median) {
  sub <- d[d$metric == metric, ]
  if (!nrow(sub)) return(setNames(rep(NA_real_, nrow(configs)), configs$config))
  v <- tapply(sub$value, sub$config, fun)
  setNames(v[configs$config], configs$config)
}

s <- configs
s$sim_rmse_f <- med_by_config(sim_rmse)
s$sim_rmse_cells <- count_by_config(sim_rmse)
s$sim_share_better <- if (is.null(sim_rmse)) NA_real_ else
  setNames(tapply(sim_rmse$ratio < 1, sim_rmse$config, mean)[configs$config], configs$config)
s$real_rmse <- med_by_config(real_rmse)
s$real_rmse_datasets <- count_by_config(real_rmse)
s$brier_sim <- med_by_config(sim_brier)
s$brier_real <- med_by_config(real_brier)
pooled_brier <- rbind(if (!is.null(sim_brier)) sim_brier[c("config", "ratio")], if (!is.null(real_brier)) real_brier[c("config", "ratio")])
s$brier_all <- med_by_config(pooled_brier)
s$pi_cov_err <- coverage_error("cov_pi_y")
s$ci_cov_err <- coverage_error("cov_ci_f")
s$real_cov_pi <- {
  sub <- real[real$metric == "cov_pi_y", ]
  if (!nrow(sub)) NA_real_ else {
    per <- aggregate(sub["value"], by = sub[c("config", "component", "setting")], FUN = mean)
    setNames(tapply(per$value, per$config, median)[configs$config], configs$config)
  }
}
s$rhat_max <- fit_median("rhat_max")
s$rhat_sigsq <- fit_median("rhat_sigsq")
s$rhat_f <- fit_median("rhat_f_median")
s$ess_f <- fit_median("ess_bulk_f_median")
s$geweke_share <- fit_median("share_f_geweke_over_1.96", mean)
s$secs <- fit_median("secs_bartmachine")
s$errors <- vapply(s$config, function(cf) sum(errors$config == cf), integer(1))

acc <- cbind(s$sim_rmse_f, s$real_rmse, s$brier_all)
s$accuracy <- apply(acc, 1, function(v) if (all(is.na(v))) NA_real_ else mean(v, na.rm = TRUE))

# ---- decision rule ----------------------------------------------------------------------------------------------
best_pi <- suppressWarnings(min(s$pi_cov_err, na.rm = TRUE))
best_ci <- suppressWarnings(min(s$ci_cov_err, na.rm = TRUE))
within <- function(v, best) if (is.finite(best)) !is.na(v) & v <= best + COVERAGE_SLACK else rep(TRUE, length(v))
s$eligible <- within(s$pi_cov_err, best_pi) & within(s$ci_cov_err, best_ci) & !is.na(s$accuracy)
pick <- NA_character_
tied <- character()
if (any(s$eligible)) {
  e <- s[s$eligible, ]
  e <- e[e$accuracy <= min(e$accuracy) + ACCURACY_TIE, ]
  tied <- e$config
  if (nrow(e) > 1 && any(is.finite(e$rhat_max))) {
    r <- ifelse(is.na(e$rhat_max), Inf, e$rhat_max)
    e <- e[r <= min(r) + RHAT_TIE, ]
  }
  if (nrow(e) > 1) e <- e[order(ifelse(is.na(e$secs), Inf, e$secs)), ]
  pick <- e$config[1]
}
s$rank <- NA_integer_
ord <- order(!s$eligible, s$accuracy, ifelse(is.na(s$rhat_max), Inf, s$rhat_max), ifelse(is.na(s$secs), Inf, s$secs))
s$rank[ord] <- seq_along(ord)

# ---- report -----------------------------------------------------------------------------------------------------
lines <- character()
emit <- function(...) lines <<- c(lines, paste0(...))
fmt <- function(x, digits = 3) ifelse(is.na(x), "NA", formatC(as.numeric(x), format = "f", digits = digits))
describe <- function(cfg) {
  p <- parse_config(cfg)
  sprintf("num_trees = %d, num_burn_in = %d, dispersed_starts = %s, num_chains = %d, thin = %d", p$num_trees, p$burn_in,
    p$dispersed, p$chains, p$thin)
}
table_rows <- function(x, cols, headers) {
  emit("| ", paste(headers, collapse = " | "), " |")
  emit("|", strrep("---|", length(headers)))
  for (i in seq_len(nrow(x))) emit("| ", paste(vapply(cols, function(cl) {
    v <- x[[cl]][i]
    if (is.character(v)) v else if (is.logical(v)) (if (isTRUE(v)) "yes" else if (isFALSE(v)) "no" else "NA") else
      if (cl %in% c("sim_rmse_cells", "real_rmse_datasets", "errors", "rank", "num_trees", "burn_in", "chains", "thin")) as.character(v)
      else if (cl %in% c("secs", "ess_f")) fmt(v, 1) else fmt(v)
  }, character(1)), collapse = " | "), " |")
  emit("")
}

emit("# bartMachine defaults study")
emit("")
emit("Commit `", Sys.getenv("GITHUB_SHA", "local"), "`, ", format(Sys.time(), "%Y-%m-%d %H:%M UTC", tz = "UTC"),
  ". ", nrow(configs), " configurations, ", length(unique(d$component)), " components (",
  paste(sort(unique(d$component)), collapse = ", "), "). Every fit keeps 1000 draws in total, shared among its chains;",
  " with thin = k (`_h<k>` in the labels) each chain runs k sweeps after burn-in per kept draw.",
  " Ratios are relative to the baseline `", baseline, "` (", describe(baseline), "; today's defaults on a 4-core",
  " machine): below 1 is better than the baseline.")
emit("")
emit("## Decision rule")
emit("")
emit("1. Accuracy score = mean of three medians relative to the baseline: simulation `rmse_f` (per cell: component x",
  " setting x n, regression and misspecified regression, mean over replicates), real-data RMSE (per dataset: mean over",
  " folds of `rel_rmse_ranger` / the baseline's on the same fold; ranger's fit is identical in every configuration, so",
  " this is the ratio of bartMachine's own RMSEs) and Brier score (simulation classification cells and real",
  " classification datasets pooled). Lower is better; a part with no data is left out of the mean.")
emit("2. Eligible: mean |PI coverage - 0.95| and mean |CI coverage of f - 0.95| over the well-specified simulation",
  " cells each within ", COVERAGE_SLACK, " of the best configuration's.")
emit("3. Among the eligible, configurations whose accuracy score is within ", ACCURACY_TIE, " of the lowest are tied;",
  " ties go to the lowest median `rhat_max`, and if those are within ", RHAT_TIE, ", to the lowest median seconds per fit.")
emit("")
emit("`thin` is one of the configuration settings like the others: a thinned configuration is chosen only if it is",
  " eligible and tied on accuracy and then has the lowest `rhat_max` (or, within ", RHAT_TIE, ", is fastest, which a",
  " thinned configuration rarely is).")
emit("")
emit("## Recommendation")
emit("")
if (is.na(pick)) emit("No configuration is eligible (missing coverage or accuracy data).") else {
  emit("**`", pick, "`**: ", describe(pick), ".")
  emit("")
  emit("Tied on accuracy before the convergence / time tie-break: ", paste0("`", tied, "`", collapse = ", "), ".")
  p <- parse_config(pick)
  emit("")
  emit("The package default `num_chains = NULL` runs one chain per core (the baseline's 4 = a 4-core machine); a",
    " default of ", p$chains, " would fix the chain count whatever the number of cores.")
  if (p$thin > 1) {
    emit("")
    emit("A default of `thin = ", p$thin, "` would make every fit's post burn-in sampling about ", p$thin,
      " times as long (no extra memory or prediction time).")
  }
}
if (nrow(errors)) {
  tab <- table(paste(errors$config, errors$setting))
  emit("")
  emit("Fits that errored (config, dataset: count): ", paste(sprintf("`%s`: %d", names(tab), as.integer(tab)),
    collapse = ", "), ".")
}
emit("")
emit("## Ranked configurations")
emit("")
emit("Sorted by eligibility, then accuracy score, `rhat_max` and time. Columns: accuracy score; simulation `rmse_f`",
  " median ratio; real-data RMSE median ratio; pooled Brier median ratio; coverage error (mean over cells of |coverage - 0.95|) of 95% prediction",
  " intervals for y and credible intervals for f in the well-specified simulations; median `rhat_max`; median",
  " seconds per fit.")
emit("")
ranked <- s[order(s$rank), ]
table_rows(ranked, c("rank", "config", "thin", "eligible", "accuracy", "sim_rmse_f", "real_rmse", "brier_all", "pi_cov_err",
  "ci_cov_err", "rhat_max", "secs"),
  c("rank", "config", "thin", "eligible", "accuracy score", "sim rmse_f", "real RMSE", "Brier", "PI cov error",
    "CI cov error", "rhat_max", "secs"))
emit("## All configurations")
emit("")
emit("### Accuracy (ratios to the baseline)")
emit("")
emit("`sim cells` / `datasets`: how many simulation cells / real regression datasets the median is over.",
  " `share better`: share of simulation cells with `rmse_f` below the baseline's.")
emit("")
table_rows(s, c("config", "sim_rmse_f", "sim_share_better", "sim_rmse_cells", "real_rmse", "real_rmse_datasets",
  "brier_sim", "brier_real", "brier_all", "errors"),
  c("config", "sim rmse_f", "share better", "sim cells", "real RMSE", "datasets", "Brier sim", "Brier real",
    "Brier pooled", "errors"))
emit("### Calibration")
emit("")
emit("Coverage error: the mean over the well-specified simulation cells of |mean coverage - 0.95|; real-data PI coverage is the median",
  " over datasets of the mean over folds (reported only).")
emit("")
table_rows(s, c("config", "pi_cov_err", "ci_cov_err", "real_cov_pi"),
  c("config", "PI cov error (sim)", "CI cov error (sim)", "PI coverage (real)"))
emit("### Convergence and time")
emit("")
emit("Medians over every fit. With one chain, R-hat compares only the two halves of the chain; the Geweke share",
  " (mean share of f(x) rows with max |z| over chains above 1.96) rises with the number of chains, since it is a",
  " maximum over chains.")
emit("")
table_rows(s, c("config", "thin", "rhat_max", "rhat_sigsq", "rhat_f", "ess_f", "geweke_share", "secs"),
  c("config", "thin", "rhat_max", "rhat_sigsq", "rhat_f_median", "ESS f (bulk)", "Geweke share", "secs per fit"))

emit("### Effect of thinning")
emit("")
emit("Each thinned configuration against the same settings without thinning (`_h1`): its accuracy score, median",
  " `rhat_max`, median bulk ESS of f and median seconds per fit, and the ratios (or, for `rhat_max`, the difference) to",
  " the unthinned one.")
emit("")
thinned <- s[s$thin > 1, ]
if (nrow(thinned)) {
  unthinned_label <- sub("_h[0-9]+$", "_h1", thinned$config)
  u <- s[match(unthinned_label, s$config), ]
  te <- data.frame(config = thinned$config, unthinned = unthinned_label, accuracy = thinned$accuracy,
    accuracy_ratio = thinned$accuracy / u$accuracy, rhat_max = thinned$rhat_max, rhat_diff = thinned$rhat_max - u$rhat_max,
    ess_f = thinned$ess_f, ess_ratio = thinned$ess_f / u$ess_f, secs = thinned$secs, secs_ratio = thinned$secs / u$secs,
    stringsAsFactors = FALSE)
  table_rows(te, c("config", "unthinned", "accuracy", "accuracy_ratio", "rhat_max", "rhat_diff", "ess_f", "ess_ratio",
    "secs", "secs_ratio"),
    c("config", "vs", "accuracy score", "accuracy ratio", "rhat_max", "rhat_max diff", "ESS f (bulk)", "ESS ratio",
      "secs", "secs ratio"))
} else {
  emit("No thinned configurations in the results.")
  emit("")
}

writeLines(lines, report)
write.csv(s, sub("\\.md$", ".csv", report), row.names = FALSE)
cat(sprintf("%d configurations -> %s; recommendation: %s\n", nrow(configs), report, pick))
