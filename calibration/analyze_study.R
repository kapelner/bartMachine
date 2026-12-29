#!/usr/bin/env Rscript
# Pools the CSVs written by run_study.R into a Markdown report and applies the study's gate.
#
# Usage: Rscript calibration/analyze_study.R --in <dir with *.csv> [--report calibration-report.md]
#
# Gate: in the well-specified simulations (setting "regression": the data really have constant-variance Gaussian
# noise, so a correct sampler must give 95% prediction intervals that cover 95% of new y), coverage must not be
# significantly low. The unit is one replicate's coverage, so points sharing a posterior are not treated as
# independent. A cell fails when a one-sided t-test of mean coverage < 0.95 is significant at Bonferroni level
# 0.01 / (number of gated cells) AND the mean is below 0.93 (a practical margin).
# Not gated, reported only: misspecified simulations and real data (heteroskedastic or heavy-tailed noise is a real
# limitation of BART's single sigma, not a bug), credible-interval coverage of f (known to under-cover somewhat),
# classification calibration, and the approximate SBC ranks.
# A second gate, of the same form, for bart_machine_update() (component sim-update, setting few-of-200-drift): the error of f of the model updated in chunks, divided by
# the full fit's of the same replicate, must not be significantly above 1 (one-sided t-test of the mean logarithm, level 0.01) AND above 1.15 on average. It was 1.3 to 1.6 before
# the update was repaired and is about 1.02 now (calibration/model_update/drift/). The other settings of sim-update are reported only.
# A fit that errored (metric "error") in a repository dataset or simulation also fails the run, since it usually
# means a crash or out-of-memory regression; errors in the downloaded collections (ctr23, pmlb) are reported only,
# since they can be network failures. Exits with status 1 when the run fails.

args <- commandArgs(trailingOnly = TRUE)
arg <- function(name, default) {
  i <- match(paste0("--", name), args)
  if (is.na(i)) default else args[i + 1]
}
in_dir <- arg("in", ".")
report <- arg("report", "calibration-report.md")

files <- list.files(in_dir, pattern = "\\.csv$", full.names = TRUE, recursive = TRUE)
if (!length(files)) stop("no CSV files in ", in_dir)
d <- do.call(rbind, lapply(files, read.csv, stringsAsFactors = FALSE))
d <- d[!is.na(d$value) | d$metric == "error", ]

# Sampling efficiency, derived per fit from metrics already recorded: the median bulk ESS of f(x) over the test rows
# divided by the fit's wall seconds (ess_per_sec_<pkg>) and CPU seconds (ess_per_cpu_sec_<pkg>). bartMachine's ESS is
# ess_bulk_f_test_median, a competitor's ess_bulk_f_test_median_<pkg>; both come from the same implementation
# (competitors.R's convergence_from_draws), so a package enters only where its draws were diagnosed.
derive_efficiency <- function(d) {
  ess <- d[grepl("^ess_bulk_f_test_median", d$metric), ]
  if (!nrow(ess)) return(d)
  ess$key <- sub("^ess_bulk_f_test_median_?", "", ess$metric)
  ess$key[ess$key == ""] <- "bartmachine"
  out <- list()
  for (den in c("secs", "cpu")) {
    t <- d[startsWith(d$metric, paste0(den, "_")), ]
    if (!nrow(t)) next
    t$key <- sub(paste0("^", den, "_"), "", t$metric)
    m <- merge(ess, t, by = c("component", "setting", "n", "rep", "key"), suffixes = c("", ".den"))
    m <- m[is.finite(m$value) & is.finite(m$value.den) & m$value.den > 0, ]
    if (!nrow(m)) next
    name <- if (den == "secs") "ess_per_sec_" else "ess_per_cpu_sec_"
    out[[den]] <- data.frame(component = m$component, setting = m$setting, n = m$n, rep = m$rep,
      metric = paste0(name, m$key), value = m$value / m$value.den, stringsAsFactors = FALSE)
  }
  if (length(out)) rbind(d, do.call(rbind, out)[, names(d)]) else d
}
d <- derive_efficiency(d)

lines <- character()
emit <- function(...) lines <<- c(lines, paste0(...))
fmt <- function(x, digits = 3) ifelse(is.na(x), "NA", formatC(as.numeric(x), format = "f", digits = digits))
mean_se <- function(v) {
  v <- v[is.finite(v)]
  if (!length(v)) return("")
  if (length(v) == 1) return(fmt(v))
  sprintf("%s ± %s", fmt(mean(v)), fmt(sd(v) / sqrt(length(v))))
}

table_of <- function(sub, metrics, by = c("component", "setting", "n")) {
  sub <- sub[sub$metric %in% metrics, ]
  if (!nrow(sub)) return(invisible())
  metrics <- metrics[metrics %in% sub$metric]
  keys <- unique(sub[, by, drop = FALSE])
  keys <- keys[do.call(order, unname(as.list(keys))), , drop = FALSE]
  emit("| ", paste(c(by, metrics, "reps"), collapse = " | "), " |")
  emit("|", strrep("---|", length(by) + length(metrics) + 1))
  for (i in seq_len(nrow(keys))) {
    cell <- merge(sub, keys[i, , drop = FALSE])
    vals <- vapply(metrics, function(m) mean_se(cell$value[cell$metric == m]), character(1))
    emit("| ", paste(c(unlist(keys[i, , drop = FALSE]), vals, length(unique(cell$rep))), collapse = " | "), " |")
  }
  emit("")
}

# For a collection: in how many datasets bartMachine beats each baseline, and the median ratio
collection_summary <- function(sub, metrics) {
  sub <- sub[sub$metric %in% metrics & is.finite(sub$value), ]
  if (!nrow(sub)) return(invisible())
  per_dataset <- aggregate(value ~ setting + metric, data = sub, FUN = mean)
  emit("| ratio | datasets | median | bartMachine better (ratio < 1) |")
  emit("|---|---|---|---|")
  for (m in metrics) {
    v <- per_dataset$value[per_dataset$metric == m]
    if (!length(v)) next
    emit("| ", m, " | ", length(v), " | ", fmt(median(v)), " | ", sum(v < 1), " of ", length(v), " |")
  }
  emit("")
}

emit("# bartMachine calibration study")
emit("")
emit("Commit `", Sys.getenv("GITHUB_SHA", "local"), "`, ", format(Sys.time(), "%Y-%m-%d %H:%M UTC", tz = "UTC"),
  ". Cells show mean ± standard error over replicates (simulations) or folds (real data). `rel_rmse_*` is",
  " bartMachine's RMSE divided by `lm`'s / `randomForest`'s / `ranger`'s: below 1 means bartMachine is more accurate.",
  " Every bartMachine fit uses 200 trees, 250 burn-in and the default `dispersed_starts = FALSE` (each chain starts from",
  " stumps). It keeps 1000 draws, and 1500 at the defaults for two classes (since 2.3.0: the package's default with a sampled k).")
emit("")

sims <- d[startsWith(d$component, "sim-"), ]
reg_metrics <- c("rmse_f", "rel_rmse_lm", "rel_rmse_rf", "rel_rmse_ranger")
cov_metrics <- c("cov_pi_y", "cov_ci_f", "width_pi", "width_ci", "cov_ci_f_ranger", "width_ci_ranger")
cls_metrics <- c("brier", "brier_const", "brier_ranger", "log_loss", "log_loss_const", "log_loss_ranger", "ece", "mae_p",
  "cov_ci_p", "width_ci_p")

emit("## Simulations: point accuracy (true f known)")
emit("")
table_of(sims[sims$setting %in% c("regression", "regression-misspecified"), ], reg_metrics)

emit("## Simulations: uncertainty calibration, well specified (gated)")
emit("")
emit("Constant-variance Gaussian noise, as BART assumes. Nominal coverage 0.95 for both intervals. `cov_ci_f_ranger` is",
  " the coverage of ranger's 95% confidence interval (prediction ± 1.96 infinitesimal-jackknife standard errors).")
emit("")
table_of(sims[sims$setting == "regression", ], cov_metrics)

emit("## Simulations: uncertainty calibration, misspecified (reported only)")
emit("")
emit("`sim-hetero`: noise sd rises with x1, so one sigma should over-cover where the noise is low and under-cover",
  " where it is high, whatever the pooled coverage. `sim-heavytail`: t(3) noise.")
emit("")
table_of(sims[sims$setting == "regression-misspecified", ], c(cov_metrics, "cov_pi_y_low", "cov_pi_y_mid", "cov_pi_y_high"))

emit("## Simulations: classification calibration (true P(y = 1 | x) known)")
emit("")
table_of(sims[sims$setting == "classification", ], cls_metrics)
emit("Imbalanced (about 7% positives):")
emit("")
table_of(sims[sims$setting == "classification-imbalanced", ], cls_metrics)

sbc <- d[d$component == "sbc" & d$metric == "rank_f", ]
if (nrow(sbc)) {
  emit("## Simulation-based calibration (approximate; f drawn from the BART tree prior)")
  emit("")
  L <- 99
  counts <- table(cut(sbc$value, breaks = seq(-0.5, L + 0.5, length.out = 11)))
  chi <- suppressWarnings(chisq.test(as.numeric(counts)))
  emit("Ranks of the true f(x*) among ", L, " thinned posterior draws, ", nrow(sbc), " points from ",
    length(unique(sbc$rep)), " prior draws, in 10 bins. A calibrated posterior gives a flat histogram; a U shape means",
    " intervals that are too narrow, a hump too wide. Chi-square uniformity p = ", fmt(chi$p.value, 4),
    " (reported only: points from one fit are not independent, and the fitted prior only approximates the simulated one).")
  emit("")
  emit("```")
  for (b in seq_along(counts)) {
    emit(sprintf("%-14s %5d %s", names(counts)[b], counts[b], strrep("#", round(60 * counts[b] / max(counts)))))
  }
  emit("```")
  emit("")
}

is_downloaded <- function(comp) startsWith(comp, "bench-ctr23-") | startsWith(comp, "bench-pmlb-")
real_sections <- list(
  list(title = "Repository datasets", match = function(comp) comp %in% c("bench-small", "bench-large", "bench-highdim", "bench-missing", "bench-letters")),
  list(title = "OpenML-CTR23 (35 curated regression tasks)", match = function(comp) startsWith(comp, "bench-ctr23-")),
  list(title = "PMLB binary classification", match = function(comp) startsWith(comp, "bench-pmlb-"))
)
for (section in real_sections) {
  sub <- d[section$match(d$component) & d$metric != "error", ]
  if (!nrow(sub)) next
  emit("## Real data: ", section$title, " (10-fold cross-validation)")
  emit("")
  collection_summary(sub, c("rel_rmse_lm", "rel_rmse_rf", "rel_rmse_ranger"))
  cls <- sub[sub$metric %in% c("brier", "brier_ranger"), ]
  if (nrow(cls)) {
    wide <- reshape(aggregate(value ~ setting + metric, cls, mean), idvar = "setting", timevar = "metric", direction = "wide")
    r <- wide$value.brier / wide$value.brier_ranger
    emit("Brier score ratio bartMachine / ranger over ", length(r), " datasets: median ", fmt(median(r)),
      ", bartMachine better in ", sum(r < 1), ".")
    emit("")
  }
  table_of(sub, c("rel_rmse_lm", "rel_rmse_rf", "rel_rmse_ranger", "cov_pi_y"), by = c("setting", "n"))
  table_of(sub, c("brier", "brier_const", "brier_ranger", "log_loss", "log_loss_const", "log_loss_ranger", "ece"), by = c("setting", "n"))
}

# The models built on the fits (2.3.0): their section is written by calibration/study_wrappers.R
wrappers_file <- file.path(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))), "study_wrappers.R")
if (file.exists(wrappers_file)) { source(wrappers_file); report_wrappers(d) }

# Between-chain convergence of bartMachine's own fits (recorded by run_study.R's convergence_metrics())
conv_metrics <- c("rhat_max", "rhat_sigsq", "rhat_leaves", "rhat_f_median", "share_f_rhat_over_1.01",
  "ess_bulk_sigsq", "ess_bulk_leaves", "ess_bulk_f_median", "geweke_sigsq", "geweke_leaves", "geweke_f_median",
  "share_f_geweke_over_1.96")
conv <- d[d$metric %in% conv_metrics & is.finite(d$value), ]
if (nrow(conv)) {
  emit("## Convergence across chains (reported only, never gated)")
  emit("")
  emit("From `bart_machine_convergence_diagnostics()` on every bartMachine fit: 4 chains, each with 250 burn-in",
    " iterations and 250 kept draws (375 for two classes), started from stumps (the default `dispersed_starts = FALSE`).",
    " Rank-normalised split R-hat and bulk effective sample size (ESS) of Vehtari et al. (2021) for sigma^2",
    " (regression), the number of leaves of the sum of trees per sweep, and f(x) at 20 training rows (on the probit",
    " scale for classification). `rhat_max` is the largest R-hat of the fit and `share_f_rhat_over_1.01` the share of",
    " the 20 rows whose R-hat is above the usual 1.01 threshold. BART chains mix slowly, so R-hat values above 1.01",
    " are common at these chain lengths; the ESS is out of 1000 draws, 1500 for two classes (bulk ESS of at least 400 for 4 chains is the",
    " usual target). `geweke_*` is the Geweke (1992) within-chain test: the z-score of the mean of the first 10% of a",
    " chain's draws against the mean of its last 50%, as `coda::geweke.diag()`; each value is the largest |z| over the",
    " 4 chains, and `share_f_geweke_over_1.96` the share of rows where it is above 1.96. Even for 4 chains that have",
    " converged that share is about 19% (the largest of 4 |z| values exceeds 1.96 by chance), and on short, strongly",
    " autocorrelated chains the test flags more often still.")
  emit("")
  emit("Simulations:")
  emit("")
  table_of(conv[startsWith(conv$component, "sim-"), ], conv_metrics)
  real_conv <- conv[startsWith(conv$component, "bench-"), ]
  if (nrow(real_conv)) {
    emit("Real data, per collection: medians over datasets of each dataset's mean over folds, and the share of fits",
      " (folds) whose largest R-hat is at most 1.01, 1.05 and 1.1:")
    emit("")
    collection_of <- function(comp) ifelse(startsWith(comp, "bench-ctr23-"), "OpenML-CTR23",
      ifelse(startsWith(comp, "bench-pmlb-"), "PMLB binary classification", "Repository datasets"))
    real_conv$collection <- collection_of(real_conv$component)
    emit("| collection | datasets | fits | ", paste(conv_metrics, collapse = " | "),
      " | rhat_max <= 1.01 | <= 1.05 | <= 1.1 |")
    emit("|", strrep("---|", 3 + length(conv_metrics) + 3))
    for (cl in sort(unique(real_conv$collection))) {
      sub <- real_conv[real_conv$collection == cl, ]
      per_dataset <- aggregate(value ~ setting + metric, data = sub, FUN = mean)
      med <- vapply(conv_metrics, function(m) {
        v <- per_dataset$value[per_dataset$metric == m]
        if (length(v)) fmt(median(v)) else ""
      }, character(1))
      rmax <- sub$value[sub$metric == "rhat_max"]
      shares <- vapply(c(1.01, 1.05, 1.1), function(t) fmt(mean(rmax <= t)), character(1))
      emit("| ", cl, " | ", length(unique(sub$setting)), " | ", length(rmax), " | ", paste(med, collapse = " | "),
        " | ", paste(shares, collapse = " | "), " |")
    }
    emit("")
  }
}

# bartMachine's missing-data handling, reported apart from the comparisons (which all use mean-imputed data in
# bench-missing, since no other method handles missing values)
mh_metrics <- c("rel_rmse_missing_handling", "cov_pi_y_missing_handling", "rel_brier_missing_handling",
  "rel_log_loss_missing_handling")
mh_dummies_metrics <- paste0(mh_metrics, "_dummies")  # the variant with use_missing_data_dummies_as_covars = TRUE
mh <- d[d$metric %in% c(mh_metrics, mh_dummies_metrics), ]
if (nrow(mh)) {
  emit("## bartMachine's missing-data handling")
  emit("")
  emit("bartMachine with `use_missing_data = TRUE` on the data with missing values, against bartMachine on the",
    " mean-imputed data that every comparison in bench-missing uses. `rel_rmse_missing_handling` (regression) and",
    " `rel_brier_missing_handling` / `rel_log_loss_missing_handling` (classification) below 1 mean the handling is",
    " more accurate than imputation; `cov_pi_y_missing_handling` is its 95% prediction-interval coverage. Datasets",
    " named `_MCAR`, `_MAR`, `_MNAR_self` (a value more likely missing the higher it is) and `_MNAR_y` (more likely",
    " missing the higher the response) have missingness added to complete data; the others have real missing values",
    " (see `bench_missing()` in run_study.R). The `_dummies` columns are a second variant that also adds the",
    " missingness dummies (`use_missing_data_dummies_as_covars = TRUE`), against the same imputed fit; they are",
    " expected to help most where missingness is informative (`_MNAR_y`, `_MNAR_self`).")
  emit("")
  table_of(mh, c(mh_metrics[1], mh_dummies_metrics[1], mh_metrics[2], mh_dummies_metrics[2]), by = c("setting", "n"))
  table_of(mh, c(mh_metrics[3], mh_dummies_metrics[3], mh_metrics[4], mh_dummies_metrics[4]), by = c("setting", "n"))
}

# bartMachine's model sizes on the real data (run_study.R bartmachine_sizes(), competitors.R model_sizes()): per
# collection, the median and the largest over datasets of each dataset's mean over folds; then per dataset
size_metrics <- c("model_mb_bartmachine", "model_file_mb_bartmachine", "export_mb_bartmachine", "engine_file_mb_bartmachine")
sz <- d[d$metric %in% size_metrics & startsWith(d$component, "bench-") & !endsWith(d$component, "-cv"), ]
if (nrow(sz)) {
  emit("## bartMachine's model size on real data")
  emit("")
  emit("Each fit of the 10-fold cross-validation, in MB: `model_mb` is the model object serialized uncompressed, as R",
    " holds it (it keeps the training data); `model_file_mb` the file `saveRDS()` writes with its default compression,",
    " which reads back into a model that predicts exactly as the original; `export_mb` the file of",
    " `bart_machine_export()`, the portable model without the training data; `engine_file_mb` (2.3.0 on) the file of",
    " `bart_machine_save()`, the engine's own model file. Per collection: median and largest over",
    " datasets of each dataset's mean over folds.")
  emit("")
  per <- aggregate(value ~ component + setting + n + metric, data = sz[is.finite(sz$value), ], FUN = mean)
  per$collection <- NA_character_
  for (section in real_sections) per$collection[section$match(per$component)] <- section$title
  shown <- size_metrics[size_metrics %in% sz$metric]
  emit("| collection | datasets | ", paste(paste0(rep(sub("_bartmachine$", "", shown), each = 2),
    rep(c(" median", " max"), length(shown))), collapse = " | "), " |")
  emit("|---|---|", strrep("---|", 2 * length(shown)))
  for (section in real_sections) {
    x <- per[per$collection %in% section$title, ]
    if (!nrow(x)) next
    cells <- unlist(lapply(shown, function(m) { v <- x$value[x$metric == m]
      if (length(v)) c(fmt(median(v), 1), fmt(max(v), 1)) else c("", "") }))
    emit("| ", section$title, " | ", length(unique(x$setting)), " | ", paste(cells, collapse = " | "), " |")
  }
  emit("")
  table_of(sz, size_metrics, by = c("setting", "n"))
}

# ---- other BART packages (competitors.R): reported only, never gated ----
# Competitor metrics are <metric>_<pkg>; secs_<pkg> marks every package that ran, secs_bartmachine is bartMachine's own
comp_keys <- setdiff(sub("^secs_", "", unique(d$metric[startsWith(d$metric, "secs_")])), "bartmachine")
comp_keys <- comp_keys[order(match(comp_keys, c("bartmachinematched", "bart", "dbarts", "bayestree", "stochtree", "flexbart", "bartmachinecv")))]
comp_label <- c(bartmachinematched = "bartMachine", bart = "BART", dbarts = "dbarts", bayestree = "BayesTree", stochtree = "stochtree", flexbart = "flexBART",
  bartmachinecv = "bartMachineCV", bartmachine = "bartMachine")
label_of <- function(k) ifelse(is.na(comp_label[k]), k, comp_label[k])
# BART and BayesTree run their chains one after another on one core, the others in parallel on several: their wall
# times are shown, with this note under each table of wall time, and CPU seconds compare everyone fairly
serial_keys <- c("bart", "bayestree")
serial_note <- function(keys = comp_keys) {
  if (!any(keys %in% serial_keys)) return(invisible())
  emit("*", paste(label_of(intersect(serial_keys, keys)), collapse = " and "), " run their",
    " chains one after another on one core, while the others run theirs in parallel, so their wall times are not",
    " comparable: compare CPU seconds instead.*")
  emit("")
}

# Wide table: one row per cell (by), one column per package, cells = mean of metric_<pkg> (metric name for bartMachine
# in bm_metric, NULL to omit it). bartMachine is averaged over the same replicates the competitors ran on.
comp_table <- function(sub, metric, bm_metric = NULL, by = c("component", "n"), digits = 3) {
  present <- comp_keys[paste0(metric, "_", comp_keys) %in% sub$metric]  # packages with this metric here
  if (!length(present)) return(invisible())
  cols <- paste0(metric, "_", present)
  sub <- sub[sub$metric %in% c(cols, bm_metric, paste0("secs_", comp_keys)), ]
  keys <- unique(sub[sub$metric %in% cols, by, drop = FALSE])
  keys <- keys[do.call(order, unname(as.list(keys))), , drop = FALSE]
  heads <- c(if (!is.null(bm_metric)) "bartMachine", label_of(present))
  emit("| ", paste(c(by, heads, "reps"), collapse = " | "), " |")
  emit("|", strrep("---|", length(by) + length(heads) + 1))
  for (i in seq_len(nrow(keys))) {
    cell <- merge(sub, keys[i, , drop = FALSE])
    comp_reps <- unique(cell$rep[cell$metric %in% paste0("secs_", comp_keys)])
    avg <- function(m) { v <- cell$value[cell$metric == m & cell$rep %in% comp_reps]; v <- v[is.finite(v)]
      if (length(v)) fmt(mean(v), digits) else "" }
    vals <- c(if (!is.null(bm_metric)) avg(bm_metric), vapply(cols, avg, character(1)))
    emit("| ", paste(c(unlist(keys[i, , drop = FALSE]), vals, length(comp_reps)), collapse = " | "), " |")
  }
  emit("")
}

# The resource and efficiency tables of one simulation setting (competitors.R meter_start / model_sizes, and
# derive_efficiency above); a table is left out when no package has that quantity (e.g. reports of older runs)
resource_metrics_shown <- list(
  list(m = "cpu", t = "CPU seconds per fit (all threads)", digits = 1),
  list(m = "mem", t = "peak memory per fit (MB)", digits = 0),
  list(m = "mem_r", t = "of which R's heap (MB)", digits = 0),
  list(m = "model_mb", t = "saved model size (MB, without stored fitted-value draws)", digits = 1),
  list(m = "model_file_mb", t = "saved model file (MB, each package's documented way with its default compression: saveRDS(), gzip; stochtree's JSON file)", digits = 1),
  list(m = "export_mb", t = "bart_machine_export() file (MB, without the training data)", digits = 1),
  list(m = "engine_file_mb", t = "bart_machine_save() file (MB, the engine's model file)", digits = 1),
  list(m = "ess_per_sec", t = "effective samples of f(x) per second", digits = 3),
  list(m = "ess_per_cpu_sec", t = "effective samples of f(x) per CPU second", digits = 3))
resource_tables <- function(s, st) {
  for (r in resource_metrics_shown) {
    if (!any(s$metric %in% paste0(r$m, "_", c("bartmachine", comp_keys)))) next
    emit("### Simulations (", st, "): ", r$t)
    emit("")
    comp_table(s, r$m, digits = r$digits)
    if (r$m == "ess_per_sec") serial_note()
  }
}

# Per dataset collection: for each package, the median over datasets of bartMachine's metric / the package's
# (ratio_metric is already that ratio, e.g. rel_rmse_<pkg>; or computed from metric_<pkg> and bm_metric)
comp_collection <- function(sub, what) {
  # only the folds the competitors ran on, so bartMachine's side of each ratio uses the same folds
  ran <- unique(paste(sub$setting, sub$rep)[sub$metric %in% paste0("secs_", comp_keys)])
  sub <- sub[paste(sub$setting, sub$rep) %in% ran, ]
  per <-aggregate(value ~ setting + metric, data = sub[is.finite(sub$value), ], FUN = mean)
  get <- function(m) setNames(per$value[per$metric == m], per$setting[per$metric == m])
  show_cov <- is.null(what$metric)  # regression: also the median prediction-interval coverage
  emit("| package | datasets | median ", what$label, " | bartMachine better (ratio < 1) |",
    if (show_cov) " median PI coverage |", " median seconds per fit (bartMachine) |")
  emit("|---|---|---|---|", if (show_cov) "---|", "---|")
  bm_secs <- get("secs_bartmachinematched")  # bartMachine with the other packages' model (competitors.R)
  for (k in setdiff(comp_keys, "bartmachinematched")) {
    ratio <- if (!is.null(what$ratio)) get(paste0(what$ratio, "_", k)) else {
      pk <- get(paste0(what$metric, "_", k)); bm <- get(what$bm)[names(pk)]; bm / pk }
    ratio <- ratio[is.finite(ratio)]
    if (!length(ratio)) next
    cov <- get(paste0("cov_pi_y_", k))[names(ratio)]
    secs <- get(paste0("secs_", k))[names(ratio)]
    emit("| ", label_of(k), " | ", length(ratio), " | ", fmt(median(ratio)), " | ", sum(ratio < 1), " of ", length(ratio),
      " | ", if (show_cov) paste0(if (any(is.finite(cov))) fmt(median(cov, na.rm = TRUE)) else "", " | "),
      fmt(median(secs, na.rm = TRUE), 1),
      " (", fmt(median(bm_secs[names(ratio)], na.rm = TRUE), 1), ") |")
  }
  emit("")
  serial_note()
}

# Between-chain convergence of every package (bartMachine included) on the replicates / folds the packages ran on:
# per package, the number of fits and the medians over fits of each quantity (competitors.R's convergence_from_draws()
# and run_study.R's bartMachine_test_convergence() and convergence_metrics())
conv_comp_metrics <- c("rhat_sigsq", "rhat_f_test_median", "share_f_test_rhat_over_1.01", "ess_bulk_sigsq",
  "ess_bulk_f_test_median", "geweke_sigsq", "geweke_f_test_median", "share_f_test_geweke_over_1.96")
conv_comp_summary <- function(sub) {
  ran <- unique(paste(sub$component, sub$setting, sub$n, sub$rep)[sub$metric %in% paste0("secs_", comp_keys)])
  sub <- sub[paste(sub$component, sub$setting, sub$n, sub$rep) %in% ran & is.finite(sub$value), ]
  # bartMachine's row is bartmachinematched (the other packages' model); its defaults are compared only with it, below
  pkgs <- comp_keys[vapply(comp_keys, function(k) any(sub$metric %in% paste0(conv_comp_metrics, "_", k)), logical(1))]
  if (length(pkgs) < 2) return(invisible())
  emit("| package | fits | ", paste(conv_comp_metrics, collapse = " | "), " |")
  emit("|", strrep("---|", 2 + length(conv_comp_metrics)))
  for (k in pkgs) {
    names_k <- if (k == "bartMachine") conv_comp_metrics else paste0(conv_comp_metrics, "_", k)
    vals <- vapply(names_k, function(m) { v <- sub$value[sub$metric == m]; if (length(v)) fmt(median(v)) else "" },
      character(1))
    fits <- sum(sub$metric == names_k[2])
    emit("| ", if (k == "bartMachine") k else label_of(k), " | ", fits, " | ", paste(vals, collapse = " | "), " |")
  }
  emit("")
}

if (length(comp_keys)) {
  emit("## Other BART packages (reported only, never gated)")
  emit("")
  emit("The other general-purpose BART implementations on CRAN, fit by `calibration/competitors.R` on the same data",
    " (see that file for the settings matched to bartMachine's 200 trees, 250 burn-in and 1000 draws; bartMachine and bartMachineCV start every",
    " chain from stumps, the default `dispersed_starts = FALSE`), plus bartMachineCV (bartMachine tuned by cross-validation on the training data, from the -cv shards).",
    " Every comparison here is of the same model: bartMachine's column is a fit with `sparse = FALSE, sample_k = FALSE`",
    " (uniform split probabilities and a fixed k, as every other package here fits), measured exactly as the other packages",
    " are, and bartMachineCV tunes that same model. bartMachine at its own defaults (`sparse = TRUE`, and `sample_k = TRUE`",
    " for binary classification) is not compared with other packages; the section after this one compares it with this",
    " fit. In the",
    " simulations they run on the first replicates only (`--competitor-reps`), and on some real datasets on the first",
    " folds only. RMSE ratio is bartMachine's RMSE divided by the package's: below 1 means bartMachine",
    " is more accurate. Seconds are wall time for one fit plus prediction (and intervals), on the CI runner's cores.",
    " CPU seconds add up all the fit's threads, so CPU / wall seconds is the number of cores it kept busy.",
    " Peak memory (MB) is measured on the first replicate of each cell only: that fit is run once more in a fresh R",
    " process, whose peak resident memory above its size before the fit (package and data loaded) is the fit's own,",
    " R and compiled allocations alike (in the study's process, memory freed by earlier fits would be reused unseen),",
    " or R's own exact count of its heap if that is larger; \"of which R's heap\" is that count, from the same run. The saved model size is that of a model which, saved and read back, predicts new",
    " data exactly as the original (checked for each package), without the posterior draws of the fitted values some",
    " packages store; BayesTree keeps no model to predict with, so it has none. Effective samples per second divide the",
    " median bulk ESS of f(x) over the test rows by the fit's seconds: the speed of useful draws, which a sampler that",
    " is fast but mixes slowly does not get credit for.",
    " An empty cell means the package does not provide that quantity or was not run there.")
  emit("")
  # the differences of model that no argument closes (competitors.R's NEAR_MATCH_NOTES), for the packages in this report
  near_notes <- c(  # as competitors.R's NEAR_MATCH_NOTES (this script does not source competitors.R)
    bart = "BART never accepts a split that leaves a child with fewer than 5 records (fixed in its C++)",
    bayestree = "BayesTree's tree prior grows a node of fewer than 5 records with probability 0.001 alpha / (1 + depth)^beta",
    stochtree = "stochtree centres f at the mean of y (bartMachine: the midrange) and, for classification, its probit at qnorm(mean(y)) (bartMachine: 0)")
  near <- near_notes[intersect(names(near_notes), comp_keys)]
  if (length(near)) {
    emit("Near matches: every prior setting that an argument can set is set to bartMachine's (the centre of f, the probit",
      " offset, the leaf variance, the sigma^2 prior's scale, no minimum leaf size or depth limit). What no argument can",
      " change remains: ", paste0(near, collapse = "; "), ". Split values are also proposed differently (a grid of 100 cuts",
      " in BART, dbarts and BayesTree, continuous cuts in flexBART, the node's own values in bartMachine).")
    emit("")
  }
  for (st in c("regression", "regression-misspecified")) {
    s <- sims[sims$setting == st, ]
    if (!any(s$metric %in% paste0("secs_", comp_keys))) next
    emit("### Simulations (", st, "): RMSE ratio bartMachine / package (true f)")
    emit("")
    comp_table(s, "rel_rmse")
    emit("### Simulations (", st, "): 95% prediction-interval coverage of new y")
    emit("")
    comp_table(s, "cov_pi_y")
    emit("### Simulations (", st, "): 95% credible-interval coverage of f")
    emit("")
    comp_table(s, "cov_ci_f")
    emit("### Simulations (", st, "): mean credible-interval width")
    emit("")
    comp_table(s, "width_ci")
    emit("### Simulations (", st, "): mean prediction-interval width")
    emit("")
    comp_table(s, "width_pi")
    emit("### Simulations (", st, "): seconds per fit")
    emit("")
    comp_table(s, "secs", digits = 1)
    serial_note()
    resource_tables(s, st)
  }
  for (st in c("classification", "classification-imbalanced")) {
    s <- sims[sims$setting == st, ]
    if (!any(s$metric %in% paste0("secs_", comp_keys))) next
    emit("### Simulations (", st, "): Brier score")
    emit("")
    comp_table(s, "brier", digits = 4)
    emit("### Simulations (", st, "): 95% credible-interval coverage of P(y = 1 | x)")
    emit("")
    comp_table(s, "cov_ci_p")
    emit("### Simulations (", st, "): mean credible-interval width of P(y = 1 | x)")
    emit("")
    comp_table(s, "width_ci_p")
    emit("### Simulations (", st, "): seconds per fit")
    emit("")
    comp_table(s, "secs", digits = 1)
    serial_note()
    resource_tables(s, st)
  }
  for (section in real_sections) {
    sub <- d[section$match(d$component) & !startsWith(d$metric, "error"), ]
    if (!any(sub$metric %in% paste0("secs_", comp_keys))) next
    emit("### Real data: ", section$title)
    emit("")
    reg <- sub[sub$setting %in% unique(sub$setting[startsWith(sub$metric, "rel_rmse_")]), ]
    if (any(reg$metric %in% paste0("rel_rmse_", comp_keys))) {
      emit("Regression:")
      emit("")
      comp_collection(reg, list(label = "RMSE ratio bartMachine / package", ratio = "rel_rmse"))
      comp_table(reg, "rel_rmse", by = "setting")
    }
    cls <- sub[sub$setting %in% unique(sub$setting[sub$metric == "brier"]), ]
    if (any(cls$metric %in% paste0("brier_", comp_keys))) {
      emit("Classification:")
      emit("")
      comp_collection(cls, list(label = "Brier ratio bartMachine / package", metric = "brier", bm = "brier_bartmachinematched"))
      comp_table(cls, "brier", by = "setting", digits = 4)
    }
    if (any(sub$metric %in% paste0("model_file_mb_", comp_keys))) {
      emit("Saved model file (MB, each package's documented way with its default compression; stochtree's JSON file):")
      emit("")
      comp_table(sub, "model_file_mb", by = "setting", digits = 1)
    }
  }
  if (any(d$metric %in% c(conv_comp_metrics, outer(conv_comp_metrics, comp_keys, paste, sep = "_")))) {
    emit("### Convergence across chains, every package")
    emit("")
    emit("Every package runs 4 chains of 250 kept draws after 250 burn-in iterations (bartMachine from stumps,",
      " its default `dispersed_starts = FALSE`; the others from their defaults). For each, the rank-normalised split",
      " R-hat and bulk ESS of Vehtari et al. (2021) are computed from its draws by the same code (bartMachine's",
      " implementation, as in `bart_machine_convergence_diagnostics()`): for sigma^2 (regression) and for f(x) at 20",
      " evenly spaced test points (the probit sum of trees for classification). Each cell is the median over the",
      " fits (replicates or folds) the packages ran on. R-hat near 1 and a large ESS (out of 1000 draws) are better;",
      " BART chains of this length rarely reach R-hat below 1.01. `geweke_*` is the largest |Geweke z| over the 4",
      " chains (first 10% against last 50% of each chain; about 19% of converged fits exceed 1.96 by chance). Only BART",
      " reports a Geweke test itself (`gewekediag()`); none of the packages reports R-hat or ESS.")
    emit("")
    for (g in list(list(title = "Simulations, regression", rows = startsWith(d$component, "sim-") & grepl("^regression", d$setting)),
                   list(title = "Simulations, classification", rows = startsWith(d$component, "sim-") & grepl("^classification", d$setting)),
                   list(title = "Real data", rows = startsWith(d$component, "bench-")))) {
      s <- d[g$rows, ]
      if (!any(s$metric %in% paste0("rhat_f_test_median_", comp_keys))) next
      emit(g$title, ":")
      emit("")
      conv_comp_summary(s)
    }
  }
  # bartMachineCV against every other fit on the same replicate / fold: its error divided by theirs, below 1 = CV better
  if ("bartmachinecv" %in% comp_keys) {
    others <- setdiff(comp_keys, "bartmachinecv")
    is_sim <- startsWith(d$component, "sim-")
    groups <- list(
      list(title = "Simulations, regression: RMSE against the true f", rows = is_sim, m = "rmse_f", reg = TRUE),
      list(title = "Simulations, classification: Brier score", rows = is_sim, m = "brier", reg = FALSE),
      list(title = "Real data, regression: RMSE", rows = !is_sim, m = "rmse", reg = TRUE),
      list(title = "Real data, classification: Brier score", rows = !is_sim, m = "brier", reg = FALSE))
    emit("### bartMachineCV against each package")
    emit("")
    emit("bartMachineCV's error divided by the other fit's on the same replicate or fold, averaged per cell (simulation",
      " setting and n, or dataset); below 1 means bartMachineCV is more accurate. \"bartMachine\" is the untuned fit",
      " of the same model (`sparse = FALSE, sample_k = FALSE`) at the same 200 trees. A tuned model against untuned ones:",
      " this asks whether tuning bartMachine's hyperparameters beats every package at its defaults, not which",
      " implementation is better.")
    emit("")
    for (g in groups) {
      w <- d[g$rows, ]
      w$key <- paste(w$component, w$setting, w$n, w$rep)
      by_key <- function(metric) { x <- w[w$metric == metric & is.finite(w$value), ]; setNames(x$value, x$key) }
      cv <- by_key(paste0(g$m, "_bartmachinecv"))
      if (!length(cv)) next
      against <- lapply(setNames(others, others), function(k) { v <- by_key(paste0(g$m, "_", k)); ks <- intersect(names(cv), names(v)); cv[ks] / v[ks] })
      emit("#### ", g$title)
      emit("")
      emit("| package | cells | median ratio bartMachineCV / package | worst cell | bartMachineCV better (cell ratio < 1) |")
      emit("|---|---|---|---|---|")
      for (k in names(against)) {
        r <- against[[k]]
        if (!length(r)) next
        cell <- tapply(r, sub(" [^ ]+$", "", names(r)), mean)
        emit("| ", label_of(k), " | ", length(cell), " | ", fmt(median(cell)), " | ", fmt(max(cell)), " (",
          names(cell)[which.max(cell)], ") | ", sum(cell < 1), " of ", length(cell), " |")
      }
      emit("")
    }
  }
  # bartMachine at its defaults against bartMachine with the other packages' model (bartmachinematched), on the same
  # replicates: the only place the defaults meet another fit
  if ("bartmachinematched" %in% comp_keys) {
    emit("## bartMachine's defaults against the other packages' model (reported only, never gated)")
    emit("")
    emit("The same data, seed and replicates, fit twice: at bartMachine's defaults (`sparse = TRUE`, and `sample_k = TRUE`",
      " for binary classification, since 2.3.0) and with `sparse = FALSE, sample_k = FALSE`, the model the other packages",
      " fit (the bartMachine column above). Each cell is default / matched, the mean over the replicates the other packages",
      " ran on. Intervals of the default fit are bartMachine's own (`calc_prediction_intervals()`,",
      " `calc_credible_intervals()`), those of the matched fit the quantiles of its draws as for every other package.",
      " Memory is the first replicate's only.")
    emit("")
    pair_sets <- list(
      regression = c(rmse_f = "rmse_f", cov_pi_y = "cov_pi_y", cov_ci_f = "cov_ci_f", width_pi = "width_pi"),
      classification = c(brier = "brier", cov_ci_p = "cov_ci_p", width_ci_p = "width_ci_p"))
    common <- c(secs = "secs_bartmachine", cpu = "cpu_bartmachine", mem = "mem_bartmachine",
      ess_per_sec = "ess_per_sec_bartmachine")
    for (st in c("regression", "regression-misspecified", "classification", "classification-imbalanced")) {
      s <- sims[sims$setting == st, ]
      if (!any(s$metric == "secs_bartmachinematched")) next
      pairs <- c(pair_sets[[if (startsWith(st, "regression")) "regression" else "classification"]], common)
      matched <- paste0(names(pairs), "_bartmachinematched")
      keys <- unique(s[s$metric == "secs_bartmachinematched", c("component", "n")])
      keys <- keys[order(keys$component, keys$n), , drop = FALSE]
      emit("### Simulations (", st, ")")
      emit("")
      emit("| component | n | ", paste(names(pairs), collapse = " | "), " | reps |")
      emit("|", strrep("---|", length(pairs) + 3))
      for (i in seq_len(nrow(keys))) {
        cell <- merge(s, keys[i, , drop = FALSE])
        reps_m <- unique(cell$rep[cell$metric == "secs_bartmachinematched"])
        avg <- function(m) { v <- cell$value[cell$metric == m & cell$rep %in% reps_m]; v <- v[is.finite(v)]
          if (length(v)) mean(v) else NA }
        dg <- function(m) if (m %in% c("secs", "cpu")) 2 else if (m %in% c("mem", "ess_per_sec")) 0 else 3
        vals <- vapply(seq_along(pairs), function(j) {
          a <- avg(pairs[[j]]); b <- avg(matched[j])
          if (is.na(a) && is.na(b)) "" else paste(fmt(a, dg(names(pairs)[j])), "/", fmt(b, dg(names(pairs)[j])))
        }, character(1))
        emit("| ", keys$component[i], " | ", keys$n[i], " | ", paste(vals, collapse = " | "), " | ", length(reps_m), " |")
      }
      emit("")
    }
  }
  # Per package: fits attempted, succeeded (a secs_<pkg> row), timed out (timeout_<pkg>), other failures
  comp_keys <- unique(sub("^(secs|error)_", "", d$metric[grepl("^(secs|error)_", d$metric) & d$metric != "secs_bartmachine"]))
  if (length(comp_keys)) {
    n_ok <- vapply(comp_keys, function(k) sum(d$metric == paste0("secs_", k)), numeric(1))
    n_err <- vapply(comp_keys, function(k) sum(d$metric == paste0("error_", k)), numeric(1))
    n_to <- vapply(comp_keys, function(k) sum(d$metric == paste0("timeout_", k)), numeric(1))
    emit("Competitor fits: ", sum(n_ok + n_err), " attempted, ", sum(n_ok), " succeeded, **", sum(n_to), " timed out** (limit ",
      Sys.getenv("BART_STUDY_COMPETITOR_TIMEOUT", "1200"), " s per fit), ", sum(n_err - n_to), " failed otherwise.")
    emit("")
    emit("| package | attempted | succeeded | timed out | other failures |")
    emit("|---|---|---|---|---|")
    for (k in comp_keys[order(-n_to, -n_err, comp_keys)]) {
      emit("| ", label_of(k), " | ", n_ok[[k]] + n_err[[k]], " | ", n_ok[[k]], " | ", n_to[[k]], " | ", n_err[[k]] - n_to[[k]], " |")
    }
    emit("")
  }
  comp_errors <- unique(d[startsWith(d$metric, "error_"), c("component", "setting", "metric")])
  if (nrow(comp_errors)) {
    emit("Competitor fits that failed (reported only):")
    emit("")
    for (m in unique(comp_errors$metric)) {
      cells <- comp_errors[comp_errors$metric == m, ]
      key <- sub("^error_", "", m)
      timed <- unique(d[d$metric == paste0("timeout_", key), c("component", "setting")])
      tag <- function(st, comp) ifelse(paste(st, comp) %in% paste(timed$setting, timed$component), " [timed out]", "")
      emit("- ", label_of(key), ": ", paste(unique(paste0(cells$setting, " (", cells$component, ")", tag(cells$setting, cells$component))), collapse = ", "))
    }
    emit("")
  }
}

# ---- failed fits ----
errors <- unique(d[d$metric == "error", c("component", "setting")])
hard_errors <- errors[!is_downloaded(errors$component), , drop = FALSE]
if (nrow(errors)) {
  emit("## Failed fits")
  emit("")
  for (i in seq_len(nrow(errors))) {
    emit("- ", errors$setting[i], " (", errors$component[i], ")",
      if (is_downloaded(errors$component[i])) " (downloaded collection; reported only)" else " **fails the run**")
  }
  emit("")
}

# ---- the additions to the sampler and second forests of 2.3.0 (study_sampler.R): every metric by setting and n, mean (se) over the replicates ----
sampler_components <- c("sim-linear-part", "sim-grouped", "sim-aft", "sim-ordinal", "sim-heteroskedastic-forest", "sim-bcf", "bench-forestfires-hetero")
sampler_rows <- d[d$component %in% sampler_components & !startsWith(d$metric, "error"), ]
if (nrow(sampler_rows)) {
  emit("## Additions to the sampler and second forests (2.3.0)")
  emit("")
  emit("Metrics carry the fit as a suffix (bartmachine: with the addition, at bartMachine's defaults; bartmachine_plain: without; ",
    "matched: bartMachine with the model of the package it is compared with, on the same replicates; others: the R package of that name). ",
    "Other packages are compared only with `matched`; each is set to bartMachine's priors where an argument allows. Near matches: ",
    "BART's abart never splits a node into a child with fewer than 5 records; stochtree centres at the mean of y (bartMachine: the ",
    "midrange); dbarts' rbart_vi rescales its leaf prior to the range of y minus the intercepts during burn-in. Not run, as no argument ",
    "gives them bartMachine's model: stan4bart (its sigma and group-variance priors), stochtree's ordinal model (its leaf and cutpoint ",
    "priors) and bcf::bcf (its treatment coding). `seconds` and `cpu` (CPU seconds, all threads) are of each fit; `mem` is its peak MB in a fresh R process, first ",
    "replicate only. Coverage is of 95% intervals against the simulation's truth.")
  for (comp in intersect(sampler_components, unique(sampler_rows$component))) {
    sub <- sampler_rows[sampler_rows$component == comp, ]
    emit("")
    emit("### ", comp)
    emit("")
    emit("| setting | n | metric | mean | se | reps |")
    emit("|---|---|---|---|---|---|")
    keys <- unique(sub[, c("setting", "n", "metric")])
    keys <- keys[order(keys$setting, keys$n, keys$metric), ]
    for (i in seq_len(nrow(keys))) {
      v <- merge(sub, keys[i, ])$value
      v <- v[is.finite(v)]
      emit("| ", keys$setting[i], " | ", keys$n[i], " | ", keys$metric[i], " | ", fmt(mean(v)), " | ",
        fmt(if (length(v) > 1) sd(v) / sqrt(length(v)) else NA), " | ", length(v), " |")
    }
  }
  emit("")
}

# bart_machine_update() (study_update.R): a table per setting, a column per fit
updates <- d[d$component == "sim-update" & is.finite(d$value), ]
if (nrow(updates)) {
  emit("## Updating a fitted model with new data: `bart_machine_update()`")
  emit("")
  emit("The same data fitted at once (`full`) and in 5 or 20 chunks, an update for each after the first (`chunks5`, `chunks20`), or as a stream of 500 rows and 15 updates with 100 each (`online15`), at the default burn-in of an update. `ratio`: the error divided by the ",
    "full fit's of the same replicate. Regression: errors of the true f and of y, 95% credible intervals of f and prediction intervals of y. Classes: errors of the probability of the first. Mean ± standard error ",
    "over the replicates. In the settings named `iid` all rows are independent draws of one process that does not change. `few-of-200-drift` has 50 trees and its chunks in the order of a predictor that matters, and is gated below; the rest is reported only. With 20 chunks the credible intervals of f are known to cover about ",
    "0.014 less, as with one chain of that length.")
  for (setting in unique(updates$setting)) {
    sub <- updates[updates$setting == setting, ]
    sub$fit <- sub(".*_", "", sub$metric); sub$what <- sub("_[^_]*$", "", sub$metric)
    fits <- intersect(c("full", "chunks5", "chunks20", "online15"), sub$fit)
    emit(""); emit("### ", setting, ", n = ", sub$n[1], ", ", length(unique(sub$rep)), " replicates"); emit("")
    emit("| metric | ", paste(fits, collapse = " | "), " |"); emit("|---", strrep("|---", length(fits)), "|")
    for (what in unique(sub$what)) emit("| ", what, " | ", paste(vapply(fits, function(fit) {
      mean_se(sub$value[sub$what == what & sub$fit == fit])
    }, ""), collapse = " | "), " |")
  }
  emit("")
}

# Multiclass classification (calibration/study_multiclass.R): one table per metric, a column per method
multiclass <- d[d$component %in% c("sim-multiclass", "bench-multiclass", "bench-multiclass-letters") & is.finite(d$value), ]
if (nrow(multiclass)) {
  emit("## Multiclass classification (reported only, never gated)")
  emit("")
  emit("bartMachine's methods at their defaults: `sequential` (seq), `probit_independent` (mnpi), `probit` (mnp) and `logit`, with",
    " ranger's probability forest as a reference that is not BART. Simulations have known class probabilities (`mae_p_*`,",
    " `cov_ci_p_*` of the 95% credible intervals); real data are cross-validated. `order_mad_seq` / `ref_mad_mnp`: mean",
    " absolute change of the probabilities when the class order is reversed / the reference class is the first instead of",
    " the last.")
  emit("")
  metrics_mc <- c("brier", "log_loss", "accuracy", "mae_p", "cov_ci_p", "width_ci_p", "ess_p", "secs", "cpu", "mem")
  for (what in metrics_mc) {
    ms <- paste0(what, "_", c("seq", "mnpi", "mnp", "logit", "ranger"))
    if (!any(ms %in% multiclass$metric)) next
    emit("### ", what)
    emit("")
    table_of(multiclass, ms, by = c("component", "setting"))
  }
  if (any(multiclass$metric == "secs_mbart")) {
    emit("### The same model: bartMachine and BART::mbart")
    emit("")
    emit("The only comparison with another package here, of the same model: BART::mbart fits sequential binary probit models,",
      " as bartMachine's `sequential` does, and `seq_matched` is that method with mbart's prior (`sparse = FALSE`, uniform",
      " split probabilities; k fixed), the same 4 chains of 250 kept draws after 250 burn-in (mbart's run one after another)",
      " and the same trees, on the same replicates or folds (the first ones only). `cpu`: CPU seconds of the fit, all threads",
      " (mbart runs its chains one after another on one core, so compare these rather than `secs`); `mem`: peak MB of the fit in a",
      " fresh R process, first replicate or fold only. bartMachine's defaults (`sparse = TRUE`) are",
      " not compared with mbart. BART::mbart2 (K separate one-against-the-rest logit models) is run only if asked for; mpbart is not run.")
    emit("")
    for (what in metrics_mc) {
      ms <- paste0(what, "_", c("seq_matched", "mbart", "mbart2"))
      if (!any(ms %in% multiclass$metric)) next
      emit("#### ", what)
      emit("")
      table_of(multiclass, ms, by = c("component", "setting"))
    }
  }
  table_of(multiclass, c("order_mad_seq", "ref_mad_mnp"), by = c("component", "setting"))
}

# ---- gate ----
gated <- d[d$metric == "cov_pi_y" & d$setting == "regression", ]
cells <- unique(gated[, c("component", "n")])
alpha <- 0.01 / max(1, nrow(cells))
failures <- character()
emit("## Gate: prediction-interval coverage in the well-specified simulations")
emit("")
emit("| cell | mean coverage | one-sided p | verdict |")
emit("|---|---|---|---|")
for (i in seq_len(nrow(cells))) {
  v <- merge(gated, cells[i, ])$value
  p <- if (length(v) > 1 && sd(v) > 0) t.test(v, mu = 0.95, alternative = "less")$p.value else NA
  fail <- !is.na(p) && p < alpha && mean(v) < 0.93
  label <- paste(cells$component[i], paste0("n=", cells$n[i]))
  if (fail) failures <- c(failures, label)
  emit("| ", label, " | ", fmt(mean(v)), " | ", fmt(p, 4), " | ", if (fail) "**FAIL**" else "ok", " |")
}
emit("")
emit(if (length(failures)) paste0("**Gate failed** (Bonferroni alpha ", signif(alpha, 3), "): ", paste(failures, collapse = "; "))
  else paste0("Gate passed (Bonferroni alpha ", signif(alpha, 3), ")."))

update_failure <- NULL
drift <- d$value[d$component == "sim-update" & d$setting == "few-of-200-drift" & d$metric == "ratio_rmse_f_chunks5"]
if (length(drift) > 1) {
  p <- t.test(log(drift), mu = 0, alternative = "greater")$p.value; ratio <- exp(mean(log(drift)))
  if (p < 0.01 && ratio > 1.15) update_failure <- paste0("the error of f is ", fmt(ratio), " times the full fit's")
  emit(""); emit("## Gate: updates of a fitted model under drift"); emit("")
  emit("| cell | error of f, chunks / full fit | one-sided p of a ratio above 1 | verdict |"); emit("|---|---|---|---|")
  emit("| sim-update few-of-200-drift | ", fmt(ratio), " | ", fmt(p, 4), " | ", if (is.null(update_failure)) "ok" else "**FAIL**", " |"); emit("")
  emit("It fails if the ratio is above 1.15 and significantly above 1 (level 0.01).")
}

writeLines(lines, report)
summary_file <- Sys.getenv("GITHUB_STEP_SUMMARY")
if (nzchar(summary_file)) cat(lines, file = summary_file, sep = "\n", append = TRUE)
cat(lines, sep = "\n")
for (f in failures) cat(sprintf("::error title=Calibration gate::prediction-interval under-coverage in %s\n", f))
for (i in seq_len(nrow(hard_errors))) cat(sprintf("::error title=Calibration fit failed::%s (%s)\n", hard_errors$setting[i], hard_errors$component[i]))
if (!is.null(update_failure)) cat(sprintf("::error title=Calibration gate::bart_machine_update() under drift: %s\n", update_failure))
if (length(failures) || !is.null(update_failure) || nrow(hard_errors)) quit(status = 1)
