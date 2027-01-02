# TabArena and gene expression data in the calibration study (sourced by run_study.R, which provides record(), guarded(), openml(), openml_source(), read_arff(),
# download_to_temp(), fit_bart(), cores and component). Real data, downloaded at run time. Reported only, never gated.
#
# bench-tabarena-1..8   the 51 tasks of TabArena-v0.1 (Erickson et al. 2025, NeurIPS; OpenML suite 457): every record, and the train and test records of
#   OpenML's splits, which are those of TabArena's leaderboard. So the errors that TabArena publishes for other methods are of the same test records, and nothing but
#   bartMachine is fitted here. The first 3 splits for tasks of up to TABARENA_SMALL training records, else the first one ("TabArena-Lite").
#   Metrics, rep = the split: arena_bartmachine (200 trees, as all of this study), arena_bartmachinedefault (the package's defaults, 50 trees) and arena_<method>, all in
#   TabArena's metric: 1 - AUC for two classes, log loss for more, RMSE for regression; arenasecs_bartmachine, arenasecs_bartmachinedefault, and for regression cov_pi_y, the coverage
#   of 95% prediction intervals.
#   TabArena's "(default)" is a method with its default settings, bagged: the mean of 8 fits, each on 7/8 of the training records. "(tuned + ensemble)" is an ensemble
#   chosen from about 200 settings. bartMachine is one fit without tuning.
# bench-genes-1..2      more predictors than records (gene expression, mass spectra, spectra of soil): 10-fold cross-validation against randomForest and ranger, with the
#   metrics of the other bench-* components.

TABARENA_STUDY <- 457L
TABARENA_SHARDS <- 8L
TABARENA_SMALL <- 10000
TABARENA_SPLITS <- as.integer(Sys.getenv("BART_STUDY_TABARENA_SPLITS", "3"))
TABARENA_FIT_LIMIT <- 100 * 60  # seconds: a fit that takes longer is an error of its own, and the others go on
TABARENA_SHARD_LIMIT <- 4.25 * 3600  # seconds after which a shard starts no other fit: GitHub ends a job after 6 hours
TABARENA_RESULTS <- "https://tabarena.s3.us-west-2.amazonaws.com/cache/artifacts/tabarena-2025-06-12/methods/%s/results/hpo_results.parquet"
TABARENA_METHODS <- c("LinearModel", "RandomForest", "ExtraTrees", "ExplainableBM", "LightGBM", "XGBoost", "CatBoost", "RealMLP_GPU", "TabM_GPU", "TabPFNv2_GPU")

GENES_REGRESSION <- c(riboflavin = 46983L, liverTox = 46133L, soil_cv = 47076L, soil_h = 47079L)
GENES_CLASSIFICATION <- c(colon = 45087L, cns = 45086L, dlbcl = 45088L, prostate = 45099L, smk = 45100L, ovarian = 45098L)

# 1 - the area under the ROC curve: the share of pairs in the wrong order, ties half
one_minus_auc <- function(p, is_one) {
  n1 <- sum(is_one); n0 <- sum(!is_one)
  1 - (sum(rank(p)[is_one]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

# as scikit-learn computes it, so as TabArena does: probabilities of 0 are the smallest step above it
log_loss_of <- function(p, y) {
  p <- p / rowSums(p)
  -mean(log(pmax(p[cbind(seq_along(y), match(as.character(y), colnames(p)))], .Machine$double.eps)))
}

# What TabArena publishes: dataset, fold (3 * repeat + fold), method and error, without the results that were filled in for a method that did not run
tabarena_published <- function() {
  do.call(rbind, lapply(TABARENA_METHODS, function(m) {
    d <- as.data.frame(nanoparquet::read_parquet(download_to_temp(sprintf(TABARENA_RESULTS, m), ".parquet")))
    d <- d[!d$imputed & d$method_subtype %in% c("default", "tuned_ensemble"), ]
    data.frame(dataset = d$dataset, fold = d$fold, metric = d$metric, error = d$metric_error,
      method = paste0(tolower(sub("_GPU$", "", m)), ifelse(d$method_subtype == "default", "", "tuned")))
  }))
}

# X of all records, with what bartMachine takes: text and flags are factors. Levels that the training records lack are missing in the others
tabarena_X <- function(d) {
  d[] <- lapply(d, function(v) if (is.character(v) || is.logical(v) || is.factor(v)) droplevels(factor(v)) else as.numeric(v))
  names(d) <- make.names(names(d), unique = TRUE)
  d
}

tabarena_split <- function(X, y, train, test, problem, seed) {
  Xtr <- X[train, , drop = FALSE]; Xte <- X[test, , drop = FALSE]
  for (j in which(vapply(X, is.factor, NA))) {
    Xtr[[j]] <- droplevels(Xtr[[j]])
    Xte[[j]] <- factor(as.character(Xte[[j]]), levels = levels(Xtr[[j]]))
  }
  varies <- vapply(Xtr, function(v) length(unique(v)) > 1, NA)
  Xtr <- Xtr[varies]; Xte <- Xte[varies]
  more <- list(run_in_sample = FALSE)
  if (anyNA(Xtr) || anyNA(Xte)) more$use_missing_data <- TRUE
  # a column per level would take GBs: a few random orders of the levels instead
  if (sum(vapply(Xtr, nlevels, 0L)) > 300) more$factor_orders <- 5L
  ytr <- y[train]; yte <- y[test]
  error_of <- function(m) {
    if (problem == "regression") return(sqrt(mean((predict(m, Xte, verbose = FALSE) - yte)^2)))
    p <- predict(m, Xte, type = "prob", verbose = FALSE)
    if (problem == "binary") one_minus_auc(p, yte == m$y_levels[1]) else log_loss_of(p, yte)
  }
  timed <- function(fit) {
    setTimeLimit(elapsed = TABARENA_FIT_LIMIT, transient = TRUE)
    on.exit(setTimeLimit())
    start <- elapsed()
    m <- fit()
    list(model = m, error = error_of(m), secs = elapsed() - start)
  }
  big <- timed(function() do.call(fit_bart, c(list(Xtr, ytr, seed), more)))
  out <- list(arena_bartmachine = big$error, arenasecs_bartmachine = big$secs)
  if (problem == "regression") {
    pi <- calc_prediction_intervals(big$model, Xte)
    out$cov_pi_y <- mean(yte >= pi[, 1] & yte <= pi[, 2])
  }
  rm(big); invisible(gc())
  # num_chains: one per core by default, so given, for the same result on every machine
  default <- timed(function() do.call(bartMachine, c(list(Xtr, ytr, seed = seed, num_chains = 4L, verbose = FALSE), more)))
  c(out, arena_bartmachinedefault = default$error, arenasecs_bartmachinedefault = default$secs)
}

bench_tabarena <- function() {
  started <- elapsed()
  shard <- as.integer(sub(".*-", "", component))
  published <- tabarena_published()
  suite <- openml("study", TABARENA_STUDY)$study
  # from the smallest to the largest, dealt out in turn
  sizes <- openml("data/list/data_id", paste0(paste(suite$data$data_id, collapse = ","), "/status/all"))$data$dataset
  quality <- function(name) vapply(sizes$quality, function(q) as.numeric(q$value[q$name == name])[1], 0)
  sizes$cells <- quality("NumberOfInstances") * quality("NumberOfFeatures")
  tasks <- lapply(sort(as.integer(suite$tasks$task_id)), function(id) c(list(id = id), openml_source(openml("task", id)$task)))
  cells <- sizes$cells[match(vapply(tasks, function(t) as.integer(t$data_set_id), 0L), sizes$did)]
  tasks <- tasks[order(cells)]
  tasks <- tasks[(seq_along(tasks) - 1L) %% TABARENA_SHARDS == shard - 1L]
  limit <- as.integer(Sys.getenv("BART_STUDY_MAX_DATASETS", "0"))  # smoke tests only
  if (limit > 0) tasks <- utils::head(tasks, limit)
  for (task in tasks) guarded(paste0("tabarena_task_", task$id), {
    if (elapsed() - started > TABARENA_SHARD_LIMIT) stop("no time left in this shard")
    description <- openml("data", task$data_set_id)$data_set_description
    name <- paste0("tabarena_", description$name)
    d <- read_arff(download_to_temp(description$url, ".arff"))
    target <- task$target_feature
    if (!target %in% names(d)) stop("no column ", target, " in ", description$name)
    splits <- read_arff(download_to_temp(sprintf("https://openml.org/api_splits/get/%d/Task_%d_splits.arff", task$id, task$id), ".arff"))
    theirs <- published[published$dataset == description$name, ]
    if (!nrow(theirs)) stop("TabArena has no results for ", description$name)
    problem <- c(roc_auc = "binary", log_loss = "multiclass", rmse = "regression")[[theirs$metric[1]]]
    y <- if (problem == "regression") as.numeric(d[[target]]) else factor(d[[target]])
    X <- tabarena_X(d[, setdiff(names(d), c(target, description$ignore_attribute, description$row_id_attribute)), drop = FALSE])
    splits$split <- 3 * splits[["repeat"]] + splits$fold
    small <- sum(splits$split == 0 & splits$type == "TRAIN") <= TABARENA_SMALL
    for (s in seq_len(if (small) TABARENA_SPLITS else 1L) - 1L) guarded(name, {
      if (elapsed() - started > TABARENA_SHARD_LIMIT) stop("no time left in this shard")
      here <- splits[splits$split == s, ]
      metrics <- tabarena_split(X, y, here$rowid[here$type == "TRAIN"] + 1, here$rowid[here$type == "TEST"] + 1, problem, 960000L + 10L * task$id + s)
      theirs_here <- theirs[theirs$fold == s, ]
      record(name, length(y), s, c(metrics, stats::setNames(as.list(theirs_here$error), paste0("arena_", theirs_here$method))))
    })
  })
}

bench_genes <- function() {
  all <- c(GENES_REGRESSION, GENES_CLASSIFICATION)
  shard <- as.integer(sub(".*-", "", component))
  for (i in seq_along(all)[(seq_along(all) - 1L) %% 2L == shard - 1L]) guarded(paste0("genes_", names(all)[i]), {
    description <- openml("data", all[[i]])$data_set_description
    d <- read_arff(download_to_temp(description$url, ".arff"))
    target <- description$default_target_attribute
    if (!target %in% names(d)) stop("no column ", target, " in ", description$name)
    X <- d[, setdiff(names(d), c(target, description$ignore_attribute, description$row_id_attribute)), drop = FALSE]
    name <- paste0("genes_", names(all)[i])
    if (names(all)[i] %in% names(GENES_REGRESSION)) {
      cleaned <- clean_external(X, as.numeric(d[[target]]), 970000L + i)
      cv_regression(name, cleaned$X, cleaned$y)
    } else {
      cleaned <- clean_external(X, as.integer(factor(d[[target]])), 970000L + i)
      cv_classification(name, cleaned$X, factor(as.integer(cleaned$y == 2), levels = 0:1))
    }
  })
}

# ---- the report (sourced by analyze_study.R) ------------------------------------------------------------------------------------------------------

report_tabarena <- function(d) {
  e <- d[startsWith(d$component, "bench-tabarena-") & startsWith(d$metric, "arena_") & is.finite(d$value), ]
  if (!nrow(e)) return(invisible())
  # a method's error on a data set: the mean over the splits that bartMachine ran on
  ran <- unique(e[e$metric == "arena_bartmachine", c("setting", "rep")])
  e <- merge(e, ran)
  wide <- tapply(e$value, list(e$setting, sub("^arena_", "", e$metric)), mean)
  methods <- setdiff(colnames(wide), c("bartmachine", "bartmachinedefault"))
  label <- function(m) {
    base <- sub("tuned$", "", m)
    paste0(c(linearmodel = "linear model", randomforest = "random forest", extratrees = "extra trees", explainablebm = "EBM", lightgbm = "LightGBM", xgboost = "XGBoost", catboost = "CatBoost",
      realmlp = "RealMLP", tabm = "TabM", tabpfnv2 = "TabPFNv2", bartmachine = "**bartMachine, 200 trees**", bartmachinedefault = "**bartMachine, defaults**")[base],
      ifelse(endsWith(m, "tuned"), " (tuned + ensemble)", ""))
  }
  emit("## Real data: TabArena (", nrow(wide), " of 51 tasks)")
  emit("")
  emit("TabArena-v0.1's data (Erickson et al. 2025), every record, and OpenML's splits. The errors of the other methods are those that TabArena publishes for the same test records: 1 - AUC for two",
    " classes, log loss for more, RMSE for regression. Theirs are the mean of 8 fits on 7/8 of the training records (\"bagged\"), at default settings, or an ensemble of the best of about 200 settings",
    " (\"tuned + ensemble\"); bartMachine is one fit without tuning. The ratio is bartMachine's error with 200 trees divided by the method's: below 1, bartMachine is better. The rank is among all methods",
    " of this table on the tasks that all of them have (TabPFNv2 left out, which runs on small data only).")
  emit("")
  ranked <- wide[, !startsWith(colnames(wide), "tabpfn"), drop = FALSE]
  ranked <- ranked[stats::complete.cases(ranked), , drop = FALSE]
  ranks <- if (nrow(ranked)) colMeans(t(apply(ranked, 1, rank))) else numeric()
  emit("| method | tasks | median ratio | bartMachine better | mean rank of ", ncol(ranked), " (", nrow(ranked), " tasks) |")
  emit("|---|---|---|---|---|")
  order_of <- c(names(sort(ranks)), setdiff(colnames(wide), names(ranks)))
  for (m in order_of) {
    r <- wide[, "bartmachine"] / wide[, m]
    r <- r[is.finite(r)]
    emit("| ", label(m), " | ", length(r), " | ", if (m == "bartmachine") "" else fmt(stats::median(r)), " | ", if (m == "bartmachine") "" else paste(sum(r < 1), "of", length(r)), " | ",
      if (m %in% names(ranks)) fmt(ranks[[m]], 1) else "", " |")
  }
  emit("")
  secs <- d[startsWith(d$component, "bench-tabarena-") & d$metric %in% c("arenasecs_bartmachine", "cov_pi_y", "arenasecs_bartmachinedefault"), ]
  extra <- tapply(secs$value, list(secs$setting, secs$metric), mean)
  column <- function(name, m) if (m %in% colnames(extra) && name %in% rownames(extra) && is.finite(extra[name, m])) fmt(extra[name, m], if (m == "cov_pi_y") 3 else 0) else ""
  shown <- intersect(c("bartmachine", "bartmachinedefault", "linearmodel", "randomforest", "lightgbm", "catboost", "catboosttuned", "realmlp", "tabm", "tabpfnv2"), colnames(wide))
  emit("| task | n | ", paste(gsub("*", "", label(shown), fixed = TRUE), collapse = " | "), " | cov_pi_y | seconds, 200 trees | seconds, defaults |")
  emit("|---|---|", strrep("---|", length(shown) + 3))
  for (name in rownames(wide)) {
    emit("| ", sub("^tabarena_", "", name), " | ", e$n[match(name, e$setting)], " | ", paste(vapply(shown, function(m) if (is.finite(wide[name, m])) format(signif(wide[name, m], 4), big.mark = "") else "", ""), collapse = " | "),
      " | ", column(name, "cov_pi_y"), " | ", column(name, "arenasecs_bartmachine"), " | ", column(name, "arenasecs_bartmachinedefault"), " |")
  }
  emit("")
  invisible()
}
