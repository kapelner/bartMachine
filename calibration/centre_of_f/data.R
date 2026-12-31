# The data: r_cpu and the other regression data sets, the simulations. All give list(x, y, train, test, extreme (of the test rows), truth (test rows))
# run_study.R's functions (its definitions only, not its run): read_regression, clean_external, read_arff, downloads
study <- new.env(parent = globalenv())
for (e in parse("calibration/run_study.R")) if (is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]]) &&
  ((is.call(e[[3]]) && identical(e[[3]][[1]], as.name("function"))) || as.character(e[[2]]) %in% c("EXTERNAL_MAX_N", "CTR23_STUDY"))) eval(e, study)
source("datasets/download_data.R", local = study); study$datasets_dir <- "datasets"

as_design <- function(X) { X[] <- lapply(X, function(v) if (is.numeric(v)) as.numeric(v) else factor(v)); m <- unname(as.matrix(engine$pre_process_training_data(X)$data)); storage.mode(m) <- "double"; m }
# the 5% of all rows whose y is farthest from the median: left out of the "core" measures
is_extreme <- function(y) { a <- abs(y - median(y)); a > quantile(a, 0.95) }
split_data <- function(x, y, rep, tag, truth = NULL, max_train = 1000, max_test = 1000) {
  set.seed(1000 * rep + sum(utf8ToInt(tag)))
  o <- sample(length(y)); nt <- min(max_train, round(0.75 * length(y))); tr <- sort(o[seq_len(nt)]); te <- sort(o[seq(nt + 1, min(length(y), nt + max_test))])
  keep <- apply(x[tr, , drop = FALSE], 2, function(v) length(unique(v)) > 1)
  list(x = x[, keep, drop = FALSE], y = y, train = tr, test = te, extreme = is_extreme(y)[te])
}

repo_names <- function() {
  all <- union(sub("\\.csv$", "", list.files("datasets", "^r_.*\\.csv$")), names(study$DOWNLOADED_MD5))
  sort(setdiff(all, c("r_bands", "r_CGMtoydata", "r_simple", "r_simpledata", "r_treemodel_low_n")))  # fewer than 6 distinct responses or than 20 rows
}
CTR23_TASKS <- NULL
ctr23 <- function(task_id) {
  task <- study$with_retries(jsonlite::fromJSON(sprintf("https://www.openml.org/api/v1/json/task/%d", task_id)))$task
  # since December 2026 OpenML's JSON holds the input as XML text (value); before, as a data frame (data_set), which run_study.R expects
  source <- if (is.null(task$input$value)) as.list(task$input$data_set[task$input$name == "source_data", , drop = FALSE]) else {
    s <- task$input$value[task$input$name == "source_data"]; field <- function(f) sub(sprintf(".*<oml:%s>([^<]*)</oml:%s>.*", f, f), "\\1", gsub("\n", " ", s)); list(data_set_id = field("data_set_id"), target_feature = field("target_feature")) }
  desc <- study$with_retries(jsonlite::fromJSON(sprintf("https://www.openml.org/api/v1/json/data/%s", source$data_set_id)))$data_set_description
  d <- study$read_arff(study$download_to_temp(desc$url, ".arff")); target <- source$target_feature
  d <- d[, setdiff(names(d), c(desc$ignore_attribute, desc$row_id_attribute)), drop = FALSE]
  cl <- study$clean_external(d[, setdiff(names(d), target), drop = FALSE], as.numeric(d[[target]]), 940000L + task_id)
  list(name = paste0("ctr23_", desc$name), x = as_design(cl$X), y = cl$y)
}
repo <- function(name) { d <- study$read_regression(name); list(name = name, x = as_design(d$X), y = as.numeric(d$y)) }

friedman <- function(x) 10 * sin(pi * x[, 1] * x[, 2]) + 20 * (x[, 3] - 0.5)^2 + 10 * x[, 4] + 5 * x[, 5]
g <- function(x) (friedman(x) - 14.4) / 4.9  # mean about 0, sd about 1
skewed <- function(n) (rlnorm(n) - exp(0.5)) / sqrt((exp(1) - 1) * exp(1))  # mean 0, sd 1, skewness 6.2
above <- function(f, c) (f - c) * pnorm(f - c) + dnorm(f - c)               # E max(f + e - c, 0), e standard normal
sims <- list(
  symmetric = function(x, n) list(truth = friedman(x), y = friedman(x) + rnorm(n)),
  skewed_noise = function(x, n) list(truth = friedman(x), y = friedman(x) + 2 * skewed(n)),
  weak_skewed_noise = function(x, n) list(truth = g(x), y = g(x) + 3 * skewed(n)),
  log_signal = function(x, n) list(truth = exp(g(x) + 0.045), y = exp(g(x) + 0.3 * rnorm(n))),
  steep_log_signal = function(x, n) list(truth = exp(1.5 * g(x) + 0.045), y = exp(1.5 * g(x) + 0.3 * rnorm(n))),
  outliers = function(x, n) list(truth = friedman(x) + 0.8, y = friedman(x) + rnorm(n) + 40 * (runif(n) < 0.02)),
  rare_jump = function(x, n) { f <- friedman(x) + 40 * (x[, 6] > 1 - sqrt(0.03) & x[, 7] > 1 - sqrt(0.03)); list(truth = f, y = f + rnorm(n)) },
  upper_bound = function(x, n) list(truth = friedman(x) - above(friedman(x), 18), y = pmin(friedman(x) + rnorm(n), 18)),   # a quarter at the bound
  half_zeros = function(x, n) list(truth = above(friedman(x), 14.4), y = pmax(friedman(x) + rnorm(n) - 14.4, 0)))
simulate <- function(name, n, rep) {
  set.seed(1000 * rep + 7 * n + sum(utf8ToInt(name))); N <- n + 1000; x <- matrix(runif(N * 10), ncol = 10); s <- sims[[name]](x, N)
  te <- (n + 1):N; list(x = x, y = s$y, train = 1:n, test = te, extreme = is_extreme(s$y)[te], truth = s$truth[te])
}
