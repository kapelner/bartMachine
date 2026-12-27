#!/usr/bin/env Rscript
# Calibration of var_selection_by_permute() (Bleich et al. 2014): how often each of its three rules (local, global max,
# global SE) selects predictors that do nothing (false selections) and finds the ones that matter (power), run as users run
# it: bartMachine() at its defaults, then var_selection_by_permute() at its defaults (10 replicates, 100 permutations,
# 20 trees, alpha 0.05). Its models use uniform split probabilities whatever the fit's prior (permutation_settings()).
#
# The same procedure with dbarts (method "dbarts"), on the first --reps-dbarts data sets of each cell: the same 10 fits of
# 20 trees on the data and 100 on permuted responses, with the settings of bartMachine's selection models (250 burn-in,
# 1000 kept draws; one chain for regression, one per core for classification), dbarts' uniform split probabilities and
# fixed k (the same model), each predictor's share of the splits over all kept draws (dbarts' varcount; bartMachine's
# inclusion proportion), and the cutoffs of the three rules computed by bartMachine's own code (bart_select_variables_cpp).
# So the rules and the model are the same and only the implementation of the fits differs.
#
# Every method records its wall seconds and CPU seconds (all threads) for the selection, and on the first data set of each
# cell its peak memory, measured in a fresh R process (mode probe), as in calibration/mem_probe.R.
#
# Usage:
#   Rscript calibration/inference/var_selection_study.R run --scenario <name> [--reps-null 100] [--reps-alt 50]
#           [--reps-dbarts 10] [--cores 4] [--out results.csv]
#   Rscript calibration/inference/var_selection_study.R report --in <dir of csv> [--report report.md]
# report exits with status 1 when the gate fails, on the null scenario and bartMachine only (no predictor matters): the
# global max or the global SE rule selects anything in significantly more than 5% of the data sets, or the local rule selects a
# given predictor in significantly more than 5% of the chances (one-sided binomial tests, Bonferroni over the null cells at
# 0.01). The global SE rule keeps to alpha since 2.2.0; before, it promised no error rate.
#
# Predictors U[0, 1] (independent, or AR(1)-correlated with rho 0.7 in the -correlated scenarios), n in {250, 500},
# N(0, 1) noise. The first 5 predictors matter (except in null), the others do not:
#   null           p 10, y is noise
#   linear         p 20, y = 2 x1 + 1.5 x2 + x3 + 0.75 x4 + 0.5 x5 (effects of decreasing size)
#   friedman       p 20, Friedman's function of x1..x5 (the setting of Bleich et al.)
#   friedman-correlated   as friedman, the predictors correlated, so the useless ones resemble the useful ones
#   friedman-highdim      p 100
#   classification        p 20, y = 1 with probability pnorm of Friedman's function standardised
args <- commandArgs(TRUE)
mode <- args[1]
arg <- function(name, default = NULL) {
  i <- match(paste0("--", name), args)
  if (is.na(i)) default else args[i + 1]
}
NS <- c(250L, 500L)
TRUE_VARS <- 5L
RULES <- c(local = "local", global_max = "global_max", global_se = "global_se")
NUM_REPLICATES <- 10L
NUM_PERMUTATIONS <- 100L
SEL_TREES <- 20L
SEL_BURN_IN <- 250L
SEL_DRAWS <- 1000L

friedman <- function(X) 10 * sin(pi * X[, 1] * X[, 2]) + 20 * (X[, 3] - 0.5)^2 + 10 * X[, 4] + 5 * X[, 5]
gen_X <- function(n, p, correlated) {
  if (!correlated) return(matrix(runif(n * p), n))
  Z <- matrix(rnorm(n * p), n)
  for (j in 2:p) Z[, j] <- 0.7 * Z[, j - 1] + sqrt(1 - 0.7^2) * Z[, j]
  pnorm(Z)
}
SCENARIOS <- list(
  "null" = list(p = 10L, f = NULL),
  "linear" = list(p = 20L, f = function(X) 2 * X[, 1] + 1.5 * X[, 2] + X[, 3] + 0.75 * X[, 4] + 0.5 * X[, 5]),
  "friedman" = list(p = 20L, f = friedman),
  "friedman-correlated" = list(p = 20L, f = friedman, correlated = TRUE),
  "friedman-highdim" = list(p = 100L, f = friedman),
  "classification" = list(p = 20L, f = friedman, classification = TRUE))

make_data <- function(sc, n, seed) {
  set.seed(seed)
  X <- data.frame(gen_X(n, sc$p, isTRUE(sc$correlated)))
  names(X) <- paste0("X", seq_len(sc$p))
  y <- if (is.null(sc$f)) rnorm(n) else {
    f <- sc$f(as.matrix(X))
    if (isTRUE(sc$classification)) factor(rbinom(n, 1, pnorm((f - mean(f)) / sd(f))), levels = 0:1) else f + rnorm(n)
  }
  list(X = X, y = y)
}

# The selections (names of the chosen predictors per rule) of one method on one data set
select_bartMachine <- function(X, y, seed, cores) {
  m <- bartMachine::bartMachine(X, y, seed = seed, verbose = FALSE)
  vs <- bartMachine::var_selection_by_permute(m, plot = FALSE, verbose = FALSE)
  list(local = vs$important_vars_local_names, global_max = vs$important_vars_global_max_names,
    global_se = vs$important_vars_global_se_names)
}
# the share of each predictor in the splits of one dbarts fit, over all kept draws
dbarts_shares <- function(X, y, seed, cores) {
  classification <- is.factor(y)
  ch <- if (classification) cores else 1L
  fit <- utils::capture.output(f <- dbarts::bart(as.matrix(X), if (classification) y else as.numeric(y), ntree = SEL_TREES,
    nskip = SEL_BURN_IN, ndpost = ceiling(SEL_DRAWS / ch), nchain = ch, nthread = ch, keeptrees = FALSE,
    verbose = FALSE, seed = seed))
  counts <- colSums(matrix(f$varcount, ncol = ncol(X)))
  counts / sum(counts)
}
select_dbarts <- function(X, y, seed, cores) {
  set.seed(seed)
  on_data <- vapply(seq_len(NUM_REPLICATES), function(r) dbarts_shares(X, y, seed + r, cores), numeric(ncol(X)))
  permuted <- t(vapply(seq_len(NUM_PERMUTATIONS), function(b) dbarts_shares(X, y[sample.int(length(y))], seed + 1000L + b, cores),
    numeric(ncol(X))))
  props <- rbind(rowMeans(on_data), permuted)  # row 1: the average on the data, as bartMachine's selection
  sel <- get("bart_select_variables_cpp", envir = asNamespace("bartMachine"))(props, 0.05)
  lapply(RULES, function(rule) names(X)[sel[[rule]] + 1])
}
METHODS <- list(bartMachine = select_bartMachine, dbarts = select_dbarts)

cpu_now <- function() { pt <- proc.time(); pt[["user.self"]] + pt[["sys.self"]] }
kb <- function(field) as.numeric(sub("[^0-9]*([0-9]+).*", "\\1", grep(paste0("^", field, ":"), readLines("/proc/self/status"), value = TRUE)))

# peak memory of one method on one data set, in MB, in a fresh R process (this script's mode probe)
memory_probe <- function(method, X, y, seed, cores) {
  if (!file.exists("/proc/self/status")) return(NA_real_)
  inp <- tempfile(fileext = ".rds"); outp <- tempfile(fileext = ".rds")
  on.exit(unlink(c(inp, outp)))
  saveRDS(list(method = method, X = X, y = y, seed = seed, cores = cores, lib = .libPaths()), inp)
  script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
  status <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), c(shQuote(script), "probe", shQuote(inp), shQuote(outp)),
    stdout = FALSE, stderr = FALSE))
  if (!identical(as.integer(status), 0L) || !file.exists(outp)) return(NA_real_)
  readRDS(outp)
}
probe <- function() {
  inp <- readRDS(args[2])
  .libPaths(inp$lib)
  suppressMessages(loadNamespace("bartMachine"))
  if (inp$method == "dbarts") suppressMessages(loadNamespace("dbarts"))
  bartMachine::set_bart_machine_num_cores(inp$cores, verbose = FALSE)
  g <- gc(full = TRUE, reset = TRUE); r0 <- sum(g[, 2])
  writeLines("5", "/proc/self/clear_refs"); rss0 <- kb("VmRSS")
  invisible(METHODS[[inp$method]](inp$X, inp$y, inp$seed, inp$cores))
  rss_rise <- (kb("VmHWM") - rss0) / 1024; mem_r <- max(0, sum(gc()[, 6]) - r0)
  saveRDS(max(rss_rise, mem_r), args[3])
}

run <- function() {
  suppressMessages(library(bartMachine))
  name <- arg("scenario")
  sc <- SCENARIOS[[name]]
  if (is.null(sc)) stop("unknown scenario ", name, "; one of ", paste(names(SCENARIOS), collapse = ", "))
  cores <- as.integer(arg("cores", "4"))
  set_bart_machine_num_cores(cores, verbose = FALSE)
  out <- arg("out", paste0("varsel-", name, ".csv"))
  is_null <- is.null(sc$f)
  reps <- as.integer(if (is_null) arg("reps-null", "100") else arg("reps-alt", "50"))
  reps_dbarts <- as.integer(arg("reps-dbarts", "10"))
  if (!requireNamespace("dbarts", quietly = TRUE)) reps_dbarts <- 0L
  useful <- if (is_null) character() else paste0("X", seq_len(TRUE_VARS))
  rows <- list()
  t_start <- proc.time()[["elapsed"]]
  for (n in NS) for (r in seq_len(reps)) {
    seed <- 1e6L * match(name, names(SCENARIOS)) + 1e5L * match(n, NS) + r
    dat <- make_data(sc, n, seed)
    for (method in names(METHODS)) {
      if (method == "dbarts" && r > reps_dbarts) next
      t0 <- proc.time()[["elapsed"]]; c0 <- cpu_now()
      sel <- tryCatch(METHODS[[method]](dat$X, dat$y, seed, cores), error = function(e) {
        message(sprintf("%s n %d rep %d (%s) failed: %s", name, n, r, method, conditionMessage(e))); NULL })
      secs <- proc.time()[["elapsed"]] - t0; cpu <- cpu_now() - c0
      mem <- if (r == 1) memory_probe(method, dat$X, dat$y, seed, cores) else NA_real_
      for (rule in names(RULES)) {
        ok <- !is.null(sel)
        chosen <- if (ok) as.character(sel[[rule]]) else character()
        rows[[length(rows) + 1]] <- data.frame(scenario = name, null = is_null, n = n, p = sc$p, rep = r, method = method,
          rule = rule, ok = ok, useless = sc$p - length(useful),
          false_selected = if (ok) sum(!chosen %in% useful) else NA, true_selected = if (ok) sum(chosen %in% useful) else NA,
          useful = length(useful), secs = secs, cpu = cpu, mem = mem)
      }
    }
  }
  d <- do.call(rbind, rows)
  write.csv(d, out, row.names = FALSE)
  cat(sprintf("%s: %d selections in %.1f min -> %s\n", name, nrow(d) / length(RULES), (proc.time()[["elapsed"]] - t_start) / 60, out))
}

report <- function() {
  files <- list.files(arg("in"), "\\.csv$", recursive = TRUE, full.names = TRUE)
  if (!length(files)) stop("no csv files in ", arg("in"))
  d <- do.call(rbind, lapply(files, read.csv))
  if (!"method" %in% names(d)) d$method <- "bartMachine"
  d <- d[!duplicated(d[, c("scenario", "n", "rep", "method", "rule")]), ]
  failed <- sum(!d$ok) / length(RULES)
  d <- d[d$ok, ]
  lines <- character()
  emit <- function(...) lines <<- c(lines, paste0(...))
  fmt <- function(x, k = 3) formatC(x, format = "f", digits = k)
  pm <- function(k, n) if (n == 0) "" else paste(fmt(k / n), "±", fmt(sqrt((k / n) * (1 - k / n) / n)))
  rates <- function(x, is_null) list(false = pm(sum(x$false_selected), sum(x$useless)), any = pm(sum(x$false_selected > 0), nrow(x)),
    power = if (is_null) "" else pm(sum(x$true_selected), sum(x$useful)),
    exact = if (is_null) pm(sum(x$false_selected == 0), nrow(x)) else pm(sum(x$false_selected == 0 & x$true_selected == x$useful), nrow(x)))
  emit("# Calibration of var_selection_by_permute()")
  emit("")
  emit("bartMachine() and var_selection_by_permute() at their defaults (10 replicates, 100 permutations, 20 trees, alpha 0.05)",
    " on simulated data whose first 5 predictors matter (none in `null`). Per rule: `false per useless predictor` is the",
    " share of the chances a useless predictor is selected (the local rule's promise: at most 5%); `any false` the share of",
    " data sets with at least one useless predictor selected (the global rules' promise: at most 5%); `power` the share",
    " of the useful predictors found; `exact` the share of data sets in which exactly the useful ones are selected.",
    " ± binomial standard errors.")
  emit("")
  emit("| scenario | n | p | rule | data sets | false per useless predictor | any false | power | exact |")
  emit("|---|---|---|---|---|---|---|---|---|")
  bm <- d[d$method == "bartMachine", ]
  cells <- unique(bm[, c("scenario", "null", "n", "p")])
  cells <- cells[order(!cells$null, cells$scenario, cells$n), ]
  gate <- list()
  for (i in seq_len(nrow(cells))) for (rule in names(RULES)) {
    c <- cells[i, ]
    x <- bm[bm$scenario == c$scenario & bm$n == c$n & bm$rule == rule, ]
    r <- rates(x, c$null)
    emit("| ", c$scenario, " | ", c$n, " | ", c$p, " | ", rule, " | ", nrow(x), " | ", r$false, " | ", r$any, " | ", r$power, " | ",
      r$exact, " |")
    if (c$null && rule == "local") gate[[length(gate) + 1]] <- data.frame(cell = paste("null n", c$n), rule = rule,
      what = "useless predictor selected", k = sum(x$false_selected), of = sum(x$useless))
    if (c$null && rule %in% c("global_max", "global_se")) gate[[length(gate) + 1]] <- data.frame(cell = paste("null n", c$n), rule = rule,
      what = "data set with a false selection", k = sum(x$false_selected > 0), of = nrow(x))
  }
  emit("")
  if (any(d$method == "dbarts")) {
    emit("## The same procedure with dbarts")
    emit("")
    emit("The same model and rules, on the same data sets (the first ones of each cell): 10 dbarts fits of 20 trees on the",
      " data and 100 on permuted responses, 250 burn-in and 1000 kept draws, uniform split probabilities and fixed k as",
      " bartMachine's selection models; each predictor's share of the splits (dbarts' `varcount`); the cutoffs by",
      " bartMachine's own code. Each cell is bartMachine / dbarts. Seconds and CPU seconds are for the selection (bartMachine",
      " also fits the model it is given); memory is the peak of a fresh R process running it, on the first data set only.",
      " bartMachine runs its selection models in parallel and dbarts' here run one after another, so compare CPU seconds.")
    emit("")
    emit("| scenario | n | rule | data sets | false per useless predictor | any false | power | exact | secs | CPU secs | peak MB |")
    emit("|---|---|---|---|---|---|---|---|---|---|---|")
    db <- d[d$method == "dbarts", ]
    for (i in seq_len(nrow(cells))) for (rule in names(RULES)) {
      c <- cells[i, ]
      y <- db[db$scenario == c$scenario & db$n == c$n & db$rule == rule, ]
      if (!nrow(y)) next
      x <- bm[bm$scenario == c$scenario & bm$n == c$n & bm$rule == rule & bm$rep %in% y$rep, ]
      a <- rates(x, c$null); b <- rates(y, c$null)
      both <- function(u, v) paste(u, "/", v)
      res <- function(z, col, k) { v <- z[[col]][is.finite(z[[col]])]; if (length(v)) fmt(mean(v), k) else "" }
      emit("| ", c$scenario, " | ", c$n, " | ", rule, " | ", nrow(y), " | ", both(a$false, b$false), " | ", both(a$any, b$any), " | ",
        both(a$power, b$power), " | ", both(a$exact, b$exact), " | ", both(res(x, "secs", 1), res(y, "secs", 1)), " | ",
        both(res(x, "cpu", 1), res(y, "cpu", 1)), " | ", both(res(x, "mem", 0), res(y, "mem", 0)), " |")
    }
    emit("")
  }
  emit("## Resources of bartMachine's selection")
  emit("")
  emit("| scenario | n | data sets | median secs | median CPU secs | peak MB (first data set) |")
  emit("|---|---|---|---|---|---|")
  for (i in seq_len(nrow(cells))) {
    c <- cells[i, ]
    x <- bm[bm$scenario == c$scenario & bm$n == c$n & bm$rule == "local", ]
    emit("| ", c$scenario, " | ", c$n, " | ", nrow(x), " | ", fmt(median(x$secs), 1), " | ", fmt(median(x$cpu), 1), " | ",
      if (any(is.finite(x$mem))) fmt(max(x$mem, na.rm = TRUE), 0) else "", " |")
  }
  emit("")
  if (failed) emit("Selections that failed with an error: ", failed, ".", "")
  ok <- TRUE
  if (length(gate)) {
    g <- do.call(rbind, gate)
    g$p_one_sided <- mapply(function(k, n) binom.test(k, n, 0.05, alternative = "greater")$p.value, g$k, g$of)
    bonf <- 0.01 / nrow(g)
    emit("## Gate: error rates when no predictor matters (bartMachine)")
    emit("")
    emit("| cell | rule | counted | rate | one-sided p | verdict |")
    emit("|---|---|---|---|---|---|")
    for (i in seq_len(nrow(g))) emit("| ", g$cell[i], " | ", g$rule[i], " | ", g$what[i], " | ", g$k[i], " of ", g$of[i], " | ",
      formatC(g$p_one_sided[i], format = "g", digits = 3), " | ", if (g$p_one_sided[i] < bonf) "**too many**" else "ok", " |")
    emit("")
    ok <- all(g$p_one_sided >= bonf)
    emit(if (ok) "Gate passed" else "**Gate failed**", " (Bonferroni alpha ", formatC(bonf, format = "g", digits = 3), ").")
  }
  out <- arg("report", "varsel-report.md")
  writeLines(lines, out)
  cat(lines, sep = "\n")
  if (!ok) quit(status = 1)
}

switch(mode, run = run(), report = report(), probe = probe(), stop("mode is run, report or probe"))
