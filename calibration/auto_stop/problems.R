# The data of a unit: a simulated cell of ../auto_burn_in/cells.R, or a real data set of the calibration study with one of its 10 folds held out (set = fold). Needs common.R, load_study_definitions(), cells.R
DATA_DIR <- Sys.getenv("STUDY_DATASETS", file.path(ROOT, "datasets"))
REAL <- list(boston = "r_boston", concrete = "r_concretedata", winered = "r_wine_red", cpu = "r_cpu", ankara = "r_ankara", breast = "c_breastcancer", ionosphere = "c_ionosphere")
problem <- function(cell, set) {
  if (cell %in% names(CELLS)) {
    cl <- CELLS[[cell]]; d <- cell_data(cl, set); f <- dgps[[cl$sim]]$f(d$X); class <- cl$setting == "classification"
    d$truth <- (if (class) plogis(2 * (f - mean(f)) / sd(f)) else f)[d$monitor]; if (class) d$ft <- pnorm(d$ft)       # probabilities
    return(c(d, list(class = class, sparse = cl$sparse, noise_sd = if (class) NA else dgps[[cl$sim]]$sd)))
  }
  name <- REAL[[cell]]; class <- startsWith(name, "c_"); r <- read.csv(file.path(DATA_DIR, paste0(name, ".csv")), header = !class); r <- r[complete.cases(r), ]   # as read_regression() and confirm.R do
  r[] <- lapply(r, function(v) if (is.character(v)) factor(v) else v); y <- r[[ncol(r)]]; if (class) y <- as.integer(factor(y)) - 1L; X <- r[, -ncol(r), drop = FALSE]
  set.seed(if (class) 800000L else 700000L); fold <- sample(rep_len(1:10, length(y))); tr <- fold != set
  set.seed(set); list(X = X[tr, , drop = FALSE], y = y[tr], Xt = X[!tr, , drop = FALSE], yt = y[!tr], ft = NULL, truth = NULL, monitor = sort(sample(sum(tr), min(50L, sum(tr)))), class = class, sparse = TRUE, noise_sd = NA)
}
# the marks at which the running sums of the held-out predictions are kept: every start and every end that analyze_chains.R can ask for
MARKS <- sort(unique(c(0, unlist(lapply(CHECKPOINTS, function(b) c(b, b + outer(250 * 2^(0:8), c(4, 8, 16), "/")))))))
