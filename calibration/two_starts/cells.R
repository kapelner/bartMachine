# The data of the study. Simulated cells: a function of ../run_study.R (or p50, defined here), new seeds. Real data: those of ../num_chains/, a random 80/20 split per set.
# Neither auto_burn_in nor auto_stop used the real data sets here or the p = 50 function. All fixed before the first fit.
p50 <- function(X) 5 * sin(2 * pi * X[, 1]) + 6 * X[, 2] * X[, 3] + 4 * (X[, 4] > 0.4) * X[, 5] + 3 * abs(X[, 6] - 0.5)
CELLS <- list(
  friedman = list(sim = "sim-friedman", n = 1000L), step = list(sim = "sim-step", n = 1000L),       # hard
  linear = list(sim = "sim-linear", n = 200L), class = list(sim = "sim-friedman", n = 1000L, setting = "classification"),  # easy
  p50 = list(sim = "sim-p50", n = 500L),
  auction = list(file = "ctr23_361236"),                                                            # almost no noise
  airfoil = list(file = "ctr23_361235"), energy = list(file = "ctr23_361617"), fish = list(file = "ctr23_361621"),
  spacega = list(file = "ctr23_361623"), credit = list(file = "pmlb_credit_approval_germany"))
CHECKPOINTS <- 250L * 2L^(0:6)
FIRST <- 60L; THIN <- 4L          # num_burn_in of every chain: the same for both starts, so the sparse prior starts to learn at iteration 31 everywhere
N_ROWS <- 100L; N_TEST <- 250L; N_DRAWS_TEST <- 80L
STARTS <- list(stump = list(), warm5 = list(num_warm_start = 5L), warm15 = list(num_warm_start = 15L), warm60 = list(num_warm_start = 60L), prior = list(dispersed_starts = TRUE))
cell_data <- function(cn, set) {
  RNGkind("Mersenne-Twister")      # the same data whatever generator the caller uses
  cl <- CELLS[[cn]]
  if (!is.null(cl$sim)) {
    dgps[["sim-p50"]] <<- list(f = p50, sd = 1, p = 50L)
    st <- if (is.null(cl$setting)) "regression" else cl$setting
    d <- simulate(cl$sim, cl$n, 88000000L + 10000L * match(cn, names(CELLS)) + set, N_TEST, st); d$class <- st != "regression"
  } else {
    x <- readRDS(file.path(DATA, paste0(cl$file, ".rds"))); set.seed(88000000L + set); te <- sample(length(x$y), round(length(x$y) / 5)); keep <- te[seq_len(min(N_TEST, length(te)))]
    d <- list(X = x$X[-te, , drop = FALSE], y = x$y[-te], Xt = x$X[keep, , drop = FALSE], yt = x$y[keep], ft = NULL, class = startsWith(cl$file, "pmlb"))
  }
  set.seed(set); d$rows <- sort(sample(nrow(d$X), N_ROWS)); d
}
