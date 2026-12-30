# The cells: a function of ../run_study.R, n, regression or classification, and the sparse prior (TRUE is the default)
CELLS <- list(
  friedman = list(sim = "sim-friedman", n = 1000L, setting = "regression", sparse = TRUE),
  linear   = list(sim = "sim-linear", n = 200L, setting = "regression", sparse = TRUE),          # the small easy case
  step     = list(sim = "sim-step", n = 1000L, setting = "regression", sparse = TRUE),
  class    = list(sim = "sim-friedman", n = 1000L, setting = "classification", sparse = TRUE),
  dense    = list(sim = "sim-friedman", n = 1000L, setting = "regression", sparse = FALSE))      # the data of the first cell, sparse = FALSE
FIRST <- 60L    # num_burn_in of the pool: the split probabilities are updated from iteration 31 on; the earliest window starts after 250 / 4 = 62.5
THIN <- 4L
N_TEST <- 250L; N_MONITOR <- 50L
cell_data <- function(cell, set) {
  d <- simulate(cell$sim, cell$n, 7700000L + 10000L * match(cell$sim, names(dgps)) + cell$n + set, N_TEST, cell$setting)
  if (cell$setting == "classification") d$ft <- qnorm(d$ft)   # everything on the latent scale, where the model's f(x) lives
  set.seed(set); d$monitor <- sort(sample(cell$n, N_MONITOR)); d
}
