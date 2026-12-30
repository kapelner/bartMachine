# The fits of each batch. A: r_cpu, one factor at a time, sparse = FALSE and matched priors unless said. S: simulations. R: real data. bartMachine's defaults
# otherwise (sparse = TRUE in S and R, since the recommendation is about them), 200 trees, k = 2, 4 chains of 250 burn-in and 250 kept iterations
sparse <- function(...) list(sparse = TRUE, ...)
A <- list()
for (centre in c("midrange", "mean")) for (cuts in c("distinct", "value")) for (gp in c(FALSE, TRUE))   # 2 x 2 x 2: centre, split values, moves
  A[[paste("bm", centre, cuts, if (gp) "gp" else "all", sep = "_")]] <- c(list(centre = centre, gp = gp), if (cuts == "value") list(cuts = 10000L))
for (centre in c("midrange", "mean")) for (cuts in c("distinct", "value")) A[[paste("st", centre, cuts, sep = "_")]] <- list(pkg = "st", centre = centre, ranks = cuts == "distinct")
A <- c(A, list(bm_seed2 = list(seed2 = TRUE), st_seed2 = list(pkg = "st", centre = "mean", seed2 = TRUE), bm_median = list(centre = "median"), bm_grid100 = list(cuts = 100L), bm_grid100_mean = list(cuts = 100L, centre = "mean"),
  st_min5 = list(pkg = "st", centre = "mean", min_leaf = 5), st_sampled = list(pkg = "st", centre = "mean", sampled = TRUE), st_min5_sampled = list(pkg = "st", centre = "mean", min_leaf = 5, sampled = TRUE),
  bart_midrange = list(pkg = "bart"), bart_mean = list(pkg = "bart", centre = "mean"),
  bm_k1 = list(k = 1), bm_k1_mean = list(k = 1, centre = "mean"), bm_k3 = list(k = 3), bm_k3_mean = list(k = 3, centre = "mean"), bm_k5 = list(k = 5), bm_k5_mean = list(k = 5, centre = "mean"),
  bm_s0_quarter = list(s0 = 1 / 4), bm_s0_four = list(s0 = 4), bm_log = list(log = TRUE), bm_log_mean = list(log = TRUE, centre = "mean"), bm_log_value = list(log = TRUE, cuts = 10000L),
  bm_m50 = list(m = 50), bm_m50_mean = list(m = 50, centre = "mean"),
  bm_sparse = sparse(), bm_sparse_mean = sparse(centre = "mean"), bm_sparse_grid100 = sparse(cuts = 100L),
  bm_long = list(burn = 5000, thin = 10), bm_long_mean = list(burn = 5000, thin = 10, centre = "mean"), bm_long_value = list(burn = 5000, thin = 10, cuts = 10000L), bm_long_value_mean = list(burn = 5000, thin = 10, cuts = 10000L, centre = "mean"),
  st_long = list(pkg = "st", centre = "mean", burn = 5000, thin = 10), st_long_distinct = list(pkg = "st", centre = "mean", burn = 5000, thin = 10, ranks = TRUE)))
core <- list()
for (centre in c("midrange", "mean")) for (m in c(200, 50)) for (k in c(2, 3, 5)) core[[paste0(centre, "_k", k, "_m", m)]] <- sparse(centre = centre, m = m, k = k)
S <- c(core, list(median_k2_m200 = sparse(centre = "median"), median_k2_m50 = sparse(centre = "median", m = 50), seed2_k2_m200 = sparse(seed2 = TRUE), seed2_k2_m50 = sparse(seed2 = TRUE, m = 50), seed2_k5_m200 = sparse(seed2 = TRUE, k = 5),
  grid100 = sparse(cuts = 100L), log = sparse(log = TRUE), log_mean = sparse(log = TRUE, centre = "mean")))
R <- c(S, list(grid100_mean = sparse(cuts = 100L, centre = "mean"), dense = list(), dense_mean = list(centre = "mean")))
CV <- c("midrange", "mean")  # batch R also chooses k from 2, 3, 5 by five-fold cross-validation at 200 trees, for either centre, with one chain per fold as bartMachineCV
# F: a follow-up on new splits of the one new data set that seemed to gain from the mean (ctr23_auction_verification), three seeds each
F <- list(); for (c in c("midrange", "mean")) for (b in 0:2) F[[paste0(c, b)]] <- sparse(centre = c, seed_shift = 1000L * b)
