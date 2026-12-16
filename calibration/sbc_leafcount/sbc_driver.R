# Exact simulation-based calibration of bartMachine's sampler with the leaf-count fix (see README.md): a copy of
# ../sbc_exact/sbc_driver.R where the prior trees are drawn from the generative tree prior directly (a leaf that cannot
# split has factor 1, the prior the fixed sampler targets), instead of by rejection sampling of the old sampler's prior.
# The uniform the rejection step drew is still drawn (and ignored), so a replicate's data are identical to those of
# ../sbc_exact/ unless a tree there was rejected and redrawn.
# Original header:
# Exact simulation-based calibration of bartMachine's sampler (see README.md).
# (trees, leaf values, sigma^2, y) are drawn from exactly the prior the sampler uses, and the sampler is run with that
# same prior: no rescaling of y, and sigma_mu^2, nu and lambda fixed through the debug hook
# bartMachine.debug.exactPrior (exact_prior_hook.diff), alpha = 0.95, beta = 2 as in the simulation.
# Usage: Rscript sbc_driver.R <lib> <rep_from> <rep_to> <claim_dir> <out.csv> [burn_in, default 250]
# Several workers can share one claim_dir: each takes the next replicate not yet claimed (an atomic mkdir), so the
# replicates done at any time are close to 1..R. Each worker writes its own out.csv.
args <- commandArgs(trailingOnly = TRUE)
lib <- args[1]; r_from <- as.integer(args[2]); r_to <- as.integer(args[3]); claim_dir <- args[4]; out <- args[5]
BURN_IN <- if (length(args) >= 6) as.integer(args[6]) else 250L
dir.create(claim_dir, showWarnings = FALSE, recursive = TRUE)
options(java.parameters = c("-Xmx1500m", "--add-modules=jdk.incubator.vector", "-XX:ActiveProcessorCount=1"))
suppressPackageStartupMessages(library(bartMachine, lib.loc = lib))
cat("loaded from", find.package("bartMachine"), "\n")
set_bart_machine_num_cores(1, verbose = FALSE)

NUM_TREES <- 200; NUM_CHAINS <- 4L; ITER <- 1000
ALPHA <- 0.95; BETA <- 2
n <- 250L; n_test <- 50L; p <- 10L; L <- 99
# the prior, fixed in advance on the scale of y
SIGMA_MU <- 0.5 / (2 * sqrt(NUM_TREES))          # as in run_sbc(); prior var of f = NUM_TREES * SIGMA_MU^2 = 0.0625
NU <- 3
LAMBDA <- qchisq(0.1, NU) / NU * NUM_TREES * SIGMA_MU^2  # bartMachine's q = 0.9 rule with var(f) as the "estimate"
rJava::.jcall("java/lang/System", "S", "setProperty", "bartMachine.debug.exactPrior",
  sprintf("%.17g,%.17g,%.17g", SIGMA_MU^2, NU, LAMBDA))

# One tree from the prior the fixed sampler targets. Splits use the TRAINING records only (the sampler never sees the
# test points): a node splits with probability ALPHA (1 + depth)^-BETA if some predictor has at least two distinct
# values among its records (otherwise it is a leaf with probability 1); the predictor is uniform among those, the split
# value uniform among the node's distinct values except the largest, and x <= value goes left.
draw_tree <- function(X, X_test) {
  repeat {
    leaves <- list(); acc <- 1
    grow <- function(itr, ite, depth) {
      ps <- ALPHA * (1 + depth)^(-BETA)
      splittable <- which(apply(X[itr, , drop = FALSE], 2, function(col) any(col != col[1])))
      if (length(splittable) > 0 && runif(1) < ps) {
        j <- splittable[sample.int(length(splittable), 1)]
        vals <- sort(unique(X[itr, j]))
        s <- vals[sample.int(length(vals) - 1, 1)]
        grow(itr[X[itr, j] <= s], ite[X_test[ite, j] <= s], depth + 1)
        grow(itr[X[itr, j] > s], ite[X_test[ite, j] > s], depth + 1)
      } else {
        if (length(splittable) == 0) acc <<- acc * (1 - ps)
        leaves[[length(leaves) + 1]] <<- list(itr = itr, ite = ite)
      }
    }
    grow(seq_len(nrow(X)), seq_len(nrow(X_test)), 0)
    runif(1)  # the uniform of ../sbc_exact/'s rejection step, drawn so the random stream stays the same
    break
  }
  f <- numeric(nrow(X)); ft <- numeric(nrow(X_test))
  for (lf in leaves) { mu <- rnorm(1, 0, SIGMA_MU); f[lf$itr] <- mu; ft[lf$ite] <- mu }
  list(f = f, ft = ft, unsplittable = acc < 1, n_unspl_leaves = sum(vapply(leaves, function(lf) length(lf$itr) < 2, TRUE)))
}

rank_among <- function(draws, truth) rowSums(draws < truth)
res <- list()
for (r in r_from:r_to) {
  if (!dir.create(file.path(claim_dir, r), showWarnings = FALSE)) next
  t0 <- proc.time()[["elapsed"]]
  set.seed(500000L + r)
  X <- matrix(runif(n * p), n); X_test <- matrix(runif(n_test * p), n_test)
  f <- numeric(n); ft <- numeric(n_test); n_unspl <- 0L
  n_unspl_leaves <- 0L
  for (t in seq_len(NUM_TREES)) { tr <- draw_tree(X, X_test); f <- f + tr$f; ft <- ft + tr$ft; n_unspl <- n_unspl + tr$unsplittable; n_unspl_leaves <- n_unspl_leaves + tr$n_unspl_leaves }
  sigsq <- NU * LAMBDA / rchisq(1, NU)
  y <- f + rnorm(n, sd = sqrt(sigsq))
  Xd <- data.frame(X); Xtd <- data.frame(X_test); names(Xtd) <- names(Xd)
  m <- bartMachine(Xd, y, num_trees = NUM_TREES, num_burn_in = BURN_IN, num_iterations_after_burn_in = ITER,
    num_chains = NUM_CHAINS, alpha = ALPHA, beta = BETA, seed = 500000L + r, verbose = FALSE)
  full <- bart_machine_get_posterior(m, Xtd)$y_hat_posterior_samples   # 1000 columns, chain by chain (250 each)
  s2 <- get_sigsqs(m)
  stopifnot(ncol(full) == ITER, length(s2) == ITER)
  per <- ITER / NUM_CHAINS
  thin99 <- round(seq(1, ITER, length.out = L))                         # as in run_sbc()
  thin16 <- as.vector(outer(round(per * (1:4) / 4), per * (0:3), `+`))  # 4 per chain, 62-63 iterations apart
  thin4 <- per * (1:4)                                                   # the last draw of each chain
  lo <- apply(full, 1, quantile, 0.025); hi <- apply(full, 1, quantile, 0.975)
  s2lo <- quantile(s2, 0.025); s2hi <- quantile(s2, 0.975)
  res[[length(res) + 1]] <- data.frame(rep = r, pt = seq_len(n_test),
    rank_f = rank_among(full[, thin99, drop = FALSE], ft),
    rank_f16 = rank_among(full[, thin16, drop = FALSE], ft),
    rank_f4 = rank_among(full[, thin4, drop = FALSE], ft),
    cov95 = as.integer(ft >= lo & ft <= hi), width95 = hi - lo,
    sigma_true = sqrt(sigsq), sigsq_mean = mean(s2), sigsq_rank = mean(s2 < sigsq),
    rank_s2 = sum(s2[thin99] < sigsq), rank_s2_16 = sum(s2[thin16] < sigsq), rank_s2_4 = sum(s2[thin4] < sigsq),
    s2cov95 = as.integer(sigsq >= s2lo & sigsq <= s2hi),
    sd_f = sd(c(f, ft)), trees_unsplittable = n_unspl, unsplittable_leaves = n_unspl_leaves,
    secs = proc.time()[["elapsed"]] - t0)
  write.csv(do.call(rbind, res), out, row.names = FALSE)
  rm(m); gc(verbose = FALSE)
}
