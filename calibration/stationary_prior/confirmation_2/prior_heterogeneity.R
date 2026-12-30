#!/usr/bin/env Rscript
# The prior that each arm of causal_coverage.R puts on the effect f(x, 1) - f(x, 0), without data: forests drawn from the prior in plain R (no fit).
# Columns: treatment, propensity score and 5 covariates, each as likely at a split; cutpoints from the values in the node. Units: the range of y (leaf sd = 0.5 / (k sqrt(m))).
# Usage: prior_heterogeneity.R <out.csv>
set.seed(1400000L)
n <- 200; X <- cbind(matrix(rnorm(3 * n), n), runif(n), rbinom(n, 1, 0.5), runif(n)); both <- rbind(cbind(0, X), cbind(1, X))
tree <- function(alpha, beta, sd) {
  out <- numeric(2 * n); pair <- FALSE
  grow <- function(rows, depth, used) {
    if (runif(1) < alpha * (1 + depth)^-beta) for (try in 1:10) {
      j <- sample.int(ncol(both), 1); v <- sort(unique(both[rows, j])); if (length(v) < 2) next
      cut <- v[sample.int(length(v) - 1, 1)]; l <- rows[both[rows, j] <= cut]; r <- rows[both[rows, j] > cut]; used <- c(used, j)
      if (1 %in% used && any(used != 1)) pair <<- TRUE
      grow(l, depth + 1, used); grow(r, depth + 1, used); return(invisible())
    }
    out[rows] <<- rnorm(1, 0, sd)
  }
  grow(seq_len(2 * n), 0, integer()); list(d = out[n + 1:n] - out[1:n], pair = pair)
}
arms <- list(base = c(50, .95, 2, 2), m50_a30 = c(50, .3, 2, 2), m200 = c(200, .95, 2, 2), m200_a30 = c(200, .3, 2, 2), m200_a30_deep = c(200, .3, .337, 2), m200_shallow = c(200, .95, 3.663, 2), m200_a30_k1 = c(200, .3, 2, 1))
o <- do.call(rbind, lapply(names(arms), function(a) { p <- arms[[a]]
  r <- replicate(400, { d <- numeric(n); k <- 0; for (t in seq_len(p[1])) { w <- tree(p[2], p[3], 0.5 / (p[4] * sqrt(p[1]))); d <- d + w$d; k <- k + w$pair }; c(mean(d), sd(d), k) })
  data.frame(arm = a, sd_average_effect = sd(r[1, ]), rms_heterogeneity = sqrt(mean(r[2, ]^2)), trees_with_treatment_and_covariate = mean(r[3, ]), share_of_trees = mean(r[3, ]) / p[1]) }))
o$ratio_to_average <- o$rms_heterogeneity / o$sd_average_effect; for (v in 2:6) o[[v]] <- signif(o[[v]], 3); write.csv(o, commandArgs(TRUE)[1], row.names = FALSE); print(o)
