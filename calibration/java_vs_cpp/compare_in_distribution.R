#!/usr/bin/env Rscript
# Two builds of the engine that should sample the same posterior with different random numbers: many seeds of each on the
# recorded models, and z-tests on statistics of the fits. Used for every change after the draw-for-draw comparison
# (compare.R) that changes the random numbers but not the model. Usage:
#   Rscript compare_in_distribution.R <lib A> <lib B> <package> <java.rds> <seeds> <regular expression of cases>
# BOTH (environment): an R expression for a list of settings changed in both builds; ONLY_B: in build B only.
args <- commandArgs(trailingOnly = TRUE)
records <- readRDS(args[4])
records <- records[grepl(args[6], names(records))]
seeds <- as.integer(args[5])
cores <- as.integer(Sys.getenv("CORES", "10"))
both <- eval(parse(text = Sys.getenv("BOTH", "list()")))
only_b <- eval(parse(text = Sys.getenv("ONLY_B", "list()")))
stats_of <- function(lib, offset, change) {
  # each build in its own R processes, as two copies of one package cannot be loaded together
  script <- function(lib, package, records, seeds, offset, change, cores) {
    e <- loadNamespace(package, lib.loc = c(lib, .libPaths()))
    lapply(records, function(r) {
      s <- modifyList(r$settings, change)
      do.call(rbind, parallel::mclapply(seq_len(seeds), function(i) {
        s$seed <- offset + 1000L * i
        f <- e$bart_build_cpp(r$x, r$y, s, 1L, TRUE, FALSE)
        d <- e$bart_posterior_cpp(f$forest, r$x[seq_len(min(5, nrow(r$x))), , drop = FALSE], 1L)
        after <- array(as.integer(f$mh_record), dim(f$mh_record))[-(1:(s$num_burn_in + 1)), , , drop = FALSE]
        accepted <- function(step) mean((after %% 2L == 1L)[after %/% 2L == step])
        props <- colSums(e$bart_count_splits_cpp(f$forest, FALSE))
        shapes <- e$bart_tree_shapes_cpp(f$forest)
        ci <- e$bart_credible_intervals_cpp(d, 0.95, 1L)
        c(fit = d |> rowMeans(), width = rowMeans(ci[, 2:1] %*% diag(c(1, -1))), sigsq = mean(f$kept_sigsqs),
          sd_sigsq = sd(f$kept_sigsqs), grow = accepted(1L), prune = accepted(2L), change = accepted(3L),
          nodes = mean(shapes$num_nodes), depth = mean(shapes$depths), props = head(props / sum(props), 5),
          rmse = sqrt(mean((f$in_sample_mean - r$y)^2)))
      }, mc.cores = cores))
    })
  }
  callr_args <- tempfile(); out <- tempfile()
  saveRDS(list(script = script, args = list(lib, args[3], records, seeds, offset, change, cores)), callr_args)
  system2("Rscript", c("-e", shQuote(sprintf("a <- readRDS('%s'); saveRDS(do.call(a$script, a$args), '%s')", callr_args, out))))
  readRDS(out)
}
a <- stats_of(args[1], 0L, both)
b <- stats_of(args[2], 500L, modifyList(both, only_b))
all_z <- c()
for (name in names(records)) {
  x <- a[[name]]; y <- b[[name]]
  z <- (colMeans(y) - colMeans(x)) / sqrt(apply(x, 2, var) / nrow(x) + apply(y, 2, var) / nrow(y))
  z <- z[is.finite(z)]
  all_z <- c(all_z, setNames(z, paste(name, names(z))))
  cat(sprintf("%-28s nodes %.3f / %.3f  rmse %.4f / %.4f  mean z^2 %.2f  largest |z| %.1f (%s)\n", name, mean(x[, "nodes"]),
    mean(y[, "nodes"]), mean(x[, "rmse"]), mean(y[, "rmse"]), mean(z^2), max(abs(z)), names(z)[which.max(abs(z))]))
}
cat(sprintf("%d statistics: mean z^2 %.2f (1 expected), %.1f%% beyond 1.96 (5%% expected), largest |z| %.1f (about %.1f expected)\n",
  length(all_z), mean(all_z^2), 100 * mean(abs(all_z) > 1.96), max(abs(all_z)), qnorm(1 - 0.25 / length(all_z))))
print(round(sort(all_z[abs(all_z) > 3]), 1))
