#!/usr/bin/env Rscript
# Replays smaller grids on the results of run.R. Usage: Rscript calibration/cv_grid_study/analyze.R <out directory of run.R>
#
# A grid's result on a problem and replicate is that of the point of the grid with the smallest out-of-fold error, as in
# bartMachineCV. Its loss is the error on the held-out data relative to the best point of the whole design (the "oracle", which no
# cross-validation reaches). Losses are averaged over replicates first, then over problems.
files <- list.files(commandArgs(TRUE)[1], "\\.rds$", full.names = TRUE)
res <- lapply(files, function(f) { d <- readRDS(f); d$run <- paste(d$problem, d$rep); d })
cat(length(files), "runs of", length(unique(unlist(lapply(res, function(d) d$problem)))), "problems\n")
pct <- function(x) sprintf("%.1f%%", 100 * x)

pick <- function(d, keep) { i <- which(keep); i[which.min(d$cv_error[i])] }
replay <- function(runs, keep_of) {
  rows <- do.call(rbind, lapply(runs, function(d) {
    keep <- keep_of(d); i <- pick(d, keep); n <- sum(keep)
    data.frame(problem = d$problem[1], loss = log(d$error[i] / min(d$error)), score = (d$score[i] - min(d$score)) / abs(min(d$score)),
      cover_f = d$cover_f[i], cover_y = d$cover_y[i], cost = if (n > 1) sum(d$cv_secs[keep]) else 0, k = d$k[i], trees = d$num_trees[i], nu = d$nu[i], q = d$q[i])
  }))
  by <- function(v) mean(tapply(rows[[v]], rows$problem, mean), na.rm = TRUE)
  list(rows = rows, loss = by("loss"), score = by("score"), cover_f = by("cover_f"), worst_f = suppressWarnings(min(tapply(rows$cover_f, rows$problem, mean), na.rm = TRUE)),
    cover_y = by("cover_y"), cost = sum(rows$cost), losses = tapply(rows$loss, rows$problem, mean))
}
member <- function(ks, nuqs, trees) function(d) d$part == "main" & d$k %in% ks & d$num_trees %in% trees & paste(d$nu, d$q) %in% nuqs
subsets <- function(x, sizes) unlist(lapply(sizes, function(s) if (s > length(x)) list() else utils::combn(x, s, simplify = FALSE)), recursive = FALSE)

for (type in c("regression", "classification")) {
  runs <- Filter(function(d) d$type[1] == type, res)
  if (!length(runs)) next
  main <- runs[[1]][runs[[1]]$part == "main", ]
  ks <- sort(unique(main$k)); nuqs <- unique(paste(main$nu, main$q)); all_trees <- sort(unique(main$num_trees))
  cat("\n======", type, "\n\nhow often cross-validation over the whole factorial picks each value, and the mean held-out loss of fixing it\n")
  full <- replay(runs, member(ks, nuqs, all_trees))
  for (v in c("k", "trees", "nuq")) {
    values <- if (v == "nuq") paste(full$rows$nu, full$rows$q) else full$rows[[v]]
    levels <- list(k = ks, trees = all_trees, nuq = nuqs)[[v]]
    if (length(levels) < 2) next
    for (l in levels) {
      fixed <- replay(runs, if (v == "k") member(l, nuqs, all_trees) else if (v == "trees") member(ks, nuqs, l) else member(ks, l, all_trees))
      cat(sprintf("  %-5s %-7s picked %3.0f%%   loss if fixed %5s  coverage of f %s (worst %s)\n", v, l, 100 * mean(values == l), pct(fixed$loss), pct(fixed$cover_f), pct(fixed$worst_f)))
    }
  }
  current <- if (type == "regression") member(c(2, 3, 5), c("3 0.9", "3 0.99", "10 0.75"), c(50, 200)) else member(c(0.5, 1, 2), nuqs, c(50, 200))
  single <- if (type == "regression") member(2, "3 0.9", 50) else member(2, nuqs, 50)
  show <- function(name, r) cat(sprintf("  %-46s loss %6s  score %6s  f covered %s (worst %s)  y covered %s  cv seconds %6.0f\n", name, pct(r$loss), pct(r$score), pct(r$cover_f), pct(r$worst_f), pct(r$cover_y), r$cost))
  cat("\ngrids (loss and score: excess over the oracle)\n")
  base <- replay(runs, current)
  show("no cross-validation (bartMachine's defaults)", replay(runs, single)); show("bartMachineCV's grid of 1.4.5", base); show("the whole factorial", full)
  show("factorial and fill (all parameters)", replay(runs, function(d) rep(TRUE, nrow(d))))
  show("the factorial and the tree prior's fill at 50 or 200", replay(runs, function(d) d$num_trees %in% c(50, 200)))

  agree <- function(v) mean(tapply(v, base$rows$problem, function(x) if (length(x) < 2) NA else mean(outer(x, x, "==")[upper.tri(diag(length(x)))])), na.rm = TRUE)
  cat(sprintf("\nstability: two replicates or splits of a problem pick the same k in %.0f%%, trees in %.0f%%, (nu, q) in %.0f%%, and the same point in %.0f%% (current grid)\n",
    100 * agree(base$rows$k), 100 * agree(base$rows$trees), 100 * agree(paste(base$rows$nu, base$rows$q)),
    100 * agree(paste(base$rows$k, base$rows$trees, base$rows$nu, base$rows$q))))

  # every subgrid that is not larger than the current one
  size <- sum(current(runs[[1]]))
  grids <- list()
  for (k in subsets(ks, 1:5)) for (nq in subsets(nuqs, seq_len(min(4, length(nuqs))))) for (tr in subsets(all_trees, 1:2))
    if (length(k) * length(nq) * length(tr) <= size) grids[[length(grids) + 1]] <- list(k = k, nq = nq, tr = tr)
  replays <- lapply(grids, function(g) replay(runs, member(g$k, g$nq, g$tr)))
  losses <- vapply(replays, function(r) r$losses, base$losses)
  # coverage of f on the simulations may not be worse than the current grid's by more than half a point
  safe <- vapply(replays, function(r) isTRUE(r$cover_f >= base$cover_f - 0.005 && r$worst_f >= base$worst_f - 0.01), NA)
  label <- function(g) paste0("k ", paste(g$k, collapse = ","), " | ", paste(sub(" ", "/", g$nq), collapse = ","), " | ", paste(g$tr, collapse = ","))
  cat("\nbest of", length(grids), "grids of at most", size, "points;", sum(safe), "of them keep the coverage of f\n")
  top <- order(colMeans(losses) + ifelse(safe, 0, Inf))[1:8]
  for (i in top) show(label(grids[[i]]), replays[[i]])
  # what choosing the grid this way gives on a problem that was not used to choose it
  out <- vapply(seq_len(nrow(losses)), function(p) { i <- which(safe)[which.min(colMeans(losses[-p, safe, drop = FALSE]))]; losses[p, i] }, 0)
  gain <- out - base$losses
  cat(sprintf("chosen without the problem it is judged on: loss %s against %s of the current grid; difference %s (standard error %s), better on %d of %d problems\n",
    pct(mean(out)), pct(mean(base$losses)), pct(mean(gain)), pct(sd(gain) / sqrt(length(gain))), sum(gain < 0), length(gain)))
  gain <- losses[, top[1]] - base$losses
  cat("the best grid against the current one by problem:\n"); print(round(100 * sort(gain), 1))
}
