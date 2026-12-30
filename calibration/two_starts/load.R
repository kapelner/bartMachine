# Reads the units of chains.R of one cell and data set, scaled by the posterior SD from the reference chains
CHECKPOINTS <- 250L * 2L^(0:6)
bind1 <- function(l) { d <- dim(l[[1]]); a <- do.call(rbind, lapply(l, matrix, nrow = d[1])); if (length(d) == 3) dim(a) <- c(nrow(a), d[2:3]); a }
read_units <- function(dir, key) lapply(sort(list.files(dir, paste0("^", key, "_[0-9]+[.]rds$"), full.names = TRUE)), readRDS)
load_set <- function(dir, cell, set, starts) {
  rf <- lapply(c("stump", "warm15"), function(s) read_units(dir, sprintf("%s_%d_ref-%s", cell, set, s))); rf <- rf[lengths(rf) > 0]
  get <- function(l, n) bind1(lapply(l, `[[`, n)); all <- do.call(c, rf)
  ref <- list(f = get(all, "f"), early = get(all, "f_early"), test = get(all, "test"), start = rep(seq_along(rf), lengths(rf) * 4))
  ref$sd <- sqrt(colMeans(get(all, "f2")) - colMeans(ref$f)^2); ref$half <- ave(seq_along(ref$start), ref$start, FUN = seq_along) %% 2   # both halves hold both starts
  for (s in c("leaves", "sigsq")) if (!is.null(all[[1]][[s]])) { m <- unlist(lapply(all, `[[`, s)); ref[[s]] <- m; ref[[paste0(s, "_sd")]] <- sqrt(mean(unlist(lapply(all, `[[`, paste0(s, "2")))) - mean(m)^2) }
  pools <- lapply(setNames(starts, starts), function(s) { l <- read_units(dir, sprintf("%s_%d_%s", cell, set, s)); if (!length(l)) return(NULL)
    p <- lapply(setNames(nm = c("win", "win2", "aft")), function(n) get(l, n)); p$test <- lapply(setNames(nm = c("4", "8", "16")), function(C) bind1(lapply(l, function(u) u$test[[C]])))
    if (!is.null(l[[1]]$draws)) { p$draws <- bind1(lapply(l, function(u) aperm(u$draws, c(2, 3, 1)))); p$draw_check <- l[[1]]$draw_check; p$draw_pos <- l[[1]]$draw_pos }
    for (n in c("leaves", "leaves2", "sigsq", "sigsq2")) if (!is.null(l[[1]][[n]])) p[[n]] <- do.call(cbind, lapply(l, `[[`, n))
    p$secs <- vapply(l, `[[`, 0, "secs"); p })
  list(ref = ref, pools = Filter(Negate(is.null), pools))
}
# Unbiased mean over rows of (mean of a - truth)(mean of b - truth). a, b: chains x rows; r1, r2: two independent halves of the reference; same: a and b are the same chains
cross_bias <- function(a, b, r1, r2, same) {
  ma <- colMeans(a); mb <- colMeans(b); n <- nrow(a)
  ab <- if (same) (n * mean(ma^2) - mean(a^2)) / (n - 1) else mean(ma * mb)
  ab - mean((ma + mb) / 2 * (colMeans(r1) + colMeans(r2))) + mean(colMeans(r1) * colMeans(r2))
}
root <- function(x) sign(x) * sqrt(abs(x))
