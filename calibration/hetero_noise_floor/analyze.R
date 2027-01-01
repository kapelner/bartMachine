#!/usr/bin/env Rscript
# Tables and verdict of the study of a floor of 0.01 sigma_0 on the noise s(x). Usage: analyze.R <directory of the .rds files of study.R> <replicates planned>
#
# WORDS. A fit has EXPLODED if its 95% intervals are on average more than 5 times as wide as those of the constant-variance model on the same data, or its CRPS is more than twice
# that model's. "ties": the 20 simulated problems with many equal responses and the 28 real data sets whose most frequent response has at least 10% of the rows; "none": the 20 other
# simulated problems, 8 of them with truly tiny noise in 40% of the space, and the 19 other real data sets. Everything compares floor and no floor on the same data and seed. Ratios are
# geometric means over the replicates of a problem, then over problems, with the standard error over problems; "at most x" for a mean means: mean + 2 standard errors at most x.
#
# THE RULE, fixed before any result of this study was seen (2026-12-31). It only recommends: the maintainer decides. All scores are bounded or robust to single rows; the log density
# and the share of rows without density are not used.
# An OPTION (off by default) is recommended if all of these hold:
#   O1 need: without the floor at least 1% of the fits of the ties problems explode, over both lengths (burn-in 250 and 2500) together;
#   O2 cure: with it at least 80% fewer do;
#   O3 ties, burn-in 250: CRPS ratio at most 1.005, RMSE ratio at most 1.005, |coverage - 95| on average at most 0.5 points larger;
#   O4 harm, none, burn-in 250: the same three limits, and no single problem whose CRPS is more than 2% higher by more than 3 standard errors over its replicates;
#   O5 real data: at least one real data set on which at least 10% of the fits without the floor explode at one of the lengths and at most a third as many with it; or on the
#      real ties data sets a CRPS lower by more than 2 standard errors at one of the lengths.
# A floor that is ALWAYS ON (a documented change of seeded results) is recommended if besides
#   A1 in the region of truly tiny noise the CRPS is on none of the 8 problems more than 5% higher (the estimate alone, whatever its standard error);
#   A2 with a sigma_0 10 times too large and 10 times too small the limits of O4 hold on "none" as well.
# A TIE, that is any criterion missed, by however little, or not decidable, leads to NO FLOOR: the burden is on the change.
# "again" (no floor, another seed) shows what chance alone does to each number; it decides nothing.
args <- commandArgs(TRUE)
files <- list.files(args[1], "\\.rds$", full.names = TRUE, recursive = TRUE); stopifnot(!anyDuplicated(basename(files)))
r <- do.call(rbind, lapply(files, readRDS)); reps <- as.integer(args[2]); units <- unique(r[c("id", "rep")])
cat(sprintf("%d replicates of %d problems (planned %d of 87), commits %s; fits %d of %d planned; with a non-finite f, s or CRPS: %d\n", nrow(units), length(unique(r$id)), 87 * reps, paste(unique(substr(r$sha, 1, 8)), collapse = " "),
  nrow(r), 870 * reps, sum(r$nonfinite > 0 | !is.finite(r$crps) | !is.finite(r$rmse))))
cat("problems with fewer replicates:", paste(names(which(table(units$id) < reps)), collapse = " "), "\n")
row <- function(...) cat("|", paste(c(...), collapse = " | "), "|\n"); header <- function(...) { row(...); cat("|", strrep("---|", length(c(...))), "\n", sep = "") }
se <- function(x) if (length(x) < 2) NA else sd(x) / sqrt(length(x))
key <- paste(r$id, r$rep); con <- r[r$name == "constant", ]; at <- match(key, paste(con$id, con$rep))
r$exploded <- r$width > 5 * con$width[at] | r$crps > 2 * con$crps[at]
group <- tapply(r$group, r$id, `[`, 1); kind <- tapply(r$kind, r$id, `[`, 1); tiny <- tapply(r$tiny, r$id, any)
ids <- function(g, k = c("sim", "real")) names(group)[group == g & kind %in% k]
paired <- function(a, b, column, which, fun = function(x, y) log(x / y)) { p <- r[r$name == a & r$id %in% which, ]; q <- r[r$name == b, ]; v <- fun(p[[column]], q[[column]][match(paste(p$id, p$rep), paste(q$id, q$rep))]); split(v, p$id) }
ratio <- function(x) { m <- vapply(x, mean, 0); c(mean = mean(m), se = se(m)) }
show <- function(v, d = 4) sprintf("%.*f (%.*f)", d, exp(v[1]), d, exp(v[1]) * v[2]); pct <- function(x) sprintf("%d of %d", sum(x), length(x))
off <- function(x, y) abs(x - 95) - abs(y - 95)
off_of <- function(a, b, which) { q <- function(n) { p <- r[r$name == n & r$id %in% which, ]; tapply(p$cover, p$id, mean) }; mean(off(q(a), q(b))) }  # of each problem's mean coverage
ex <- function(name, which) r$exploded[r$name == name & r$id %in% which]
pairs <- list(c("floor", "none"), c("again", "none"), c("long_floor", "long_none"), c("hi_floor", "hi_none"), c("lo_floor", "lo_none"))
sets <- list("ties" = ids("ties"), "ties, simulated" = ids("ties", "sim"), "ties, real" = ids("ties", "real"), "none" = ids("none"), "none, simulated" = ids("none", "sim"), "none, real" = ids("none", "real"))

for (s in names(sets)) { cat(sprintf("\n## %s (%d problems)\n\n", s, length(sets[[s]]))); header("compared", "CRPS ratio", "RMSE ratio", "width ratio, median interval", "|coverage - 95|, difference", "exploded, first", "exploded, second", "worst problem: CRPS ratio")
  for (p in pairs) { x <- paired(p[1], p[2], "crps", sets[[s]]); w <- which.max(vapply(x, mean, 0))
    row(paste(p, collapse = " / "), show(ratio(x)), show(ratio(paired(p[1], p[2], "rmse", sets[[s]]))), show(ratio(paired(p[1], p[2], "width_median", sets[[s]]))), sprintf("%.2f", off_of(p[1], p[2], sets[[s]])), pct(ex(p[1], sets[[s]])), pct(ex(p[2], sets[[s]])),
      sprintf("%s %.3f (%.3f)", names(x)[w], exp(mean(x[[w]])), se(x[[w]]))) } }

cat("\n## Every problem: fits exploded without / with the floor; CRPS and RMSE with the floor / without\n\n")
header("problem", "group", "most frequent response, %", "sigma_0 / sd(y)", "exploded", "burn-in 2500", "largest s / sd(y)", "with the floor", "rows with s < sd(y) / 1000, %", "burn-in 2500", "CRPS", "RMSE", "CRPS, burn-in 2500", "CRPS, another seed", "no floor: CRPS / constant", "RMSE / constant", "coverage none, floor, constant")
one <- function(x) sprintf("%.3f (%.3f)", exp(mean(x[[1]])), se(x[[1]]))
for (i in unlist(sets[c("ties, simulated", "ties, real", "none, simulated", "none, real")])) { v <- function(n, column, f = mean) f(r[[column]][r$id == i & r$name == n])
  row(i, group[[i]], sprintf("%.1f", 100 * v("none", "top_share")), sprintf("%.2f", v("none", "sigma0")), paste(sum(ex("none", i)), "/", sum(ex("floor", i))), paste(sum(ex("long_none", i)), "/", sum(ex("long_floor", i))),
    sprintf("%.1e", v("none", "max_s", max)), sprintf("%.1e", v("floor", "max_s", max)), sprintf("%.1f", v("none", "low_rows")), sprintf("%.1f", v("long_none", "low_rows")), one(paired("floor", "none", "crps", i)), one(paired("floor", "none", "rmse", i)),
    one(paired("long_floor", "long_none", "crps", i)), one(paired("again", "none", "crps", i)), one(paired("none", "constant", "crps", i)), one(paired("none", "constant", "rmse", i)), sprintf("%.1f %.1f %.1f", v("none", "cover"), v("floor", "cover"), v("constant", "cover"))) }

cat("\n## Truly tiny noise in 40% of the space: that region alone\n\n"); header("problem", "CRPS ratio there", "RMSE ratio there", "width ratio there", "coverage none, floor", "CRPS ratio elsewhere", "sigma_0 10 times too large: CRPS ratio there", "burn-in 2500: CRPS ratio there")
T <- names(tiny)[tiny]; for (i in T) { v <- function(n, column) mean(r[[column]][r$id == i & r$name == n]); row(i, one(paired("floor", "none", "crps_tiny", i)), one(paired("floor", "none", "rmse_tiny", i)), one(paired("floor", "none", "width_tiny", i)), sprintf("%.1f %.1f", v("none", "cover_tiny"), v("floor", "cover_tiny")),
  one(paired("floor", "none", "crps_rest", i)), one(paired("hi_floor", "hi_none", "crps_tiny", i)), one(paired("long_floor", "long_none", "crps_tiny", i))) }

cat("\n## The rule\n\n"); say <- function(name, ok, ...) { cat(sprintf("%s %s: %s\n", name, if (isTRUE(ok)) "holds" else "FAILS", paste0(...))); isTRUE(ok) }
limits <- function(a, b, which) { x <- ratio(paired(a, b, "crps", which)); y <- ratio(paired(a, b, "rmse", which)); z <- off_of(a, b, which); list(ok = x[1] + 2 * x[2] <= log(1.005) && y[1] + 2 * y[2] <= log(1.005) && z <= 0.5, text = sprintf("CRPS %s, RMSE %s, coverage %.2f", show(x), show(y), z)) }
bad <- function(a, b, which) { x <- paired(a, b, "crps", which); names(x)[vapply(x, function(v) mean(v) > log(1.02) && mean(v) > 3 * se(v), NA)] }
G <- ids("ties"); N <- ids("none"); before <- c(ex("none", G), ex("long_none", G)); after <- c(ex("floor", G), ex("long_floor", G))
o1 <- say("O1", mean(before) >= 0.01, pct(before), " fits explode without the floor")
o2 <- say("O2", sum(before) > 0 && sum(after) <= 0.2 * sum(before), pct(after), " with it")
l <- limits("floor", "none", G); o3 <- say("O3", l$ok, l$text)
l <- limits("floor", "none", N); b <- bad("floor", "none", N); o4 <- say("O4", l$ok && !length(b), l$text, "; single problems: ", paste(b, collapse = " ")); cat("   chance alone (another seed): ", limits("again", "none", N)$text, "; single problems: ", paste(bad("again", "none", N), collapse = " "), "\n", sep = "")
R <- ids("ties", "real"); hit <- unlist(lapply(R, function(i) if ((mean(ex("none", i)) >= 0.1 && sum(ex("floor", i)) <= sum(ex("none", i)) / 3) || (mean(ex("long_none", i)) >= 0.1 && sum(ex("long_floor", i)) <= sum(ex("long_none", i)) / 3)) i))
x <- ratio(paired("floor", "none", "crps", R)); y <- ratio(paired("long_floor", "long_none", "crps", R))
o5 <- say("O5", length(hit) > 0 || x[1] + 2 * x[2] < 0 || y[1] + 2 * y[2] < 0, "real data sets that explode: ", paste(hit, collapse = " "), "; CRPS ", show(x), ", burn-in 2500 ", show(y))
option <- o1 && o2 && o3 && o4 && o5
w <- vapply(paired("floor", "none", "crps_tiny", T), mean, 0); a1 <- say("A1", all(w <= log(1.05)), "largest CRPS ratio in a region of tiny noise ", sprintf("%.3f", exp(max(w))), " (", names(which.max(w)), ")")
h <- limits("hi_floor", "hi_none", N); g <- limits("lo_floor", "lo_none", N); bh <- bad("hi_floor", "hi_none", N); bl <- bad("lo_floor", "lo_none", N)
a2 <- say("A2", h$ok && g$ok && !length(bh) && !length(bl), "10 times too large: ", h$text, "; ", paste(bh, collapse = " "), "; 10 times too small: ", g$text, "; ", paste(bl, collapse = " "))
cat("\nVERDICT:", if (option && a1 && a2) "a floor, always on" else if (option) "a floor as an option, off by default" else "no floor", "\n")
