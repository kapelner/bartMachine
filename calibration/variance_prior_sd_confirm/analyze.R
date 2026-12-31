#!/usr/bin/env Rscript
# The tables of study.R's records, and the rule for variance_prior_sd = 1 instead of the default 1.5.
#
# THE RULE, fixed before any result of this study was seen (2026-12-31). It only recommends: the maintainer decides, and the study changes no default.
# 1 is compared with 1.5 at the same number of mean trees, paired within every split or replicate. The replicates of a problem are averaged first (log ratios of CRPS and RMSE,
# differences of the others); means and standard errors (SE) are then over problems, each counting once. "Real" are the data sets without many equal responses, "tied" the others (fetch.R: fewer
# than 20 different responses, or one with 10% of the rows). The tied ones enter no criterion and are reported apart: s(x) may collapse there, and such data are not what the model is for.
# 1 is recommended if all of these hold:
#   P  (primary) real data, 50 mean trees: the CRPS is lower at 1 by more than 2 SE. The CRPS is a proper score of the whole prediction, which one row cannot rule.
#   A  real data, 50 trees: the RMSE is not higher; the mean ratio + 2 SE is at most 1.005.
#   B  real data, 50 trees: the log density x 100, without the 5% of the test rows at either end of the difference, is not lower by more than 1; the mean - 2 SE is at least -1.
#   C  coverage of the 95% prediction intervals of y in the third of the test rows with the most noise, 50 trees: it falls farther below 95% (coverage above counts as 95) by at most 1 point on average over the real
#      data, and over the simulations whose noise varies ("varying" and "both"); and on no problem clearly by more than 3 points.
#   D  simulations, 50 trees: the mean ratio of the CRPS is at most 1.005 over all, and at most 1.01 where the noise varies.
#   E  the worst problem, real or simulated, 50 trees: on none are the RMSE or the CRPS clearly higher by more than 3%.
#   F  200 mean trees, real data: the CRPS is not higher on average, and A and B hold.
# "Clearly by more than x" for a single problem: the estimate is beyond x and 2 SE of the problem away from no difference. The SE of a problem from J splits of a real data set is sd * sqrt(1 / J + o), where
# o = (test rows / training rows) * (rows of a split / rows of the data set) allows for the rows that splits share (Nadeau and Bengio 2003, scaled for data sets larger than a split); sd / sqrt(J) for simulations.
# Problems beyond x whose SE is too large to say so are named, and decide nothing.
# NO CLEAR DIFFERENCE: if P fails, the default stays 1.5, whatever the other criteria say, because a change alters every seeded result of heteroskedastic models and 13 languages. A lower RMSE alone changes
# nothing: it is reported with its price. So do records that are incomplete or not finite: no verdict before they are explained.
#
# What was known when the rule was written: on the data of the earlier studies 1 has an RMSE of 0.987 (0.006) of that at 1.5 on 42 real data sets (../variance_prior_sd), and a CRPS of 0.998 (0.004) on 40
# (../hetero_noise_collapse). The spread of the latter, 0.025 between data sets, gives with the 65 data sets here an SE of 0.0031: a CRPS lower by 0.6% is clear, and one of 0.9% is found with a probability of 80%
# (RMSE: 0.039, 0.005; 1.0% and 1.4%). If the true gain in CRPS is the 0.2% seen there, P will most likely fail: then 1 and 1.5 predict equally well for practical purposes.
#
# Reported besides: the constant variance; "again", 1.5 with another seed, which shows what chance does to every criterion; the SE over real data if the data sets of one field (kind of sources.csv) are not independent.
# Usage: Rscript analyze.R <directory with the .rds files, searched with its subfolders> <data directory of fetch.R> [share of the replicates, 1]
args <- commandArgs(trailingOnly = TRUE); share <- if (length(args) > 2) as.numeric(args[3]) else 1
files <- list.files(args[1], "-rep[0-9]+[.]rds$", full.names = TRUE, recursive = TRUE)
if (!length(files)) stop("there are no records")
if (anyDuplicated(basename(files))) stop("there are several records of the same problem and replicate: the shards did more than their part")
r <- do.call(rbind, lapply(files, readRDS)); fetched <- read.csv(file.path(args[2], "fetched.csv"))
planned <- c(setNames(rep(ceiling(share * 60), 24), NULL), ceiling(share * ifelse(fetched$rows < 1000, 100, 40)))
count <- table(unique(r[c("id", "rep")])$id); real_count <- count[paste0("real-", fetched$name)]; sim_count <- count[startsWith(names(count), "sim-")]
complete <- length(sim_count) == 24 && all(sim_count == planned[1]) && !anyNA(real_count) && all(real_count == planned[-(1:24)]) && length(files) == sum(planned) && all(table(paste(r$id, r$rep)) == 8)
measures <- c("rmse", "crps", "ln", "ln_trimmed", "cover", "low", "mid", "high")
bad <- r$nonfinite > 0 | r$rmse <= 0 | r$crps <= 0 | !is.finite(rowSums(r[c("rmse", "crps", "ln", "ln_trimmed", "cover")]))
cat(sprintf("%d problems (%d simulations, %d data sets, %d of them tied), %d replicates or splits of %d planned, %d fits; complete: %s; fits with a value that is not finite: %d; engine: %s\n\n", length(count), length(sim_count), length(real_count),
  sum(fetched$tied), length(files), sum(planned), nrow(r), complete, sum(bad), paste(unique(substr(r$sha, 1, 8)), collapse = ", ")))
if (any(bad)) print(aggregate(list(fits = bad[bad]), r[bad, c("id", "value", "num_trees")], sum))

r$key <- paste(r$id, r$rep)
info <- unique(r[c("id", "group", "domain", "n", "p", "rows")]); info <- info[order(match(info$group, c("real", "tied", "constant", "varying", "jump", "both")), info$domain, info$id), ]
info$J <- as.integer(count[info$id]); info$o <- ifelse(is.na(info$rows), 0, 1 / 3 * pmin(1, round(info$n / 0.75) / info$rows))
pick <- function(value, trees) { a <- r[r$value == value & r$num_trees == trees, ]; a[order(a$key), ] }
se <- function(x) sd(x) / sqrt(length(x))
compare <- function(value, trees, against = "1.5") {  # one line per problem, with the SE of the problem (names ending in _se)
  a <- pick(value, trees); b <- pick(against, trees); stopifnot(identical(a$key, b$key))
  d <- data.frame(crps = log(a$crps / b$crps), rmse = log(a$rmse / b$rmse), ln = a$ln_trimmed - b$ln_trimmed, ln_mean = a$ln - b$ln, cover = a$cover - b$cover, high = a$high - b$high, width = log(a$width / b$width),
    cover_f = a$cover_f - b$cover_f, rmse_f = log(a$rmse_f / b$rmse_f), rmse_ln_s = log(a$rmse_ln_s / b$rmse_ln_s))
  at <- function(x, f) as.numeric(tapply(x, a$id, f)[info$id]); m <- info
  for (k in names(d)) { m[[k]] <- at(d[[k]], mean); m[[paste0(k, "_se")]] <- at(d[[k]], sd) * sqrt(1 / m$J + m$o) }
  below <- function(x) pmax(95 - at(x, mean), 0); m$less <- below(a$high) - below(b$high)
  m
}
ratio <- function(x) if (length(x) < 2) "" else sprintf("%.4f (%.4f)", exp(mean(x)), exp(mean(x)) * se(x))
points <- function(x, digits = 2) if (length(x) < 2 || anyNA(x)) "" else sprintf("%.*f (%.*f)", digits, mean(x), digits, se(x))
is_in <- list("real data" = "real", "tied data" = "tied", "all simulations" = c("constant", "varying", "jump", "both"), "constant noise" = "constant", "varying noise" = "varying", "jumps" = "jump", "jumps and varying noise" = "both")

cat("## Against 1.5\n\nRatios of the CRPS and RMSE, differences of the log density (x 100) and of the coverage of 95% prediction intervals in points; SE over problems in parentheses.\n")
for (trees in c(50, 200)) {
  cat("\n### ", trees, " mean trees\n\n| variance | problems | number | CRPS | RMSE | CRPS lower in | RMSE lower in | log density, trimmed | log density, mean / median of the problems | coverage | coverage, noisiest third | width | RMSE of f | coverage of f | RMSE of log s(x) |\n|", strrep("---|", 15), "\n", sep = "")
  for (value in c("1", "constant", "again")) { m <- compare(value, trees); for (g in names(is_in)) { k <- m[m$group %in% is_in[[g]], ]
    cat("|", c("1" = "1", constant = "constant variance", again = "1.5, another seed")[value], "|", g, "|", nrow(k), "|", ratio(k$crps), "|", ratio(k$rmse), "|", sum(k$crps < 0), "|", sum(k$rmse < 0), "|", points(k$ln), "|", sprintf("%.1f / %.2f", mean(k$ln_mean), median(k$ln_mean)), "|",
      points(k$cover), "|", points(k$high[!is.na(k$high)]), "|", ratio(k$width), "|", if (anyNA(k$rmse_f)) " | | " else paste(ratio(k$rmse_f), points(k$cover_f), ratio(k$rmse_ln_s), sep = " | "), "|\n") } }
}
cat("\n## Levels: coverage of 95% prediction intervals of y, all rows and by thirds of the noise\n\n| mean trees | problems | variance | all | low | middle | high | coverage of f |\n|", strrep("---|", 8), "\n", sep = "")
for (trees in c(50, 200)) for (g in names(is_in)) for (value in c("constant", "1", "1.5")) {
  a <- pick(value, trees); a <- a[a$group %in% is_in[[g]], ]; one <- function(k) { x <- tapply(a[[k]], a$id, mean); x <- x[!is.na(x)]; if (length(x)) sprintf("%.1f", mean(x)) else "" }
  cat("|", trees, "|", g, "|", value, "|", paste(vapply(c("cover", "low", "mid", "high", "cover_f"), one, ""), collapse = " | "), "|\n")
}

cat("\n## The rule\n\n")
clustered <- function(x, by) { e <- x - mean(x); g <- tapply(e, by, sum); sqrt(length(g) / (length(g) - 1) * sum(g^2)) / length(x) }
judge <- function(value) {
  m <- compare(value, 50); l <- compare(value, 200); real <- m[m$group == "real", ]; real_l <- l[l$group == "real", ]; sim <- m[m$domain == "sim", ]; noisy <- sim[sim$group %in% c("varying", "both"), ]; main <- m[m$group != "tied", ]
  A <- function(k) mean(k$rmse) + 2 * se(k$rmse) <= log(1.005); B <- function(k) mean(k$ln) - 2 * se(k$ln) >= -1
  clear <- function(k, x, limit) k[[x]] > limit & k[[x]] - 2 * k[[paste0(x, "_se")]] > 0
  short <- main[!is.na(main$less), ]; short_clear <- short$less > 3 & short$high + 2 * short$high_se < 0
  worse <- function(x) clear(main, x, log(1.03)); names_of <- function(k, x, which) if (any(which)) paste(sprintf("%s %.3f (%.3f)", k$id[which], exp(k[[x]][which]), exp(k[[x]][which]) * k[[paste0(x, "_se")]][which]), collapse = ", ") else "none"
  holds <- c(P = mean(real$crps) + 2 * se(real$crps) < 0, A = A(real), B = B(real), C = mean(real$less) <= 1 && mean(noisy$less) <= 1 && !any(short_clear), D = mean(sim$crps) <= log(1.005) && mean(noisy$crps) <= log(1.01),
    E = !any(worse("crps")) && !any(worse("rmse")), F = mean(real_l$crps) <= 0 && A(real_l) && B(real_l))
  said <- function(k) if (holds[[k]]) "holds" else "FAILS"
  cat(sprintf("%s against 1.5\n- P %s: CRPS on the %d real data sets %s; SE if the fields are not independent %.4f; without each one in turn %.4f to %.4f; median %.4f\n", value, said("P"), nrow(real), ratio(real$crps), clustered(real$crps, real$domain),
    exp(min((sum(real$crps) - real$crps) / (nrow(real) - 1))), exp(max((sum(real$crps) - real$crps) / (nrow(real) - 1))), exp(median(real$crps))))
  cat(sprintf("- A %s: RMSE %s; SE if the fields are not independent %.4f; median %.4f\n- B %s: trimmed log density %s\n", said("A"), ratio(real$rmse), clustered(real$rmse, real$domain), exp(median(real$rmse)), said("B"), points(real$ln)))
  cat(sprintf("- C %s: farther below 95%% in the noisiest third, real %s, simulations with varying noise %s; clearly by more than 3 points: %s; the worst: %s %.2f\n", said("C"), points(real$less), points(noisy$less),
    if (any(short_clear)) paste(short$id[short_clear], collapse = ", ") else "none", short$id[which.max(short$less)], max(short$less)))
  cat(sprintf("- D %s: CRPS on the simulations %s, where the noise varies %s\n", said("D"), ratio(sim$crps), ratio(noisy$crps)))
  for (x in c("crps", "rmse")) cat(sprintf("- E %s, %s: clearly higher by more than 3%%: %s; higher by more than 3%%, not clear: %s; the worst: %s\n", said("E"), toupper(x), names_of(main, x, worse(x)), names_of(main, x, main[[x]] > log(1.03) & !worse(x)),
    names_of(main, x, main[[x]] == max(main[[x]]))))
  cat(sprintf("- F %s: 200 trees, CRPS %s, RMSE %s, trimmed log density %s\n\n", said("F"), ratio(real_l$crps), ratio(real_l$rmse), points(real_l$ln)))
  holds
}
holds <- judge("1")
if (!complete || any(bad)) cat("NO VERDICT YET: the records are incomplete or not finite\n") else
  cat("VERDICT:", if (all(holds)) "1 is recommended as the default" else paste0("1.5 stays (failed: ", paste(names(holds)[!holds], collapse = ", "), ")"), "\n")
cat("\nThe same criteria for a mere change of the seed, to see what chance does (no part of the verdict):\n\n"); invisible(judge("again"))

cat("## Every problem: 1 against 1.5 (SE of the problem in parentheses)\n\n| group | field | problem | training rows | p | splits | CRPS, 50 trees | RMSE, 50 trees | trimmed log density | noisiest third, points | CRPS, 200 trees | RMSE, 200 trees | constant variance: CRPS | RMSE |\n|", strrep("---|", 14), "\n", sep = "")
m <- compare("1", 50); l <- compare("1", 200); k <- compare("constant", 50)
for (i in seq_len(nrow(m))) cat("|", paste(m$group[i], m$domain[i], m$id[i], m$n[i], m$p[i], m$J[i], sep = " | "), "|", sprintf("%.3f (%.3f) | %.3f (%.3f) | %.2f (%.2f) | %s | %.3f (%.3f) | %.3f (%.3f) | %.3f | %.3f |\n", exp(m$crps[i]), exp(m$crps[i]) * m$crps_se[i], exp(m$rmse[i]),
  exp(m$rmse[i]) * m$rmse_se[i], m$ln[i], m$ln_se[i], if (is.na(m$high[i])) "" else sprintf("%.2f (%.2f)", m$high[i], m$high_se[i]), exp(l$crps[i]), exp(l$crps[i]) * l$crps_se[i], exp(l$rmse[i]), exp(l$rmse[i]) * l$rmse_se[i], exp(k$crps[i]), exp(k$rmse[i])))
cat(sprintf("\nseconds of a fit, one thread, mean: %s\n", paste(sprintf("%s, %d trees: %.1f", c("constant", "1", "1.5"), rep(c(50, 200), each = 3), mapply(function(v, t) mean(pick(v, t)$secs), c("constant", "1", "1.5"), rep(c(50, 200), each = 3))), collapse = "; ")))
