#!/usr/bin/env Rscript
# Tables of the confirmation and the decision rule of the README. Everything is compared with today's default at burn-in 250 on the same data.
# Usage: analyze_confirm.R <confirm dir> <results dir>
# Units of analysis: a cell is a simulation x n x setting or a data set; its value is the mean log ratio over replicates or folds. A family's estimate is
# the mean over its cells. Simulations: SE from the replicates (the cells are fixed). Real data: SE between sources, the cells of one source (r_boston_*,
# the four letters, ...) averaged first, since folds of one data set are not independent and data sets are what one generalizes over.
args <- commandArgs(trailingOnly = TRUE)
options(width = 220)
files <- list.files(args[1], "[.]csv$", full.names = TRUE, recursive = TRUE)
d <- do.call(rbind, lapply(files, read.csv))
source_of <- function(s) { s <- sub("_(MCAR|MAR|MNAR_self|MNAR_y)$", "", s); sub("^c_letter_.*", "c_letter", s) }
sim <- startsWith(d$component, "sim-")
d$class <- grepl("^classification|^c_|^pmlb", d$setting)
mis <- d$component %in% c("sim-hetero", "sim-heavytail")
d$family <- ifelse(sim, ifelse(d$class, ifelse(d$setting == "classification", "sim class balanced", "sim class 7%"), ifelse(mis, "sim regr misspecified", "sim regr")),
  ifelse(d$component == "bench-highdim", "simulated high-p files", ifelse(d$class, "real class", "real regr")))
d$cell <- ifelse(sim, paste(d$component, d$setting, d$n), d$setting)
d$src <- ifelse(sim, d$cell, source_of(d$setting))
ref <- d[d$arm == "base" & d$burn_in == 250, c("cell", "rep", "metric", "value")]; names(ref)[4] <- "ref"
d <- merge(d, ref)
is_ratio <- !d$metric %in% c("cov_pi", "cov_ci", "ece", "sigsq_chain_sd")
d <- d[!is_ratio | (d$value > 0 & d$ref > 0), ]; is_ratio <- !d$metric %in% c("cov_pi", "cov_ci", "ece", "sigsq_chain_sd")
d$cmp <- d$value - d$ref; d$cmp[is_ratio] <- log(d$value[is_ratio] / d$ref[is_ratio])
g <- c("family", "component", "src", "cell", "arm", "burn_in", "metric")
cell <- aggregate(cbind(value, cmp) ~ ., d[, c(g, "value", "cmp")], mean)
x <- aggregate(cmp ~ ., d[, c(g, "cmp")], function(v) c(sd(v) / sqrt(length(v)), length(v))); cell$se <- x$cmp[, 1]; cell$reps <- x$cmp[, 2]
o <- cell; o$ratio_or_diff <- ifelse(o$metric %in% c("cov_pi", "cov_ci", "ece", "sigsq_chain_sd"), o$cmp, exp(o$cmp)); o$cmp <- NULL
for (v in c("value", "se", "ratio_or_diff")) o[[v]] <- signif(o[[v]], 5)
o$src <- NULL; o <- o[!grepl("_const$|^width|^mae|^ece|^sigsq_chain", o$metric) & !(o$arm == "base" & o$burn_in == 250 & o$metric == "secs"), ]
write.csv(o[order(o$family, o$cell, o$metric, o$arm, o$burn_in), ], file.path(args[2], "confirm_cells.csv"), row.names = FALSE)

# real classification: the paired difference in score as a share of the constant prediction's score (README, "Decision rule")
rel <- list()
for (m in c("brier", "log_loss")) {
  a <- d[d$family == "real class" & d$metric == m, c("cell", "rep", "arm", "burn_in", "src", "component", "family", "value", "ref")]
  k <- d[d$family == "real class" & d$metric == paste0(m, "_const") & d$arm == "base" & d$burn_in == 250, c("cell", "value")]
  if (!nrow(a)) next
  k <- aggregate(value ~ cell, k, mean); names(k)[2] <- "const"
  a <- merge(a, k); a$cmp <- (a$value - a$ref) / a$const; a$value <- a$value / a$const; a$metric <- paste0(m, "_share")
  z <- aggregate(cbind(value, cmp) ~ ., a[, c(g, "value", "cmp")], mean); z$se <- NA; z$reps <- NA
  rel[[m]] <- z[names(cell)]
}
cell <- do.call(rbind, c(list(cell), rel))
DIFFERENCES <- c("cov_pi", "cov_ci", "ece", "brier_share", "log_loss_share")

pool <- function(z) {
  if (startsWith(z$family[1], "sim ")) return(c(est = mean(z$cmp), se = sqrt(sum(z$se^2)) / nrow(z), value = mean(z$value), k = nrow(z)))
  s <- aggregate(cbind(cmp, value) ~ src, z, mean)
  c(est = mean(s$cmp), se = sd(s$cmp) / sqrt(nrow(s)), value = mean(s$value), k = nrow(s))
}
mets <- c("rmse_f", "rmse_y", "iscore_pi", "cov_pi", "cov_ci", "width_pi", "sigsq", "rmse_p", "brier", "log_loss", "brier_share", "log_loss_share", "ece", "secs")
tab <- list()
for (f in unique(cell$family)) for (m in mets) for (a in unique(cell$arm)) for (b in unique(cell$burn_in)) {
  z <- cell[cell$family == f & cell$metric == m & cell$arm == a & cell$burn_in == b, ]
  if (!nrow(z) || (f != "sim regr" && f != "sim regr misspecified" && m == "rmse_f")) next
  p <- pool(z); r <- !m %in% DIFFERENCES
  tab[[length(tab) + 1]] <- data.frame(family = f, metric = m, arm = a, burn_in = b, estimate = if (r) exp(p[["est"]]) else p[["est"]],
    se = p[["se"]] * (if (r) exp(p[["est"]]) else 1), upper95 = if (r) exp(p[["est"]] + 1.96 * p[["se"]]) else p[["est"]] + 1.96 * p[["se"]], mean_value = p[["value"]], cells = p[["k"]],
    worst = if (r) exp(max(z$cmp)) else if (endsWith(m, "_share")) max(z$cmp) else min(z$value), worst_cell = z$cell[if (r || endsWith(m, "_share")) which.max(z$cmp) else which.min(z$value)])
}
tab <- do.call(rbind, tab); tab <- tab[order(tab$family, match(tab$metric, mets), tab$arm, tab$burn_in), ]
out <- tab; for (v in c("estimate", "se", "upper95", "mean_value", "worst")) out[[v]] <- signif(out[[v]], 4)
write.csv(out, file.path(args[2], "confirm_families.csv"), row.names = FALSE)
print(out, row.names = FALSE)

# the decision rule
cat("\nDecision rule, per candidate, family and burn-in\n")
main <- list("sim regr" = "rmse_f", "real regr" = "rmse_y", "sim class balanced" = c("brier", "log_loss"), "sim class 7%" = c("brier", "log_loss"), "real class" = c("brier_share", "log_loss_share"))
for (a in setdiff(unique(tab$arm), "base")) for (f in names(main)) for (b in unique(tab$burn_in)) {
  t <- tab[tab$arm == a & tab$family == f & tab$burn_in == b, ]
  if (!nrow(t)) next
  e <- t[t$metric %in% main[[f]], ]; ok <- all(e$upper95 <= if (f == "real class") 0.01 else 1.02)
  msg <- paste(sprintf("%s %.3f (upper %.3f)", e$metric, e$estimate, e$upper95), collapse = ", ")
  if (f == "sim regr") { cv <- t[t$metric == "cov_pi", ]; ok <- ok && cv$mean_value >= 0.94 && cv$mean_value <= 0.97 && cv$worst >= 0.93; msg <- sprintf("%s, coverage %.3f, lowest %.3f", msg, cv$mean_value, cv$worst) }
  cat(sprintf("%-10s %-20s burn-in %-6d %-4s %s\n", a, f, b, if (is.na(ok)) "?" else if (ok) "pass" else "FAIL", msg))
}
