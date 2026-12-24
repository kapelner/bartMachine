#!/usr/bin/env Rscript
# The light model components (study_driver.R): paired with today's default at burn-in 250 on the same replicate. Usage: analyze_driver.R <driver dir> <results csv>
args <- commandArgs(trailingOnly = TRUE)
d <- do.call(rbind, lapply(list.files(args[1], "[.]csv$", full.names = TRUE), function(f) { p <- strsplit(sub("[.]csv$", "", basename(f)), "__")[[1]]
  x <- read.csv(f); cbind(x[c("component", "setting", "n", "rep", "metric", "value")], arm = p[2], burn_in = as.integer(p[3])) }))
d <- d[grepl("^(rmse|cov|mae|time)", d$metric) & !grepl("_plain$", d$metric), ]
ref <- d[d$arm == "base" & d$burn_in == 250, c("component", "setting", "n", "rep", "metric", "value")]; names(ref)[6] <- "ref"
d <- merge(d, ref); r <- !grepl("^cov", d$metric); d$l <- ifelse(r, log(d$value / d$ref), d$value - d$ref)
a <- aggregate(cbind(value, l) ~ component + setting + n + metric + arm + burn_in, d, mean)
s <- aggregate(l ~ component + setting + n + metric + arm + burn_in, d, function(v) c(sd(v) / sqrt(length(v)), length(v)))
r <- !grepl("^cov", a$metric); a$ratio_or_diff <- ifelse(r, exp(a$l), a$l); a$se <- s$l[, 1] * ifelse(r, a$ratio_or_diff, 1); a$reps <- s$l[, 2]; a$l <- NULL
for (i in c("value", "ratio_or_diff", "se")) a[[i]] <- signif(a[[i]], 4)
a <- a[order(a$component, a$setting, a$metric, a$arm, a$burn_in), ]; write.csv(a, args[2], row.names = FALSE); options(width = 170)
print(a[!(a$arm == "base" & a$burn_in == 250 & !grepl("^cov", a$metric)) & !grepl("^time", a$metric), ], row.names = FALSE)
