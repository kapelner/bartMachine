# The National Supported Work data: the arms beside the experimental estimate. An illustration, no evidence for a rule: one data set.
# Usage: Rscript nsw.R <data dir> [seeds = 3] [response, 1 or 2; default both] >> nsw.txt. Holds as many threads as the slot gives.
suppressPackageStartupMessages(library(bartMachine)); a <- commandArgs(TRUE); seeds <- seq_len(if (length(a) > 1) as.integer(a[2]) else 3L)
load_frame <- function(f) { e <- new.env(); as.data.frame(e[[load(file.path(a[1], "causaldata/causaldata/data", f), e)[1]]]) }
nsw <- load_frame("nsw_mixtape.rda"); cps <- load_frame("cps_mixtape.rda"); treated <- nsw[nsw$treat == 1, ]
near <- cps[cps$re74 < 5000 & cps$re75 < 5000 & cps$age <= 55, ]   # controls whose earlier earnings are in the range of most of the treated
data <- list("experiment" = nsw, "treated and all CPS controls" = rbind(treated, cps), "treated and CPS controls with low earlier earnings" = rbind(treated, near))
x <- c("age", "educ", "black", "hisp", "marr", "nodegree", "re74", "re75"); u <- 1 / (length(x) + 2)
arms <- list(sparse = list(sparse = TRUE), uniform = list(sparse = FALSE),
  exempt_u_ps = list(sparse = TRUE, .fixed_split_shares = c(treatment = u, propensity_score = u)))
responses <- list("earnings in 1978, dollars" = function(d) d$re78, "any earnings in 1978" = function(d) d$re78 > 0)
if (length(a) > 2) responses <- responses[as.integer(a[3])]
for (r in names(responses)) { cat("\n==", r, "\n")
  y <- as.numeric(responses[[r]](nsw)); z <- nsw$treat == 1; se <- sqrt(var(y[z]) / sum(z) + var(y[!z]) / sum(!z)); digits <- if (max(y) > 1) 0 else 3
  cat("experiment, difference of means:", round(mean(y[z]) - mean(y[!z]), digits), " standard error", round(se, digits), "\n")
  for (n in names(data)) { d <- data[[n]]; for (arm in names(arms)) {
    fits <- lapply(seeds, function(s) do.call(bart_machine_causal, c(list(d[x], d$treat, responses[[r]](d), num_chains = 4, seed = s), arms[[arm]])))
    att <- do.call(rbind, lapply(fits, function(f) f$estimates[f$estimates$estimand == "ATT", c("estimate", "lower", "upper")])); m <- colMeans(att)
    cat(sprintf("%-52s n = %5d  %-12s ATT %8.*f  95%% interval %8.*f to %8.*f  (sd over seeds %.*f)\n", n, nrow(d), arm, digits, m[1], digits, m[2], digits, m[3], digits, sd(att$estimate)))
  } } }
