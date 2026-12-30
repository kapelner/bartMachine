#!/usr/bin/env Rscript
# The three priors of compare.R on real data with groups, by 10-fold cross-validation (folds within the groups as far as chance has it; the same folds for every prior).
# All from R packages under the GPL: MASS::nlschools (133 classes), nlme::MathAchieve (160 schools), plm::Wages (595 persons), lme4::sleepstudy (18 subjects),
# geepack::ohio (537 children, two classes), ordinal::soup (185 respondents, 6 ordered levels). Usage: Rscript real_data.R OUT.csv DATA REPEATS
suppressPackageStartupMessages(library(bartMachine))
args <- commandArgs(trailingOnly = TRUE); out <- args[1]; name <- args[2]; repeats <- as.integer(args[3])
WORKERS <- as.integer(Sys.getenv("BARTMACHINE_THREADS", "4")); set_bart_machine_num_cores(1)
get <- function(what, package) { e <- new.env(); data(list = what, package = package, envir = e); as.data.frame(e[[what]]) }
d <- switch(name,
  nlschools = { d <- get("nlschools", "MASS"); list(X = d[, c("IQ", "GS", "SES", "COMB", "class")], y = as.numeric(d$lang), g = "class") },
  MathAchieve = { d <- get("MathAchieve", "nlme"); d$School <- factor(as.character(d$School)); list(X = d[, c("Minority", "Sex", "SES", "MEANSES", "School")], y = as.numeric(d$MathAch), g = "School") },
  Wages = { d <- get("Wages", "plm"); d$id <- factor(rep(seq_len(595), each = 7)); list(X = d[, setdiff(names(d), "lwage")], y = as.numeric(d$lwage), g = "id") },
  sleepstudy = { d <- get("sleepstudy", "lme4"); list(X = d[, c("Days", "Subject")], y = as.numeric(d$Reaction), g = "Subject") },
  ohio = { d <- get("ohio", "geepack"); d$id <- factor(d$id); list(X = d[, c("age", "smoke", "id")], y = factor(ifelse(d$resp == 1, "yes", "no"), levels = c("yes", "no")), g = "id") },
  soup = { d <- get("soup", "ordinal"); list(X = d[, setdiff(names(d), c("SURENESS", "PROD"))], y = d$SURENESS, g = "RESP") })
X <- d$X; rownames(X) <- NULL; y <- d$y; n <- length(y)
change <- NULL; original <- bartMachine:::additions_for_engine
assignInNamespace("additions_for_engine", function(...) c(original(...), change), "bartMachine")
one <- function(i) {
  k <- (i - 1) %% 10 + 1; r <- (i - 1) %/% 10 + 1; set.seed(r); te <- which(sample(rep(1 : 10, length.out = n)) == k); tr <- setdiff(seq_len(n), te)
  do.call(rbind, lapply(c("package", "small", "half-cauchy"), function(prior) {
    change <<- NULL; options(bartMachine.experimental_group_prior = if (prior == "half-cauchy") "half-cauchy-plain")
    fit <- function() bartMachine(X[tr, ], y[tr], num_trees = 200, num_samples = 1000, num_chains = 4, seed = i, verbose = FALSE, random_intercepts = d$g)
    if (prior == "small") {
      s0 <- 1
      if (is.numeric(y)) s0 <- bartMachine(X[tr, setdiff(names(X), d$g), drop = FALSE], y[tr], num_trees = 1, num_burn_in = 1, num_samples = 4, num_chains = 1, verbose = FALSE)$sig_sq_est / diff(range(y[tr]))^2
      change <<- list(group_var_shape = 0.5, group_var_rate = 0.05 * s0)
    }
    m <- fit()
    row <- data.frame(data = name, r, k, prior, rmse = NA, pi_coverage = NA, pi_width = NA, log_loss = NA, brier = NA)
    if (is.numeric(y)) { p <- predict(m, X[te, ]); q <- calc_prediction_intervals(m, X[te, ])
      row$rmse <- sqrt(mean((p - y[te])^2)); row$pi_coverage <- mean(q[, 1] <= y[te] & y[te] <= q[, 2]); row$pi_width <- mean(q[, 2] - q[, 1])
    } else { p <- predict(m, X[te, ], type = "prob"); if (!is.matrix(p)) p <- cbind(p, 1 - p); z <- outer(as.integer(y[te]), seq_along(levels(y)), "==")
      row$log_loss <- -mean(log(p[z])); row$brier <- mean(rowSums((p - z)^2)) }
    row
  }))
}
rows <- parallel::mclapply(seq_len(10 * repeats), one, mc.cores = WORKERS, mc.preschedule = FALSE)
bad <- vapply(rows, inherits, NA, "try-error"); if (any(bad)) stop(rows[[which(bad)[1]]])
write.table(do.call(rbind, rows), out, append = file.exists(out), sep = ",", row.names = FALSE, col.names = !file.exists(out)); cat("done", name, "\n")
