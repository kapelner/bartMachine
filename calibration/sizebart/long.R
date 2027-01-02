#!/usr/bin/env Rscript
# Exploratory, decided after the results of study.R (so not part of RULE-4.md, and it cannot change that verdict): is the loss of the prototype on the real data
# its slow mixing, or the model? Chains of 15,000 iterations (5,000 burn-in), 4 each, started with 34 and with 200 trees, beside 50 and 200 fixed trees of the same
# length: if both starts end at the same M and still lose, it is the model. The 5 losers of the rule, 2 further real data sets and 1 simulated, 6 replicates.
# Usage: long.R <out dir> <repository root> <data dir> <shard> <shards>
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))); source(file.path(here, "setup.R"))
names_ <- c(paste0("ctr23_", c(361236, 361247, 361264, 361268, 361617, 361252, 361253)), "friedman1000")
units <- list(); for (r in 13:18) for (n in names_) units[[length(units) + 1]] <- list(id = paste(n, r, sep = "__"), name = n, rep = r)
units <- units[seq_along(units) %% as.integer(args[5]) == as.integer(args[4]) %% as.integer(args[5])]
unit <- function(u) { d <- get_data(u$name, u$rep); base <- 800000L * match(u$name, names_) + 50L * u$rep
  do.call(rbind, lapply(1:4, function(s) { first <- c(0, 0, 34, 200)[s]; trace <- tempfile(); Sys.unsetenv(c("SIZEBART", "SIZEBART_TRACE"))
    if (first) Sys.setenv(SIZEBART = sprintf("1,5,%d,1,10,10,1", first), SIZEBART_TRACE = trace)
    t0 <- proc.time(); m <- fit(d$X, d$y, c(50, 200, 200, 200)[s], base + s, burn = 5000L, thin = 40L); v <- c(cpu = cpu(t0)); Sys.unsetenv(c("SIZEBART", "SIZEBART_TRACE")); v <- c(v, metrics(m, d), sigsq = mean(m$fit$kept_sigsqs))
    if (first) { x <- as.matrix(read.csv(trace, header = FALSE)); stopifnot(nrow(x) == CHAINS, ncol(x) == 12 + 5000 + 10000); M <- x[, -(1:5012)]
      v <- c(v, M_first_half = mean(M[, 1:5000]), M_second_half = mean(M[, 5001:10000]), M_chain_sd = sd(rowMeans(M))) }
    data.frame(data = u$name, rep = u$rep, arm = c("t50", "t200", "from34", "from200")[s], metric = names(v), value = unname(v)) })) }
run_units(units, unit, args[1])
