#!/usr/bin/env Rscript
# Every arm on every replicate (simulated) or random 80/20 split (real). One unit = one data set and replicate, one csv. Usage: study.R <out dir> <repository root> <data dir> <group: sim|real|kinds> <first replicate> <last replicate> [names, comma-separated]
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))); source(file.path(here, "setup.R"))
names_ <- if (length(args) > 6) strsplit(args[7], ",")[[1]] else switch(args[4], sim = names(SIMS), real = real_names(), kinds = c("hetero1000", "het_ctr23_361234", "het_ctr23_361249", "het_ctr23_361255", "multi_glass", "multi_iris", "multi_waveform"))
units <- list(); for (r in as.integer(args[5]):as.integer(args[6])) for (n in names_) units[[length(units) + 1]] <- list(id = paste(n, r, sep = "__"), name = n, rep = r)
unit <- function(u) {
  d <- get_data(u$name, u$rep); A <- arms_for(draws_of(d$type)); if (args[4] == "kinds") A <- A[c("c1", "c2", "c4", "c8", "L1", "L4")]
  base <- 1000L * (sum(utf8ToInt(u$name) * seq_len(nchar(u$name))) %% 100000L) + 50L * u$rep
  do.call(rbind, lapply(names(A), function(a) { t0 <- proc.time(); m <- fit_model(d, A[[a]], base + match(a, names(A))); t1 <- proc.time() - t0; v <- metrics(m, d)      # a seed of its own for every arm
    data.frame(data = u$name, type = d$type, rep = u$rep, n = nrow(d$X), p = ncol(d$X), n_test = nrow(d$Xt), arm = a, chains = A[[a]][1], work = A[[a]][1] * sum(A[[a]][2:3]), cpu = t1[["user.self"]] + t1[["sys.self"]], metric = names(v), value = unname(v)) }))
}
run_units(units, unit, args[1])
