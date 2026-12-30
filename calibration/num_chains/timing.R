#!/usr/bin/env Rscript
# Wall-clock time of a fit by chains and cores (median of 5, order mixed), size in memory and of the saved file. Usage: timing.R <out dir> <repository root> <data dir>
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))); source(file.path(here, "setup.R")); dir.create(args[1], recursive = TRUE, showWarnings = FALSE)
rows <- list(); jobs <- expand.grid(rep = 1:5, cores = c(1L, 4L, 8L), arm = c("c1", "c2", "c4", "c8", "c16", "L1", "d8"), data = c("friedman200", "friedman1000", "friedman5000", "binfriedman1000"), stringsAsFactors = FALSE)
set.seed(1); jobs <- jobs[order(jobs$rep, runif(nrow(jobs))), ]; D <- lapply(setNames(nm = unique(jobs$data)), get_data, r = 1L)
for (j in seq_len(nrow(jobs))) { b <- jobs[j, ]; d <- D[[b$data]]; set_bart_machine_num_cores(b$cores, verbose = FALSE); a <- arms_for(draws_of(d$type))[[b$arm]]; t <- system.time(m <- fit_model(d, a, j)); tp <- system.time(predict(m, d$Xt, verbose = FALSE))[["elapsed"]]
  f <- tempfile(tmpdir = args[1]); size <- c(NA, NA); if (b$rep == 1 && b$cores == 1) { bart_machine_save(m, f); size <- c(as.numeric(object.size(m)), file.size(f)) / 1e6; unlink(f) }
  rows[[j]] <- cbind(b, elapsed = t[["elapsed"]], cpu = t[["user.self"]] + t[["sys.self"]], predict = tp, model_MB = size[1], file_MB = size[2]) }
write.csv(do.call(rbind, rows), file.path(args[1], "timing.csv"), row.names = FALSE)
