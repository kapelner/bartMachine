#!/usr/bin/env Rscript
# One unit = one data set and replicate, one csv. Usage: study.R <out dir> <repository root> <data dir> <part: screen|choose|judge, or names, comma-separated> <first replicate> <last replicate> [arms, comma-separated]
source(file.path(commandArgs(trailingOnly = TRUE)[2], "calibration", "warm_start_default", "setup.R"))
names_ <- if (args[4] %in% SPLIT$part) SPLIT$data[SPLIT$part == args[4]] else strsplit(args[4], ",")[[1]]
arms <- if (length(args) > 6) strsplit(args[7], ",")[[1]] else names(ARMS_W)
units <- list(); for (r in as.integer(args[5]):as.integer(args[6])) for (n in names_) units[[length(units) + 1]] <- list(id = paste(n, r, sep = "__"), name = n, rep = r)
run_units(units, function(u) unit_w(u, arms), args[1])
