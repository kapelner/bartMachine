#!/usr/bin/env Rscript
# One file from a directory of study.R's results: Rscript collect.R <directory> <file.csv>
args <- commandArgs(trailingOnly = TRUE)
d <- do.call(rbind, lapply(sort(list.files(args[1], "\\.csv$", full.names = TRUE)), read.csv))
d$value <- signif(d$value, 5)
write.csv(d[!is.na(d$value), ], args[2], row.names = FALSE, quote = FALSE)
