# Loads the reference model with the installed bartMachine and compares its 60 predictions with predictions.csv exactly
ref <- commandArgs(trailingOnly = TRUE)[1]
suppressPackageStartupMessages(library(bartMachine))
X <- read.csv(file.path(ref, "data.csv"), stringsAsFactors = TRUE, na.strings = "")[, c("x1", "x2", "group")]
want <- read.csv(file.path(ref, "predictions.csv"))$mean
got <- predict(bart_machine_load(file.path(ref, "model.bart")), X)
cat("R", find.package("bartMachine"), as.character(packageVersion("bartMachine")), "equal:", identical(got, want), length(got), "\n")
quit(status = if (identical(got, want)) 0 else 1)
