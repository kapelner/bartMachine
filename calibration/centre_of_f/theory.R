# Where can the centre matter? Rscript theory.R: for every data set of the repository, the distance of mean(y) from the midrange in prior sds of f at k = 2, 3, 5
options(width = 250)
LIB <- .libPaths()[1]; source("calibration/centre_of_f/lib.R"); source("calibration/centre_of_f/data.R")
row <- function(name, y) data.frame(data = name, n = length(y), skewness = skewness(y), range_sd = diff(range(y)) / sd(y), k2 = distance(y, 2), k3 = distance(y, 3), k5 = distance(y, 5),
  max_from_mid = 2, max_from_mean = (max(y) - mean(y)) / (diff(range(y)) / 4))
t1 <- do.call(rbind, lapply(repo_names(), function(n) row(n, as.numeric(study$read_regression(n)$y))))
t2 <- do.call(rbind, lapply(names(sims), function(s) { l <- lapply(1:50, function(r) row(paste0("sim ", s, " n=250"), { d <- simulate(s, 250, r); d$y[d$train] })); r <- l[[1]]; r[-1] <- colMeans(do.call(rbind, l)[-1]); r }))
print(format(rbind(t1[order(-abs(t1$k2)), ], t2), digits = 3), row.names = FALSE)
