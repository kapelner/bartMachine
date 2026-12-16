# Summary of accuracy_check.R: before vs after, paired by fold. Run from calibration/sbc_leafcount/.
b <- rbind(read.csv("accuracy/acc_before.csv"), read.csv("accuracy/acc_before2.csv"))
a <- rbind(read.csv("accuracy/acc_after.csv"), read.csv("accuracy/acc_after2.csv"))
d <- merge(b, a, by = c("dataset", "fold"), suffixes = c("_before", "_after"))
out <- do.call(rbind, lapply(split(d, d$dataset), function(x) {
  r <- x$rmse_after / x$rmse_before
  data.frame(dataset = x$dataset[1], n = sum(x$n_test_before), rmse_before = sqrt(sum(x$rmse_before^2 * x$n_test_before) / sum(x$n_test_before)),
    rmse_after = sqrt(sum(x$rmse_after^2 * x$n_test_after) / sum(x$n_test_after)), rel_rmse_mean = mean(r),
    rel_rmse_se = sd(r) / sqrt(nrow(x)), cov_pi_before = weighted.mean(x$cov_pi_before, x$n_test_before),
    cov_pi_after = weighted.mean(x$cov_pi_after, x$n_test_after), secs_before = sum(x$secs_before), secs_after = sum(x$secs_after))
}))
print(format(out, digits = 4), row.names = FALSE)
r <- d$rmse_after / d$rmse_before
cat(sprintf("all folds: RMSE after / before mean %.4f (SE %.4f); PI coverage before %.4f after %.4f\n", mean(r), sd(r) / sqrt(length(r)),
  weighted.mean(d$cov_pi_before, d$n_test_before), weighted.mean(d$cov_pi_after, d$n_test_after)))
