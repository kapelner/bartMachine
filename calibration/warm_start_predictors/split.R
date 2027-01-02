# The halves of the real data: whole families at random, within regression / classification and p below / from 100. r_treemodel_high_p is in both (its replicates differ).
d <- read.csv("datasets.csv"); set.seed(20270102)
d$part <- NA
for (s in split(unique(d$family), vapply(unique(d$family), function(f) paste(d$type[d$family == f][1], d$p[d$family == f][1] >= 100), ""))) {
  s <- setdiff(s, "treemodel"); half <- sample(s, length(s) %/% 2); d$part[d$family %in% half] <- "screen"; d$part[d$family %in% setdiff(s, half)] <- "confirm" }
d$part[d$family == "treemodel"] <- "both"
write.csv(d, "datasets.csv", row.names = FALSE, quote = FALSE, na = "")
