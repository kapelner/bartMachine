# Arms, one unit and its metrics. Data, splits, metrics and the runner are those of ../num_chains/setup.R (which reads the repository root and the data folder from the command line).
a_ <- commandArgs(trailingOnly = TRUE); source(file.path(a_[2], "calibration", "num_chains", "setup.R")); HERE <- file.path(ROOT, "calibration", "warm_start_default")
SPLIT <- read.csv(file.path(HERE, "split.csv"))
# An arm is c(chains, burn-in, warm iterations); the draws are the default's (1,000, or 1,500 for a binary response) over all chains. T<w>: the default with as many more draws as the warm start of w costs in CPU time in this very unit.
ARMS_W <- list(w0 = c(1, 250, 0), w5 = c(1, 250, 5), w15 = c(1, 250, 15), w30 = c(1, 250, 30), w60 = c(1, 250, 60), b15 = c(1, 100, 15), b60 = c(1, 100, 60),
  T5 = NA, T15 = NA, T30 = NA, T60 = NA, f0 = c(4, 250, 0), f5 = c(4, 250, 5), f15 = c(4, 250, 15), f30 = c(4, 250, 30), f60 = c(4, 250, 60))
MAX_EXTRA <- 20000L
ols_noise <- function(d) if (d$type == "bin") NA else tryCatch(summary(lm(d$y ~ ., data = as.data.frame(d$X)))$sigma^2 / var(d$y), error = function(e) NA)      # known before the fit
unit_w <- function(u, arms = names(ARMS_W)) {
  d <- get_data(u$name, u$rep); S <- draws_of(d$type); noise <- ols_noise(d); cpu <- c()
  base <- 500000000L + 1000L * (sum(utf8ToInt(u$name) * seq_len(nchar(u$name))) %% 100000L) + 50L * u$rep
  invisible(fit_model(list(X = d$X, y = d$y, type = d$type), c(1, 10, 10), 1L))         # the first fit of a process is slower
  do.call(rbind, lapply(arms, function(a) {
    if (startsWith(a, "T")) { w <- sub("T", "w", a); extra <- as.integer(min(MAX_EXTRA, max(0, round((cpu[[w]] - cpu[["w0"]]) / cpu[["w0"]] * (250 + S))))); A <- c(1, 250, 0); draws <- S + extra
    } else { A <- ARMS_W[[a]]; draws <- as.integer(ceiling(S / A[1])) }
    t0 <- proc.time(); m <- fit_model(d, c(A[1], A[2], draws), base + match(a, names(ARMS_W)), num_warm_start = as.integer(A[3])); t1 <- proc.time() - t0      # a seed of its own for every arm
    cpu[[a]] <<- t1[["user.self"]] + t1[["sys.self"]]; v <- metrics(m, d); lv <- m$fit$num_leaves; v["leaves"] <- mean(lv[-seq_len(A[2] + 1), ])
    if (d$type != "bin") v["sigsq_rel"] <- mean(m$fit$kept_sigsqs) / var(d$y)
    data.frame(data = u$name, type = d$type, rep = u$rep, n = nrow(d$X), p = ncol(d$X), n_test = nrow(d$Xt), ols_noise = noise, arm = a, chains = A[1], draws = draws, cpu = cpu[[a]], metric = names(v), value = unname(v)) }))
}
