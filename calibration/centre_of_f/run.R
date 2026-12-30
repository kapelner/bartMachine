# Rscript calibration/centre_of_f/run.R LIB BATCH SHARD SHARDS [REPS] [PATTERN]: shard SHARD (1, ...) of SHARDS of a batch, 4 processes; one .rds per problem and split
a <- commandArgs(TRUE); LIB <- a[1]; batch <- a[2]; shard <- as.integer(a[3]); shards <- as.integer(a[4]); H <- "calibration/centre_of_f"
source(file.path(H, "lib.R")); source(file.path(H, "data.R")); source(file.path(H, "batches.R"))
pattern <- if (length(a) > 5) a[6] else ""
problems <- switch(batch, A = "r_cpu", S = c(outer(names(sims), c(100, 250, 1000), paste, sep = "-")),
  F = "task_361236", R = c(repo_names(), paste0("task_", sort(as.integer(study$with_retries(jsonlite::fromJSON(sprintf("https://www.openml.org/api/v1/json/study/%d", study$CTR23_STUDY)))$study$tasks$task_id)))))
problems <- grep(pattern, problems, value = TRUE); reps <- eval(parse(text = a[5]))
jobs <- if (batch == "R") { p <- problems[(seq_along(problems) - 1) %% shards == shard - 1]; expand.grid(rep = reps, problem = p, stringsAsFactors = FALSE) } else {  # real data: a shard has whole data sets, and downloads only them
  j <- expand.grid(rep = reps, problem = problems, stringsAsFactors = FALSE); j[(seq_len(nrow(j)) - 1) %% shards == shard - 1, ] }
cat(nrow(jobs), "jobs of shard", shard, "of", shards, "\n")
loaded <- if (batch != "S") lapply(setNames(nm = unique(jobs$problem)), function(p) if (startsWith(p, "task_")) ctr23(as.integer(sub("task_", "", p))) else repo(p))
out <- file.path(H, "runs", batch); dir.create(out, recursive = TRUE, showWarnings = FALSE)
configs <- get(batch)

one <- function(i) {
  p <- jobs$problem[i]; rep <- jobs$rep[i]; seed <- 100L * rep + 7L
  if (batch == "S") { s <- strsplit(p, "-")[[1]]; d <- simulate(s[1], as.integer(s[2]), rep); name <- p } else { l <- loaded[[p]]; name <- l$name; d <- split_data(l$x, l$y, rep, name) }
  x <- d$x[d$train, , drop = FALSE]; y <- d$y[d$train]; xt <- d$x[d$test, , drop = FALSE]; yt <- d$y[d$test]; r <- list(); failed <- character()
  for (nm in names(configs)) {
    o <- configs[[nm]]; if (isTRUE(o$log) && min(d$y) <= 0) next
    secs <- system.time(v <- tryCatch(assess(draws_of(x, y, xt, o, seed + (if (isTRUE(o$seed2)) 50000L else 0L) + (o$seed_shift %||% 0L)), o, y, yt, d$extreme, d$truth, rows = batch == "A"), error = function(e) conditionMessage(e)))[["elapsed"]]
    if (is.character(v)) { failed[nm] <- v; next }
    v$secs <- secs; r[[nm]] <- v
  }
  if (batch == "R") {
    set.seed(seed); fold <- sample(rep_len(1:5, length(y))); ks <- c(2, 3, 5)
    for (centre in CV) {
      err <- sapply(ks, function(k) { sse <- 0; for (f in 1:5) { i <- fold != f; q <- draws_of(x[i, , drop = FALSE], y[i], x[!i, , drop = FALSE], sparse(centre = centre, k = k, chains = 1L), seed + f); sse <- sse + sum((rowMeans(q$f) - y[!i])^2) }; sse })
      r[[paste0("cv_", centre)]] <- c(r[[paste0(centre, "_k", ks[which.min(err)], "_m200")]], list(k = ks[which.min(err)]))
    }
  }
  saveRDS(list(problem = name, rep = rep, fits = r, failed = failed, info = c(n = length(d$y), n_train = length(y), p = ncol(x), skewness = skewness(d$y), distance = distance(d$y), distance_train = distance(y),
    range_sd = diff(range(y)) / sd(y), positive = min(d$y) > 0, distinct = length(unique(d$y))), test = if (batch == "A") list(rows = d$test, y = yt)), file.path(out, paste0(name, "-", rep, ".rds")))
  cat(name, rep, format(Sys.time(), "%H:%M:%S"), if (length(failed)) paste("FAILED", names(failed), failed), "\n")
}
res <- parallel::mclapply(seq_len(nrow(jobs)), one, mc.cores = 4, mc.preschedule = FALSE)
bad <- vapply(res, inherits, NA, "try-error"); if (any(bad)) { cat(unlist(res[bad]), "\n"); quit(status = 1) }
cat("RESULT", batch, shard, "ok\n")
