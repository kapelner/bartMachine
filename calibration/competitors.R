# Other general-purpose BART implementations on CRAN, compared with bartMachine in the calibration study.
# Sourced by run_study.R; also usable on its own (the settings below default to the study's when they are unset).
#
# One adapter per package, all with the signature
#   fit_predict_<pkg>(X, y, X_test, seed, type = c("regression", "classification"), cores)
# X and X_test are numeric data frames (factors already dummy-coded, see numeric_design()); y is numeric for
# regression and 0/1 integer for classification. Each returns a list with
#   regression:     pred (posterior mean of f(X_test)); and, when the package gives posterior draws,
#                   f_draws (n_test x S matrix of draws of f(X_test)) and sigma (length-S vector of the matching draws
#                   of the error sd), or ci / pi (n_test x 2 matrices) when the package only returns the intervals
#   classification: prob (posterior mean of P(y = 1 | X_test)); and latent (n_test x S matrix of draws of the probit
#                   sum of trees at X_test) when the package gives draws
#   both:           chain (length-S vector: the chain of each draw, i.e. column of f_draws / latent and element of
#                   sigma), so that the between-chain R-hat and ESS can be computed (convergence_from_draws())
# A 95% prediction interval is then the 2.5% and 97.5% quantiles of f_draws[, s] + sigma[s] * N(0, 1).
#
# Settings matched to bartMachine where the package exposes them: run_study.R's NUM_TREES trees, BURN_IN burn-in
# iterations, ITER kept draws, NUM_CHAINS chains and THIN thinning (200, 250, 1000, 4 and 1 in the calibration study),
# and the seed. With THIN = k every package keeps the same ceiling(ITER / chains) draws per chain and runs k times that
# many iterations after burn-in (each package's own thinning argument, below; all default to 1).
# Every package reads the same variables, so a change to bartMachine's settings there (or in a defaults study) applies
# to all of them. Everything else is left at the package's default; the one bartMachine setting the others cannot
# match is dispersed_starts, which has no counterpart in them. Every package runs the same chain design as bartMachine:
# NUM_CHAINS chains, each with its own BURN_IN burn-in iterations, sharing the ITER kept draws (250 per chain). dbarts, flexBART and stochtree run their chains natively; BART and BayesTree,
# which have no usable multi-chain option here, run the chains one after another with different seeds and pool the
# draws. stochtree's grow-from-root warm-start sweeps are turned off (num_gfr = 0) so that its burn-in matches too.
# With a single short chain, the packages that ran one chain under-covered and were less accurate in the first full
# study, a mixing artefact rather than an implementation difference.
#
# Timing is like for like: every package is timed on the fit plus one set of test-set posterior draws (secs_<pkg>;
# bartMachine's secs_bartmachine likewise excludes its later predict / interval calls). All compute the in-sample
# fit during sampling (bartMachine, BART, dbarts, BayesTree and stochtree by default) and keep the fitted trees, as
# bartMachine must to predict new data (dbarts keeptrees = TRUE, flexBART save_trees = TRUE; BART and stochtree keep
# them by default). BayesTree has no option to keep trees, so it is the one package that does slightly less work.
#
# Only packages that fit the same model as bartMachine are compared (Chipman, George and McCulloch's BART: hard axis-
# aligned splits, constant leaves, the same tree and leaf priors), so differences are implementation differences.
# bartMachine itself enters the comparison as bartMachineMatched: bartMachine with sparse = FALSE and sample_k = FALSE
# (MATCHED_OPTIONS), since its defaults from 2.3.0 (a sparse Dirichlet prior on the split probabilities, and a sampled
# k for binary classification) are a different model from the one the others fit. It is run, timed, metered, sized and
# probed by the same code as every other package; bartMachine at its defaults is compared only with it.
# Every prior difference an argument can close is closed (in each adapter): the centre of f (bartMachine: the midrange
# of y), the probit offset (none), the leaf variance, the sigma^2 prior's scale (sigsq_hat(): bartMachine's OLS residual
# variance with divisor n - 1), minimum leaf sizes and depth limits. What no argument can close, kept and named in the
# report (NEAR_MATCH_NOTES): BART never accepts a birth that leaves a child with fewer than 5 records (its bd.cpp);
# BayesTree's tree prior grows a node of fewer than 5 records with probability 0.001 alpha / (1 + d)^beta; stochtree
# centres f at the mean of y (standardize = FALSE diverges in 0.4.5) and its probit at qnorm(mean(y)). Split values
# also differ (a grid of 100 cuts in BART, dbarts and BayesTree; continuous in flexBART; uniform over the node's range in
# stochtree; the node's distinct values in bartMachine): a difference of the proposal, tolerated as before.
NEAR_MATCH_NOTES <- c(
  bart = "BART never accepts a split that leaves a child with fewer than 5 records (fixed in its C++)",
  bayestree = "BayesTree's tree prior grows a node of fewer than 5 records with probability 0.001 alpha / (1 + depth)^beta",
  stochtree = "stochtree centres f at the mean of y (bartMachine: the midrange) and, for classification, its probit at qnorm(mean(y)) (bartMachine: 0)")
# Packages that fit a different model class were tried and removed: bartisan (soft decision rules; on smooth f its
# RMSE was about 40% lower in every one of 40 paired replicates, a modelling difference), ridgeBART (ridge-function
# leaves), stan4bart (requires an added linear part) and AddiVortes (Voronoi tessellations instead of trees).
#   BART       wbart / pbart: ntree 200, nskip 250, ndpost 1000 / chains (kept), keepevery THIN, NUM_CHAINS chains run
#              sequentially (seed + chain). wbart's sigma holds every iteration (nskip + ndpost x keepevery), so the
#              draws that go with the kept ones are taken from it.
#              Not mc.wbart: its forked chains deadlocked inside the study's process (a fork of a process running a JVM
#              and OpenMP threads)
#   dbarts     bart(): ntree 200, nskip 250, nchain = NUM_CHAINS chains of ceiling(1000 / chains) kept draws (ndpost is
#              the number of iterations after burn-in, ndpost / keepevery are kept: ndpost = THIN x that, keepevery THIN),
#              nthread = min(chains, cores), seed
#   BayesTree  bart(): ntree 200, nskip 250, ndpost THIN x 1000 / chains and keepevery THIN (ndpost / keepevery kept, as
#              in dbarts), NUM_CHAINS chains run sequentially (seed + chain)
#   stochtree  bart(): num_trees 200, num_gfr 0 (no warm start), num_burnin 250 and num_mcmc 1000 / chains (kept) per chain,
#              keep_every THIN (general_params), num_chains = NUM_CHAINS, num_threads = cores, random_seed
#   flexBART   flexBART(y ~ bart(.)): M_vec 200, burn 250 and nd 1000 / chains (kept) per chain, thin THIN,
#              n.chains = NUM_CHAINS, set.seed;
#              sparse = FALSE
#              (uniform splitting, as bartMachine): its default Dirichlet (DART) prior had not settled after 250
#              burn-in at p = 300 (sigma about 4.9 against a true 1, RMSE 2.5x the others)
#
# bartMachineCV, bartMachine with its hyperparameters chosen by 5-fold cross-validation on the training data only, is
# fit through the same interface so that it lands in the same tables, but only in the separate <component>-cv shards
# (run_study.R): bartMachineCV(num_tree_cvs = 200, the default grid of k in 2, 3, 5 and, for regression, (nu, q) in
# (3, 0.9), (3, 0.99), (10, 0.75)), 250 burn-in, 1000 draws, starting trees (DISPERSED_STARTS) and thinning (THIN) as
# for bartMachine, the seed. Unlike the packages above it is tuned, so it
# answers whether a tuned bartMachine beats the others at their defaults, not an implementation comparison. Its 45
# (regression) or 15 (classification) cross-validation fits are inside its timed wall-clock.
# Study variant (ROADMAP "alpha_cvs"; .github/workflows/cv-alpha-study.yml): BART_STUDY_CV_ALPHAS, a comma list such as
# "0.95,0.3", is passed to bartMachineCV as alpha_cvs (cross-validating the tree prior's root split probability too, so
# the grid doubles), and the alpha it picks is recorded as alpha_bartmachinecv. Unset (the calibration study), alpha_cvs
# is not passed and nothing extra is recorded.

if (!exists("NUM_TREES")) NUM_TREES <- 200
if (!exists("BURN_IN")) BURN_IN <- 250
if (!exists("ITER")) ITER <- 1000
# The num_samples of bartMachine at its defaults: NULL, the package's own number of draws since 2.3.0 (1500 for binary classification with a sampled k, else
# 1000), so that the study tests what a user gets. An older version, whose default is a number, gets ITER. The matched fits and the tuned ones have k fixed: ITER.
DEFAULT_DRAWS <- if (is.null(formals(bartMachine::bartMachine)$num_samples)) NULL else ITER
if (!exists("THIN")) THIN <- 1L
if (!exists("CV_ALPHAS")) CV_ALPHAS <- local({
  a <- trimws(strsplit(Sys.getenv("BART_STUDY_CV_ALPHAS", ""), ",")[[1]])
  if (length(a)) as.numeric(a) else NULL
})
if (anyNA(CV_ALPHAS)) stop("bad BART_STUDY_CV_ALPHAS: give a comma list of numbers in (0, 1), e.g. 0.95,0.3")

# bartMachineMatched: bartMachine fit with the model the other packages fit (MATCHED_OPTIONS), so every comparison with
# them is of the same model; it runs first, and the ratios to the other packages (rel_rmse_<pkg>) use its RMSE.
# bartMachine at its own defaults (sparse = TRUE, and sample_k = TRUE for binary classification, since 2.3.0) is fit
# by run_study.R and compared only with other bartMachine settings.
COMPETITORS <- c("bartMachineMatched", "BART", "dbarts", "BayesTree", "stochtree", "flexBART")
# the bartMachine arguments that make its model the one the other packages fit: uniform split probabilities (none of
# them uses a sparse Dirichlet prior here; flexBART is set to sparse = FALSE) and a fixed k (none of them samples the
# leaf-variance scale). The rest of bartMachine's defaults already match theirs (200 trees given, k 2, nu 3, q 0.9,
# alpha 0.95, beta 2, probit link)
MATCHED_OPTIONS <- list(sparse = FALSE, sample_k = FALSE)

# Runs expr with its printed output, messages and warnings swallowed (several packages print progress unconditionally)
quietly <- function(expr) {
  out <- NULL
  utils::capture.output(out <- suppressWarnings(suppressMessages(expr)), type = "output")
  out
}

# Dummy-codes factors over train and test together, drops training-constant columns, and returns double-valued data
# frames with syntactic names
numeric_design <- function(X, X_test) {
  all <- rbind(X, X_test)
  if (any(!vapply(all, is.numeric, logical(1)))) {
    old <- options(na.action = "na.pass"); on.exit(options(old))
    all <- as.data.frame(model.matrix(~ ., data = all))[, -1, drop = FALSE]
  }
  all[] <- lapply(all, as.numeric)  # several packages refuse integer columns
  idx <- seq_len(nrow(X))
  # drop columns constant in the training rows (no information; flexBART refuses them)
  varies <- vapply(all[idx, , drop = FALSE], function(col) length(unique(col[!is.na(col)])) > 1, logical(1))
  all <- all[, varies, drop = FALSE]
  names(all) <- make.names(paste0("x", seq_along(all)), unique = TRUE)
  list(train = all[idx, , drop = FALSE], test = all[-idx, , drop = FALSE])
}

# dbarts and BayesTree calibrate the sigma prior from lm's residual sd, which is NaN when p >= n; there they get
# sd(y), the fallback BART::wbart uses itself (NA = the package's own estimate)
sigest_for <- function(X, y, type) if (type == "regression") sqrt(sigsq_hat(X, y)) else NA
# bartMachine's estimate of sigma^2 for the prior's scale: the OLS residual sum of squares divided by n - 1 (not lm's
# n - p - 1), or var(y) when p >= n (bartMachine's src/bart_model.cpp and bart_math.cpp). Every package is given it, so all
# calibrate the sigma^2 prior (nu 3, q 0.9) from the same value
sigsq_hat <- function(X, y) {
  X <- as.matrix(X); n <- length(y)
  if (ncol(X) >= n) return(var(y))
  sum(stats::lm.fit(cbind(1, X), y)$residuals^2) / (n - 1)
}
# the midrange of y: bartMachine scales y to [-0.5, 0.5], so its prior on f is centred there; packages that centre at the
# mean (BART's wbart, stochtree, flexBART) are given this centre instead
midrange <- function(y) mean(range(y))

# Every package runs bartMachine's number of chains (run_study.R's NUM_CHAINS, so the same chain design whatever
# --cores is, and whatever setting a defaults study gives it); one chain per core only when that is not defined
chains_for <- function(cores) max(1L, as.integer(if (exists("NUM_CHAINS")) NUM_CHAINS else cores))

# ---- adapters ------------------------------------------------------------------------------------------------
fit_predict_BART <- function(X, y, X_test, seed, type, cores) {
  # wbart / pbart, one chain: mc.wbart's forked chains deadlocked in the study's R process (forking a process that
  # runs a JVM and OpenMP threads), leaving children at 0% CPU for good
  X <- as.matrix(X); X_test <- as.matrix(X_test)
  ch <- chains_for(cores); per_chain <- ceiling(ITER / ch)
  fits <- lapply(seq_len(ch), function(k) {
    set.seed(seed + k - 1L)
    # bartMachine's centre (fmean: the midrange) and sigma-hat; probit without an offset (binaryOffset = 0), as bartMachine
    if (type == "regression") quietly(BART::wbart(X, y, X_test, ntree = NUM_TREES, nskip = BURN_IN, ndpost = per_chain, keepevery = THIN,
      fmean = midrange(y), sigest = sqrt(sigsq_hat(X, y))))
    else quietly(BART::pbart(X, y, X_test, ntree = NUM_TREES, nskip = BURN_IN, ndpost = per_chain, keepevery = THIN, binaryOffset = 0))
  })
  if (type == "regression") {
    # yhat.test: ndpost x n_test (the last of every keepevery iterations after burn-in); sigma: every iteration,
    # nskip + ndpost x keepevery draws, burn-in first, so the kept ones are entries nskip + keepevery x (1, ..., ndpost)
    draws <- t(do.call(rbind, lapply(fits, `[[`, "yhat.test")))
    list(pred = rowMeans(draws), f_draws = draws,
      sigma = unlist(lapply(fits, function(f) as.vector(f$sigma)[BURN_IN + THIN * seq_len(per_chain)])),
      chain = rep(seq_len(ch), each = per_chain), model = fits)
  } else {
    # pbart's yhat.test is on the probit scale
    list(prob = colMeans(do.call(rbind, lapply(fits, `[[`, "prob.test"))),
      latent = t(do.call(rbind, lapply(fits, `[[`, "yhat.test"))), chain = rep(seq_len(ch), each = per_chain), model = fits)
  }
}

fit_predict_dbarts <- function(X, y, X_test, seed, type, cores) {
  ch <- chains_for(cores)
  fit <- quietly(dbarts::bart(as.matrix(X), if (type == "regression") y else factor(y, levels = 0:1),
    as.matrix(X_test), sigest = sigest_for(X, y, type), ntree = NUM_TREES, nskip = BURN_IN,
    ndpost = THIN * ceiling(ITER / ch), keepevery = THIN,  # ndpost iterations after burn-in, ndpost / keepevery kept
    nchain = ch, nthread = min(ch, as.integer(cores)),
    combinechains = FALSE, keeptrees = TRUE, verbose = FALSE, seed = seed))
  # combinechains = FALSE (output layout only, the same fit) keeps the chains apart: yhat.test is chains x draws x
  # n_test and sigma chains x draws (without the chain dimension when there is one chain); stacked chain after chain
  per_chain <- ceiling(ITER / ch)
  yhat <- array(fit$yhat.test, c(ch, per_chain, nrow(X_test)))
  draws <- t(matrix(aperm(yhat, c(2, 1, 3)), ch * per_chain))  # n_test x (chains x draws), chain after chain
  chain <- rep(seq_len(ch), each = per_chain)
  if (type == "regression") {
    list(pred = rowMeans(draws), f_draws = draws, sigma = as.vector(t(matrix(fit$sigma, ch))), chain = chain, model = fit)
  } else {
    list(prob = rowMeans(pnorm(draws)), latent = draws, chain = chain, model = fit)  # yhat.test is on the probit scale
  }
}

fit_predict_BayesTree <- function(X, y, X_test, seed, type, cores) {
  ch <- chains_for(cores); per_chain <- ceiling(ITER / ch)
  fits <- lapply(seq_len(ch), function(k) {
    set.seed(seed + k - 1L)
    quietly(BayesTree::bart(as.matrix(X), if (type == "regression") y else factor(y, levels = 0:1),
      as.matrix(X_test), sigest = sigest_for(X, y, type), ntree = NUM_TREES, nskip = BURN_IN,
      ndpost = THIN * per_chain, keepevery = THIN, verbose = FALSE))  # ndpost / keepevery = per_chain kept
  })
  yhat <- do.call(rbind, lapply(fits, `[[`, "yhat.test"))  # (chains x ndpost) x n_test
  chain <- rep(seq_len(ch), each = per_chain)
  if (type == "regression") {
    list(pred = colMeans(yhat), f_draws = t(yhat), sigma = unlist(lapply(fits, function(f) as.vector(f$sigma))),
      chain = chain)
  } else {
    list(prob = colMeans(pnorm(yhat)), latent = t(yhat), chain = chain)  # probit scale
  }
}

fit_predict_stochtree <- function(X, y, X_test, seed, type, cores) {
  ch <- chains_for(cores)
  gp <- list(random_seed = seed, num_threads = as.integer(cores), num_chains = ch, keep_every = THIN, verbose = FALSE)
  # bartMachine's priors: no minimum leaf size or depth limit, a fixed leaf variance (stochtree samples it by default) of
  # bartMachine's size, and for regression bartMachine's sigma^2 prior (inverse gamma with shape nu / 2 and scale
  # nu lambda / 2, lambda from sigma-hat and q = 0.9), all on stochtree's standardised scale (y - mean) / sd. Left unmatched:
  # its centre, the mean of y (bartMachine: the midrange), since standardize = FALSE diverges in stochtree 0.4.5 whenever
  # the response's mean is not 0; and for probit its offset qnorm(mean(y)), which no argument turns off
  k <- 2
  mfp <- list(num_trees = NUM_TREES, min_samples_leaf = 1, max_depth = -1, sample_sigma2_leaf = FALSE)
  if (type == "classification") {
    gp$outcome_model <- stochtree::OutcomeModel(outcome = "binary", link = "probit")
    mfp$sigma2_leaf_init <- (3 / (k * sqrt(NUM_TREES)))^2
  } else {
    v <- var(y)
    gp <- c(gp, list(sigma2_global_shape = 3 / 2, sigma2_global_scale = sigsq_hat(X, y) / v * stats::qchisq(0.1, 3) / 2))
    mfp$sigma2_leaf_init <- (diff(range(y)) / (2 * k * sqrt(NUM_TREES)))^2 / v
  }
  fit <- quietly(stochtree::bart(X_train = as.matrix(X), y_train = y, X_test = as.matrix(X_test),
    num_gfr = 0, num_burnin = BURN_IN, num_mcmc = ceiling(ITER / ch), general_params = gp,
    mean_forest_params = mfp))
  # the draws of the chains are stacked chain after chain (checked: lag-1 autocorrelation above lag 2 and different
  # block means; alternating chains would show the reverse)
  chain <- rep(seq_len(ch), each = ceiling(ITER / ch))
  if (type == "regression") {
    list(pred = rowMeans(fit$y_hat_test), f_draws = fit$y_hat_test, sigma = sqrt(fit$sigma2_global_samples),
      chain = chain, model = fit)
  } else {
    list(prob = rowMeans(pnorm(fit$y_hat_test)), latent = fit$y_hat_test, chain = chain, model = fit)  # probit scale
  }
}

fit_predict_flexBART <- function(X, y, X_test, seed, type, cores) {
  set.seed(seed)
  train <- data.frame(X, y = y)
  test <- data.frame(X_test, y = 0)
  ch <- chains_for(cores)
  args <- list(y ~ bart(.), train_data = train, test_data = test, M_vec = NUM_TREES, n.chains = ch,
    nd = ceiling(ITER / ch), burn = BURN_IN, thin = THIN, sparse = FALSE, verbose = FALSE, save_trees = TRUE)
  # bartMachine's priors on flexBART's standardised scale: the midrange centre (mu0_vec is per leaf) and sigma-hat for
  # regression; for probit no offset (its default is qnorm(mean(y))) and leaf sd 3 / (k sqrt(M)) (its default 1 / sqrt(M))
  k <- 2
  if (type == "classification") {
    args$family <- binomial(link = "probit")
    args$mu0_vec <- 0
    args$tau_vec <- 3 / (k * sqrt(NUM_TREES))
  } else {
    args$mu0_vec <- (midrange(y) - mean(y)) / sd(y) / NUM_TREES
    args$sigest <- sqrt(sigsq_hat(X, y)) / sd(y)
  }
  fit <- quietly(do.call(flexBART::flexBART, args))
  # yhat.test / prob.test: (chains x nd) x n_test, stacked chain after chain (checked as for stochtree)
  chain <- rep(seq_len(ch), each = ceiling(ITER / ch))
  if (type == "regression") {
    draws <- t(fit$yhat.test)
    list(pred = rowMeans(draws), f_draws = draws, sigma = as.vector(fit$sigma), chain = chain, model = fit)
  } else {
    # per-draw probabilities to the probit scale, clamped as bart_machine_convergence_diagnostics() does
    list(prob = as.vector(fit$prob.test.mean), latent = qnorm(pmin(pmax(t(fit$prob.test), 1e-15), 1 - 1e-15)),
      chain = chain, model = fit)
  }
}

# bartMachine with the other packages' model (MATCHED_OPTIONS), timed like them: the fit and one set of test-set posterior
# draws; the intervals come from those draws and the sigma draws, outside the timer, as for every package (intervals_from)
fit_predict_bartMachineMatched <- function(X, y, X_test, seed, type, cores) {
  yy <- if (type == "regression") y else factor(y, levels = 0:1)
  m <- do.call(bartMachine::bartMachine, c(list(X, yy, num_trees = NUM_TREES, num_burn_in = BURN_IN, num_samples = ITER,
    dispersed_starts = DISPERSED_STARTS, num_chains = NUM_CHAINS, thin = THIN, seed = seed, verbose = FALSE), MATCHED_OPTIONS))
  draws <- bartMachine::bart_machine_get_posterior(m, X_test)$y_hat_posterior_samples
  # kept draws are stored chain after chain, ceiling(ITER / chains) each (bartMachine's kept_draws_chain_layout())
  chain <- rep(seq_len(NUM_CHAINS), each = ceiling(ITER / NUM_CHAINS))[seq_len(ncol(draws))]
  if (type == "regression") {
    list(pred = rowMeans(draws), f_draws = draws, sigma = sqrt(bartMachine::get_sigsqs(m, verbose = FALSE)),
      chain = chain, model = m)
  } else {
    # the draws are probabilities of the first level of y; to P(y = 1) and the probit scale, clamped as
    # bart_machine_convergence_diagnostics() does
    p1 <- if (m$y_levels[1] == "1") draws else 1 - draws
    list(prob = rowMeans(p1), latent = qnorm(pmin(pmax(p1, 1e-15), 1 - 1e-15)), chain = chain, model = m)
  }
}

# bartMachine at its defaults, as run_study.R fits and times it (fit_bart() and one set of test-set posterior draws),
# for mem_probe() only: the study fits, times and meters bartMachine in run_study.R
fit_predict_bartMachine <- function(X, y, X_test, seed, type, cores) {
  yy <- if (type == "regression" || is.factor(y)) y else factor(y, levels = 0:1)
  m <- bartMachine::bartMachine(X, yy, num_trees = NUM_TREES, num_burn_in = BURN_IN, num_samples = DEFAULT_DRAWS,
    dispersed_starts = DISPERSED_STARTS, num_chains = NUM_CHAINS, thin = THIN, seed = seed, verbose = FALSE)
  if (type == "regression") invisible(bartMachine::bart_machine_get_posterior(m, X_test))
  else invisible(predict(m, X_test, type = "prob", verbose = FALSE))
  list(model = m)
}

fit_predict_bartMachineCV <- function(X, y, X_test, seed, type, cores) {
  set.seed(seed)  # bartMachineCV draws its cross-validation folds from R's generator
  yy <- if (type == "regression") y else factor(y, levels = 0:1)
  cv_args <- c(list(X, yy, num_trees_cvs = NUM_TREES, num_burn_in = BURN_IN,
    num_samples = ITER, dispersed_starts = DISPERSED_STARTS, num_chains = NUM_CHAINS, thin = THIN,
    seed = seed, verbose = FALSE), MATCHED_OPTIONS)  # the other packages' model, its hyperparameters tuned
  if (!is.null(CV_ALPHAS)) cv_args$alpha_cvs <- CV_ALPHAS  # the alpha_cvs study variant only
  fit <- quietly(do.call(bartMachine::bartMachineCV, cv_args))
  # the alpha_cvs variant also records the alpha chosen (extra, suffixed _bartmachinecv by the callers)
  extra <- if (!is.null(CV_ALPHAS)) list(alpha = fit$alpha)
  if (type == "regression") {
    # the same interval calls run_study.R uses for bartMachine itself
    list(pred = predict(fit, X_test, verbose = FALSE),
      ci = bartMachine::calc_credible_intervals(fit, X_test),
      pi = bartMachine::calc_prediction_intervals(fit, X_test), extra = extra, model = fit)
  } else {
    p_first <- predict(fit, X_test, type = "prob", verbose = FALSE)
    list(prob = if (fit$y_levels[1] == "1") p_first else 1 - p_first, extra = extra, model = fit)
  }
}

# ---- running them --------------------------------------------------------------------------------------------
competitor_available <- function(pkg) startsWith(pkg, "bartMachine") || requireNamespace(pkg, quietly = TRUE)

# Wall-clock limit for one competitor fit (fit + predict), so a hung package costs one fit and not the CI shard's whole
# job (which would lose all of the shard's results). The slowest legitimate fits measured were 22 s (stochtree on
# r_compactiv) and 167 s (BayesTree on r_compactiv) at 50 trees, so about 11 min at 200 trees; the default leaves margin.
# setTimeLimit() is checked only when R regains control or compiled code polls for interrupts (R_CheckUserInterrupt,
# as Rcpp loops typically do), so a package stuck in compiled code that never polls can still overrun it; the job's own timeout-minutes remains the backstop for that case.
COMPETITOR_TIMEOUT_SECS <- as.numeric(Sys.getenv("BART_STUDY_COMPETITOR_TIMEOUT", "1200"))

# Resources of one fit, measured the same way for every package:
#   cpu_<pkg>    CPU seconds, user + system, of all the process's threads (proc.time) during the fit; with secs_<pkg> it
#                shows how many cores the fit kept busy. Measured on every fit (meter_start / meter_stop)
#   mem_<pkg>, mem_r_<pkg>  the fit's peak memory and the part of it in R's heap, in MB, from mem_probe(): the fit run
#                once more in a fresh R process (calibration/mem_probe.R has the definitions). In the study's own
#                process memory cannot be measured: memory freed by earlier fits stays in the process, and later fits
#                reuse it without it growing. The probe runs on the first replicate of every simulation cell only,
#                for every package alike
cpu_now <- function() { pt <- proc.time(); pt[["user.self"]] + pt[["sys.self"]] }
meter_start <- function() {
  invisible(gc(full = TRUE))  # as before every fit, so the collection of earlier garbage is not in its time
  list(cpu = cpu_now())
}
meter_stop <- function(m) list(cpu = cpu_now() - m$cpu)

# The fit of pkg in a fresh R process (calibration/mem_probe.R, given these inputs and the study's settings):
# list(mem, mem_r) in MB, or NAs (not Linux, the probe failed, or it ran out of time). CALIBRATION_DIR is set by
# run_study.R.
mem_probe <- function(pkg, X, y, X_test, seed, type, cores, ns = NULL, sources = NULL) {
  none <- list(mem = NA_real_, mem_r = NA_real_)
  if (!file.exists("/proc/self/status") || !exists("CALIBRATION_DIR")) return(none)
  inp <- tempfile(fileext = ".rds"); outp <- tempfile(fileext = ".rds")
  on.exit(unlink(c(inp, outp)))
  settings <- mget(c("NUM_TREES", "BURN_IN", "ITER", "THIN", "NUM_CHAINS", "DISPERSED_STARTS", "CV_ALPHAS"),
    envir = globalenv(), ifnotfound = list(NULL))
  saveRDS(list(pkg = pkg, X = X, y = y, X_test = X_test, seed = seed, type = type, cores = cores, settings = settings,
    lib = .libPaths(), dir = CALIBRATION_DIR, ns = ns, sources = sources), inp)
  status <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"),
    c(shQuote(file.path(CALIBRATION_DIR, "mem_probe.R")), shQuote(inp), shQuote(outp)),
    stdout = FALSE, stderr = FALSE, timeout = COMPETITOR_TIMEOUT_SECS))
  if (!identical(as.integer(status), 0L) || !file.exists(outp)) {
    message(sprintf("memory probe of %s (%s) failed (status %s)", pkg, type, status))
    return(none)
  }
  readRDS(outp)
}
# the probe's results as metrics suffixed _<key>
probe_metrics <- function(p, key) { v <- unlist(p); v <- v[is.finite(v)]; as.list(setNames(v, paste0(names(v), "_", key))) }

# Size in MB of a fitted model as saved, uncompressed, by each package's documented way of keeping a model, without the
# posterior draws of the fitted values for the training and test rows that some keep (yhat.train, yhat.test,
# prob.train, prob.test: they are outputs, not needed to predict). Each way was checked to give a model that, after
# saveRDS() and readRDS(), predicts new data exactly as the original: bartMachine (2.x keeps its model in plain R
# objects) and BART (the trees as text) as they are; dbarts with keeptrees = TRUE after touching fit$fit$state, as its
# documentation asks; flexBART with save_trees = TRUE; stochtree through its JSON export (its forests are C++ objects
# that saveRDS() does not keep). BayesTree keeps no trees and cannot predict new data later, so it has no model size.
# NA when a package's model cannot be sized (e.g. bartMachine 1.x, whose model is a Java object).
model_size_mb <- function(pkg, model) {
  if (is.null(model)) return(NA_real_)
  strip <- function(f) { f[intersect(names(f), c("yhat.train", "yhat.test", "prob.train", "prob.test"))] <- NULL; f }
  bytes <- tryCatch(switch(pkg,
    bartMachine = , bartMachineMatched = , bartMachineCV = if (is.null(model$java_bart_machine)) length(serialize(model, NULL)) else NA_real_,
    BART = sum(vapply(model, function(f) length(serialize(strip(f), NULL)), numeric(1))),  # one fit per chain
    dbarts = { invisible(model$fit$state); length(serialize(strip(model), NULL)) },
    flexBART = length(serialize(strip(model), NULL)),
    stochtree = nchar(stochtree::saveBARTModelToJsonString(model), type = "bytes"),
    NA_real_), error = function(e) NA_real_)
  bytes / 2^20
}

# The model's sizes as files, in MB: model_mb (above, uncompressed in memory), model_file_mb (the file a user gets by the
# package's documented way of saving, with that way's default compression: saveRDS() of the same object as above, gzip;
# stochtree's saveBARTModelToJsonFile(), plain JSON) and, for bartMachine 2.x and bartMachineCV, export_mb
# (bart_machine_export(): the portable model file, without the training data that the R object keeps) and
# engine_file_mb (below). A size that
# cannot be measured is left out.
model_sizes <- function(pkg, model) {
  out <- c(model_mb = model_size_mb(pkg, model))
  if (is.null(model)) return(out[is.finite(out)])
  strip <- function(f) { f[intersect(names(f), c("yhat.train", "yhat.test", "prob.train", "prob.test"))] <- NULL; f }
  file_mb <- function(write) {
    tmp <- tempfile()
    on.exit(unlink(tmp))
    tryCatch({ write(tmp); file.size(tmp) / 2^20 }, error = function(e) NA_real_)
  }
  is_bm <- pkg %in% c("bartMachine", "bartMachineMatched", "bartMachineCV") && is.null(model$java_bart_machine)
  out["model_file_mb"] <- switch(pkg,
    bartMachine = , bartMachineMatched = , bartMachineCV = if (is_bm) file_mb(function(f) saveRDS(model, f)) else NA_real_,
    BART = file_mb(function(f) saveRDS(lapply(model, strip), f)),
    dbarts = { invisible(model$fit$state); file_mb(function(f) saveRDS(strip(model), f)) },
    flexBART = file_mb(function(f) saveRDS(strip(model), f)),
    stochtree = file_mb(function(f) stochtree::saveBARTModelToJsonFile(model, f)),
    NA_real_)
  if (is_bm) out["export_mb"] <- file_mb(function(f) bartMachine::bart_machine_export(model, f))
  # engine_file_mb: bart_machine_save(), the engine's own model file (the bytes every binding's bart_save() writes),
  # where the installed bartMachine has it (2.3.0 on)
  if (is_bm && exists("bart_machine_save", envir = asNamespace("bartMachine"), inherits = FALSE))
    out["engine_file_mb"] <- file_mb(function(f) getExportedValue("bartMachine", "bart_machine_save")(model, f))
  out[is.finite(out)]
}

# Calls one adapter under the time limit, timing it and metering it (meter_start); returns list(result, secs, meter,
# model_mb) or list(error = message, timed_out). The adapter's fitted model (result$model) is sized after the fit and
# dropped.
run_competitor <- function(pkg, X, y, X_test, seed, type, cores) {
  meter0 <- meter_start()
  t0 <- proc.time()[["elapsed"]]
  res <- tryCatch({
    setTimeLimit(elapsed = COMPETITOR_TIMEOUT_SECS, transient = TRUE)
    on.exit(setTimeLimit(elapsed = Inf), add = TRUE)
    get(paste0("fit_predict_", pkg))(X, y, X_test, seed, type, cores)
  }, error = function(e) e)
  setTimeLimit(elapsed = Inf)
  secs <- proc.time()[["elapsed"]] - t0
  meter <- meter_stop(meter0)
  if (inherits(res, "error")) {
    # R's message is "reached elapsed time limit" (translated in non-English locales, hence also the elapsed check)
    timed_out <- grepl("elapsed time limit", conditionMessage(res), fixed = TRUE) || secs >= COMPETITOR_TIMEOUT_SECS
    message(sprintf("competitor %s (%s) %s after %.0f s: %s", pkg, type, if (timed_out) "timed out" else "failed",
      secs, conditionMessage(res)))
    return(list(error = conditionMessage(res), timed_out = timed_out))
  }
  model_mb <- model_sizes(pkg, res$model)
  res$model <- NULL
  list(result = res, secs = secs, meter = meter, model_mb = model_mb)
}

# The resource metrics of one fit, suffixed _<key> (NA ones left out); model_mb is model_sizes()'s named vector
resource_metrics <- function(secs, meter, model_mb, key) {
  v <- c(secs = secs, cpu = meter$cpu, model_mb)
  v <- v[is.finite(v)]
  as.list(setNames(v, paste0(names(v), "_", key)))
}

# The metrics recorded for a failed fit: error_<key> always, and timeout_<key> when it hit the time limit
competitor_failure <- function(r, key) {
  out <- list()
  out[[paste0("error_", key)]] <- 1
  if (isTRUE(r$timed_out)) out[[paste0("timeout_", key)]] <- 1
  out
}

# The intervals are the quantiles of the draws. stochtree is the only package here with its own function for the credible
# interval, computeBARTPosteriorInterval(), which gives the same numbers (checked to 1e-14).
intervals_from <- function(res, seed) {
  if (!is.null(res$f_draws)) {
    q <- function(M) t(apply(M, 1, quantile, probs = c(0.025, 0.975), names = FALSE))
    ci <- q(res$f_draws)
    pi <- NULL
    if (!is.null(res$sigma) && length(res$sigma) == ncol(res$f_draws)) {
      set.seed(seed)
      noise <- matrix(rnorm(length(res$f_draws)), nrow(res$f_draws)) * rep(res$sigma, each = nrow(res$f_draws))
      pi <- q(res$f_draws + noise)
    }
    list(ci = ci, pi = pi)
  } else list(ci = res$ci, pi = res$pi)
}

# ---- between-chain convergence (reported only) ---------------------------------------------------------------
# Rank-normalised split R-hat and bulk ESS (Vehtari et al. 2021) and the Geweke (1992) z-score of each chain (first
# 10% of its draws against its last 50%) from the draws of any package, computed by bartMachine's own implementation
# (the internal convergence_stats() and the Geweke z-scores, which bart_machine_convergence_diagnostics() uses, so every
# package is measured the same way) at CONV_TEST_ROWS evenly spaced test rows, and for sigma^2. The Geweke quantity
# of one series is its largest |z| over the chains.
# f_draws: n_test x S draws (of f, or of the probit sum of trees for classification); chain: length S; sigma: length S
# or NULL. The quantities are named as run_study.R's bartMachine_test_convergence() names bartMachine's.
if (!exists("CONV_TEST_ROWS")) CONV_TEST_ROWS <- 20L
conv_test_rows <- function(n_test) unique(round(seq(1, n_test, length.out = min(CONV_TEST_ROWS, n_test))))
draws_by_chain <- function(v, chain) {
  ids <- sort(unique(chain))
  len <- min(tabulate(match(chain, ids)))  # equal-length chains (they are, except a short last chain)
  vapply(ids, function(c) v[chain == c][seq_len(len)], numeric(len))
}
# largest |Geweke z| over the chains (columns) of one series; NA when it is undefined (e.g. a constant chain)
# bartMachine 1.4.5 has geweke_z_chains(); from 2.0 the z-scores are rows 4 on of bart_convergence_cpp() (one per
# chain; rows 1 to 3 are R-hat and the bulk and tail ESS, as convergence_stats() returns them)
geweke_z_of <- function(chains) {
  ns <- asNamespace("bartMachine")
  if (exists("geweke_z_chains", envir = ns, inherits = FALSE)) return(get("geweke_z_chains", envir = ns)(chains))
  get("bart_convergence_cpp", envir = ns)(list(as.matrix(chains) + 0), 0.1, 0.5)[-(1:3), 1]
}
geweke_max_abs <- function(chains) {
  z <- geweke_z_of(chains)
  if (all(is.na(z))) NA_real_ else max(abs(z), na.rm = TRUE)
}
# over the test rows: the median of the largest |z| and the share of rows whose largest |z| is above 1.96
geweke_summary <- function(gz) list(geweke_f_test_median = median(gz, na.rm = TRUE),
  share_f_test_geweke_over_1.96 = mean(gz > 1.96, na.rm = TRUE))
convergence_from_draws <- function(f_draws, chain, sigma = NULL) {
  if (is.null(f_draws) || is.null(chain) || length(chain) != ncol(f_draws)) return(list())
  tryCatch({
    stats_of <- get("convergence_stats", envir = asNamespace("bartMachine"))
    rows <- conv_test_rows(nrow(f_draws))
    fs <- t(vapply(rows, function(i) stats_of(draws_by_chain(f_draws[i, ], chain)), numeric(3)))
    gz <- vapply(rows, function(i) geweke_max_abs(draws_by_chain(f_draws[i, ], chain)), numeric(1))
    out <- c(list(rhat_f_test_median = median(fs[, "rhat"], na.rm = TRUE),
      share_f_test_rhat_over_1.01 = mean(fs[, "rhat"] > 1.01, na.rm = TRUE),
      ess_bulk_f_test_median = median(fs[, "ess_bulk"], na.rm = TRUE)), geweke_summary(gz))
    if (!is.null(sigma) && length(sigma) == length(chain)) {
      s <- stats_of(draws_by_chain(sigma^2, chain))
      out$rhat_sigsq <- s[["rhat"]]
      out$ess_bulk_sigsq <- s[["ess_bulk"]]
      out$geweke_sigsq <- geweke_max_abs(draws_by_chain(sigma^2, chain))
    }
    out
  }, error = function(e) { message("convergence of competitor draws failed: ", conditionMessage(e)); list() })
}
suffixed <- function(metrics, key) if (length(metrics)) setNames(metrics, paste0(names(metrics), "_", key)) else list()

# Regression metrics for every installed competitor (names suffixed _<pkg>, lower case).
# truth: f(X_test) in simulations (rmse_f_*, cov_ci_f_*), NULL on real data (rmse_*, no credible-interval coverage).
# rel_rmse_<pkg> = bartMachine / package uses bartMachineMatched's RMSE on the same split (it runs first), so the ratio
# compares the same model; rmse_bart_machine (bartMachine at its defaults) is used only when bartMachineMatched is not run.
competitor_regression <- function(X, y, X_test, y_test, seed, cores, rmse_bart_machine, truth = NULL,
                                  packages = COMPETITORS, probe = FALSE) {
  d <- numeric_design(X, X_test)
  y <- as.numeric(y)  # BayesTree refuses an integer response
  target <- if (is.null(truth)) y_test else truth
  # with bartMachineMatched in packages, a failure of it leaves the other ratios out rather than mixing models
  rmse_ref <- if ("bartMachineMatched" %in% packages) NA_real_ else rmse_bart_machine
  out <- list()
  for (pkg in packages) {
    if (!competitor_available(pkg)) next
    key <- tolower(pkg)
    r <- run_competitor(pkg, d$train, y, d$test, seed, "regression", cores)
    if (!is.null(r$error)) { out <- c(out, competitor_failure(r, key)); next }
    res <- r$result
    rmse <- sqrt(mean((res$pred - target)^2))
    out[[paste0(if (is.null(truth)) "rmse_" else "rmse_f_", key)]] <- rmse
    if (pkg == "bartMachineMatched") rmse_ref <- rmse
    else out[[paste0("rel_rmse_", key)]] <- rmse_ref / rmse
    iv <- intervals_from(res, seed)
    if (!is.null(truth) && !is.null(iv$ci)) out[[paste0("cov_ci_f_", key)]] <- mean(truth >= iv$ci[, 1] & truth <= iv$ci[, 2])
    if (!is.null(iv$ci)) out[[paste0("width_ci_", key)]] <- mean(iv$ci[, 2] - iv$ci[, 1])
    if (!is.null(iv$pi)) {
      out[[paste0("cov_pi_y_", key)]] <- mean(y_test >= iv$pi[, 1] & y_test <= iv$pi[, 2])
      out[[paste0("width_pi_", key)]] <- mean(iv$pi[, 2] - iv$pi[, 1])
    }
    out <- c(out, suffixed(convergence_from_draws(res$f_draws, res$chain, res$sigma), key))
    out <- c(out, suffixed(res$extra, key))  # adapter-specific extras (only the alpha_cvs variant has any)
    out <- c(out, resource_metrics(r$secs, r$meter, r$model_mb, key))
    if (probe) out <- c(out, probe_metrics(mem_probe(pkg, d$train, y, d$test, seed, "regression", cores), key))
  }
  out
}

# Classification metrics (brier_*, log_loss_*, ece_*, secs_*) for every installed competitor; y01 0/1 integer.
# p_true: P(y = 1 | X_test) in simulations, for the 95% credible interval of it (cov_ci_p_*, width_ci_p_*)
competitor_classification <- function(X, y01, X_test, y_test01, seed, cores, packages = COMPETITORS, p_true = NULL,
                                      probe = FALSE) {
  d <- numeric_design(X, X_test)
  clip <- function(p) pmin(pmax(p, 1e-6), 1 - 1e-6)
  out <- list()
  for (pkg in packages) {
    if (!competitor_available(pkg)) next
    key <- tolower(pkg)
    r <- run_competitor(pkg, d$train, as.integer(as.character(y01)), d$test, seed, "classification", cores)
    if (!is.null(r$error)) { out <- c(out, competitor_failure(r, key)); next }
    p <- as.vector(r$result$prob)
    bins <- cut(p, seq(0, 1, by = 0.1), include.lowest = TRUE)
    out[[paste0("brier_", key)]] <- mean((p - y_test01)^2)
    out[[paste0("log_loss_", key)]] <- -mean(y_test01 * log(clip(p)) + (1 - y_test01) * log(1 - clip(p)))
    out[[paste0("ece_", key)]] <- sum(tapply(seq_along(y_test01), bins,
      function(i) length(i) * abs(mean(y_test01[i]) - mean(p[i]))), na.rm = TRUE) / length(y_test01)
    if (!is.null(p_true) && !is.null(r$result$latent)) {
      ci <- pnorm(t(apply(r$result$latent, 1, quantile, probs = c(0.025, 0.975), names = FALSE)))
      out[[paste0("cov_ci_p_", key)]] <- mean(p_true >= ci[, 1] & p_true <= ci[, 2])
      out[[paste0("width_ci_p_", key)]] <- mean(ci[, 2] - ci[, 1])
    }
    out <- c(out, suffixed(convergence_from_draws(r$result$latent, r$result$chain), key))
    out <- c(out, suffixed(r$result$extra, key))  # adapter-specific extras (only the alpha_cvs variant has any)
    out <- c(out, resource_metrics(r$secs, r$meter, r$model_mb, key))
    if (probe) out <- c(out, probe_metrics(mem_probe(pkg, d$train, as.integer(as.character(y01)), d$test, seed,
      "classification", cores), key))
  }
  out
}

# Which competitors run in a given study component. Not in sbc or the downloaded collections (bench-ctr23-*,
# bench-pmlb-*: 70+ datasets x 10 folds would multiply those shards' time several-fold). Combinations measured to be
# prohibitively slow on a 4-core CI runner can be left out in COMPETITOR_EXCLUDED (none currently are).
COMPETITOR_COMPONENTS <- c("sim-friedman", "sim-linear", "sim-step", "sim-sparse", "sim-correlated", "sim-highdim",
  "sim-hetero", "sim-heavytail", "bench-small", "bench-large", "bench-highdim", "bench-missing", "bench-letters")
COMPETITOR_EXCLUDED <- list()  # component = character vector of packages to skip there
# Cross-validation folds (of 10) the competitors run on, per component; all folds unless listed
COMPETITOR_MAX_FOLDS <- c("bench-small" = 5L, "bench-large" = 3L, "bench-letters" = 5L)
competitor_folds_for <- function(component) {
  if (component %in% names(COMPETITOR_MAX_FOLDS)) COMPETITOR_MAX_FOLDS[[component]] else .Machine$integer.max
}
competitors_for <- function(component, packages = COMPETITORS) {
  if (!component %in% COMPETITOR_COMPONENTS) return(character())
  setdiff(packages, COMPETITOR_EXCLUDED[[component]])
}
