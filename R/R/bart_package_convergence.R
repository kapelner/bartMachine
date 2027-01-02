## Between-chain convergence diagnostics: rank-normalised split R-hat and bulk / tail effective sample size
## (Vehtari, Gelman, Simpson, Carpenter and Buerkner, 2021) and Geweke's z-scores. Computed in C++ (src/bart_diagnostics.h).

#' Convergence Diagnostics Across MCMC Chains (R-hat and Effective Sample Size)
#'
#' @description
#' Compares the MCMC (Gibbs) chains of a BART model by the rank-normalised split \eqn{\hat{R}}{R-hat} and the bulk and
#' tail effective sample sizes (ESS) of Vehtari et al. (2021) for several quantities: \eqn{\sigma^2}
#' (regression only), the number of leaves of the sum of trees at each Gibbs sweep, the variance of random intercepts, and the posterior draws of
#' \eqn{f(x)} at a sample of training rows. Values of \eqn{\hat{R}}{R-hat} above \code{rhat_threshold} (1.01 by default,
#' as recommended by Vehtari et al.) are flagged. It also reports the Geweke (1992) z-score of each chain for the same
#' quantities.
#'
#' @details
#' For each quantity the draws kept after burn-in are arranged as one column per chain. Then, as in Vehtari et al.
#' (2021):
#' \itemize{
#'   \item each chain is split into halves (the middle draw is dropped if a chain has an odd length), so that a trend
#'     within a chain also shows up, and with one chain the two halves are still compared;
#'   \item the draws are rank-normalised: the fractional (average) ranks \eqn{r} of all draws pooled are mapped to
#'     \eqn{\Phi^{-1}((r - 3/8) / (S + 1/4))}, where \eqn{S} is the number of draws;
#'   \item \eqn{\hat{R}}{R-hat} is the larger of the bulk \eqn{\hat{R}}{R-hat} (the classic potential scale reduction
#'     factor of the rank-normalised split chains) and the tail \eqn{\hat{R}}{R-hat} (the same for the folded draws
#'     \eqn{|\theta - \mathrm{median}(\theta)|}), so that it detects chains that differ in location or in scale;
#'   \item the bulk ESS is the ESS of the rank-normalised split chains, with autocorrelations computed by FFT and
#'     truncated by Geyer's initial monotone sequence; the tail ESS is the smaller of the ESS of the indicators of
#'     being below the 5\% and the 95\% quantiles.
#' }
#' The numbers agree with \code{posterior::rhat}, \code{posterior::ess_bulk} and \code{posterior::ess_tail} (posterior
#' 1.8.0 or later, which counts the draws at or above the 95\% quantile for the tail ESS). A
#' bulk and tail ESS of at least 100 per chain (400 for 4 chains) is the usual target (Vehtari et al., 2021).
#'
#' The quantities:
#' \describe{
#'   \item{\code{sigsq}}{The draws of \eqn{\sigma^2} (regression only). They are a constant for a model with \code{heteroskedastic = TRUE} (see \code{\link{get_sigsqs}}), so its values are \code{NA}, and the printed line says why: look at \eqn{f(x)}.}
#'   \item{\code{k}}{The draws of \code{k}, if the model was built with \code{sample_k = TRUE}.}
#'   \item{\code{num_leaves}}{The total number of leaves over the \code{num_trees} trees at each Gibbs sweep, a
#'     summary of the size of the sum of trees.}
#'   \item{\code{tau_sq}}{The draws of \eqn{\tau^2}, the variance between the groups of \code{random_intercepts}, if the model has them. With many
#'     small groups that differ little it mixes slowly, which hardly matters for \eqn{f(x)}: look at its ESS before using its interval.}
#'   \item{\code{f(x_i)}}{The posterior draws of \eqn{f(x_i)} at \code{num_rows} training rows \eqn{i}. For
#'     regression these are on the scale of the response. For classification they are on the latent probit scale,
#'     \eqn{\Phi^{-1}(\hat{p})}{qnorm(p_hat)} (the sum of trees), where the draws are closest to normal; the
#'     probabilities are clamped to \eqn{[10^{-15}, 1 - 10^{-15}]} first. (The bulk \eqn{\hat{R}}{R-hat} and both ESS
#'     are the same on either scale since they only depend on ranks.)}
#' }
#'
#' Chain lengths: each chain runs \code{num_samples / num_chains} iterations after burn-in, rounded
#' up. When \code{num_samples} is not a multiple of the number of chains, the model keeps only the
#' first \code{num_samples} of the pooled draws, so the trees kept from the last chain are cut short.
#' \eqn{\sigma^2} and the number of leaves are available for every kept iteration of every chain, so they are compared over
#' the full, equal-length chains. For \eqn{f(x_i)} and \eqn{\tau^2}, whose draws are kept with the trees, all chains are cut to the
#' length of the last chain if it has at least half the draws of the others; otherwise the last chain is left out.
#' The chains and the number of draws per chain used are part of the result.
#'
#' Thinning: with \code{thin = k} in \code{\link{bartMachine}}, every quantity is computed from the kept draws only (the
#' last of every \code{k} sweeps after burn-in), so \eqn{\sigma^2}, the number of leaves and \eqn{f(x_i)} are all
#' compared over the same draws and their \eqn{\hat{R}}{R-hat}, ESS and Geweke z-scores are comparable. (The record of
#' every sweep of \eqn{\sigma^2} is still available from \code{get_sigsqs(after_burn_in = FALSE)}.) As successive BART
#' draws are strongly autocorrelated, thinning usually lowers \eqn{\hat{R}}{R-hat} and raises the ESS for the same number of
#' kept draws, at about \code{k} times the post burn-in sampling time.
#'
#' BART chains mix slowly, so do not be surprised by \eqn{\hat{R}}{R-hat} values above 1.01 at the default chain
#' lengths: on the Friedman function (\eqn{n = 300}, noise standard deviation 1, 4 chains), the R-hat of
#' \eqn{\sigma^2} stayed between 1.06 and 1.15 even with 1000 burn-in iterations and 5000 draws per chain, and dbarts
#' gave similar values. More burn-in and more draws per chain (or more noise in the data) bring it down, as does thinning
#' (\code{thin} in \code{\link{bartMachine}}), which lets each chain run more sweeps for the same number of kept draws.
#' That can make the predictions better or worse. \eqn{\sigma^2} drifts down for 10,000 and more iterations, and the posterior that the chains
#' then reach fits the data more closely, noise included. In the package's study of regression with the defaults (calibration/stationary_prior/ in
#' its repository), 20,000 burn-in iterations instead of 250 raised the RMSE of \eqn{f} by 3\% over simulated functions (by 17\% on the Friedman
#' function with \eqn{n = 1000}) and lowered the test RMSE by 7\% on average over 48 real data sets, but by 0.5\% in the median: a minority
#' with little noise gained much. The coverage of 95\% prediction intervals fell from 0.96 to 0.94 and from 0.95 to 0.94.
#' So a large \eqn{\hat{R}}{R-hat}, of \eqn{\sigma^2} above all, is no reason by itself to lengthen the burn-in. Look at the
#' \eqn{\hat{R}}{R-hat} of \eqn{f(x)}, and compare settings by their error on held-out data (\code{\link{k_fold_cv}}, or \code{new_data} and
#' \code{new_y} of \code{\link{summary.bartMachine}}).
#'
#' Which values are usual, and when to worry: in the package's calibration study (\code{calibration/REPORT.md}; 4 chains of the default lengths) the
#' largest \eqn{\hat{R}}{R-hat} of a fit, over \eqn{\sigma^2}, the number of leaves and \eqn{f(x)}, was 1.8 and 1.3 in the median over two collections of
#' regression data sets and 1.15 for binary classification, and no regression fit was at 1.01 or below in all. No value separates good fits from bad
#' ones; rules that stop at a value did not predict better (\code{calibration/auto_burn_in}), and comparing chains from two kinds of starts did not help
#' (\code{calibration/two_starts}). Worry if the predictions you report, or the held-out error, change noticeably with the \code{seed}. Then use more
#' chains (\code{num_chains = 8}; see ``Number of chains'' in \code{\link{bartMachine}}) or more draws, and a longer burn-in only if the held-out error
#' falls, as it does on some data with little noise.
#'
#' Caveat: by default (\code{dispersed_starts = FALSE} in \code{\link{bartMachine}}) every chain starts from the same
#' state, \code{num_trees} stumps with leaves at zero (only \eqn{\sigma^2} starts from a draw from its prior). Chains
#' that start at the same place can agree with each other and still all be biased by the start, so an
#' \eqn{\hat{R}}{R-hat} near 1 is weaker evidence of convergence than it seems. In the package's study on the
#' calibration datasets (calibration/investigate_dispersed_starts/), chains started from stumps forgot their start
#' within about 25 iterations, \eqn{\hat{R}}{R-hat} flagged every regression fit at the default chain lengths with
#' either start, and \code{dispersed_starts = TRUE} did not make non-convergence more visible: it raised
#' \eqn{\hat{R}}{R-hat} in about half the fits and lowered it in the rest.
#' Also, \eqn{\hat{R}}{R-hat} can only compare chains: with one chain (\code{num_chains = 1}, or one core and no
#' \code{num_chains}), only the two halves of that chain are compared.
#'
#' Geweke (1992) diagnostic: unlike \eqn{\hat{R}}{R-hat}, which compares chains with each other, the Geweke test looks
#' within one chain: it compares the mean of the first \code{geweke_frac1} (10\%) of the chain's draws with the mean of
#' the last \code{geweke_frac2} (50\%), \eqn{z = (\bar{\theta}_A - \bar{\theta}_B) / \sqrt{\hat{S}_A(0) / n_A +
#' \hat{S}_B(0) / n_B}}{z = (mean_A - mean_B) / sqrt(S_A(0) / n_A + S_B(0) / n_B)}, where \eqn{\hat{S}(0)}{S(0)} is the
#' spectral density at frequency zero of a segment, estimated from an autoregressive model whose order is chosen by
#' AIC. If the chain is stationary, \eqn{z} is approximately standard normal, so a large \eqn{|z|} suggests that the
#' early draws are still drifting (too short a burn-in). It works with one chain, and it does not need the chains to
#' start from different states. The segments and the spectral density follow \code{coda::geweke.diag} and
#' \code{coda::spectrum0.ar}, and the z-scores agree with them. The z-score is computed for each chain (for
#' \eqn{f(x_i)}, each chain used); the largest \eqn{|z|} over the chains is reported and flagged above
#' \code{geweke_z_threshold}. Multiple testing: with 1.96 each stationary chain of each quantity is flagged with
#' probability about 5\% (so the largest \eqn{|z|} of 4 independent stationary chains exceeds it about 19\% of the
#' time), and with many chains and quantities (50 rows by default) some flags occur by chance; look at how many
#' quantities are flagged and by how much rather than at any one flag. With few, strongly autocorrelated draws in the
#' first segment, the AR estimate of \eqn{\hat{S}(0)}{S(0)} can be too small and \eqn{|z|} too large.
#'
#' @param bart_machine An object of class ``bartMachine''.
#' @param num_rows The number of training rows at which the posterior draws of \eqn{f(x)} are checked. The rows are
#'   evenly spaced over the training data (rows \code{round(seq(1, n, length.out = num_rows))}), so they are the
#'   same every time and the random number generator is not used. Default 50; use 0 to skip this (it is the only
#'   part that evaluates the trees).
#' @param rows Optional: the indices of the training rows to check, instead of \code{num_rows} evenly spaced rows.
#' @param rhat_threshold \eqn{\hat{R}}{R-hat} values above this are flagged. Default 1.01.
#' @param geweke_frac1 The fraction of each chain's draws at its start used by the Geweke test. Default 0.1.
#' @param geweke_frac2 The fraction of each chain's draws at its end used by the Geweke test. Default 0.5.
#'   \code{geweke_frac1 + geweke_frac2} must not exceed 1.
#' @param geweke_z_threshold Quantities whose largest Geweke \eqn{|z|} over the chains is above this are flagged.
#'   Default 1.96 (a two-sided test at the 5\% level for each chain; see the multiple testing caveat in Details).
#' @param verbose If \code{TRUE}, prints the diagnostics.
#'
#' @return
#' An object of class ``bartMachine_convergence'', a list with
#'   \item{diagnostics}{A data frame with one row per quantity (\code{quantity}, and \code{row} for \eqn{f(x_i)}),
#'     with columns \code{rhat}, \code{ess_bulk}, \code{ess_tail}, \code{flag} (\code{rhat > rhat_threshold}),
#'     \code{geweke_z_max} (the largest Geweke \eqn{|z|} over the chains) and \code{geweke_flag}
#'     (\code{geweke_z_max > geweke_z_threshold}). The values are \code{NA} when a chain has fewer than 4 draws or a
#'     quantity does not vary.}
#'   \item{max_rhat}{The largest \eqn{\hat{R}}{R-hat}.}
#'   \item{converged}{\code{TRUE} if no \eqn{\hat{R}}{R-hat} is above \code{rhat_threshold}.}
#'   \item{num_chains}{The number of chains of the model.}
#'   \item{draws_per_chain}{The number of draws per chain used for \eqn{\sigma^2} and the number of leaves (kept draws).}
#'   \item{thin}{The thinning of the model's chains (see \code{thin} in \code{\link{bartMachine}}).}
#'   \item{draws_per_chain_f}{The number of draws per chain used for \eqn{f(x_i)}.}
#'   \item{chains_f}{The chains used for \eqn{f(x_i)}.}
#'   \item{rows}{The training rows checked.}
#'   \item{geweke_z}{The Geweke z-scores, a matrix with one row per quantity (as in \code{diagnostics}) and one column
#'     per chain (\code{NA} for a chain not used for \eqn{f(x_i)}).}
#'   \item{geweke_frac, geweke_z_threshold}{\code{c(geweke_frac1, geweke_frac2)} and the Geweke threshold.}
#'   \item{rhat_threshold, dispersed_starts, pred_type, f_scale}{The threshold, whether the chains started from
#'     trees drawn from the prior, ``regression'' or ``classification'' and the scale of \eqn{f(x_i)}.}
#'   \item{censored}{Whether the response is censored: such a model has no held-out error to compare settings by.}
#'   \item{heteroskedastic}{Whether the model is heteroskedastic, so that \eqn{\sigma^2} is a constant.}
#'   \item{k_fold_cv}{Whether \code{\link{k_fold_cv}} supports such a model. It does not with \code{linear_covariates},
#'     \code{random_intercepts}, \code{nonparametric_errors = TRUE} or a censored response, unless the response is ordinal.}
#' It is printed by its \code{print} method.
#'
#' @references
#' Aki Vehtari, Andrew Gelman, Daniel Simpson, Bob Carpenter and Paul-Christian Buerkner (2021). Rank-normalization,
#' folding, and localization: an improved R-hat for assessing convergence of MCMC (with discussion). Bayesian
#' Analysis, 16(2), 667-718. doi:10.1214/20-BA1221
#'
#' John Geweke (1992). Evaluating the accuracy of sampling-based approaches to the calculation of posterior moments. In
#' J. M. Bernardo, J. O. Berger, A. P. Dawid and A. F. M. Smith (eds.), Bayesian Statistics 4, Oxford University Press,
#' 169-193.
#'
#' @seealso
#' \code{\link{plot_convergence_diagnostics}}, \code{\link{bartMachine}} (\code{num_chains}, \code{dispersed_starts}, \code{thin}),
#' \code{\link{bartMachine_multiclass}}
#'
#' @author
#' Adam Kapelner
#'
#' @examples
#' \dontrun{
#' #generate Friedman data
#' set.seed(11)
#' n  = 200
#' p = 5
#' X = data.frame(matrix(runif(n * p), ncol = p))
#' y = 10 * sin(pi* X[ ,1] * X[,2]) +20 * (X[,3] -.5)^2 + 10 * X[ ,4] + 5 * X[,5] + rnorm(n)
#'
#' ##build a BART model with four chains, each started from trees drawn from the prior
#' bart_machine = bartMachine(X, y, num_chains = 4, dispersed_starts = TRUE, seed = 11)
#'
#' ##R-hat and effective sample sizes
#' bart_machine_convergence_diagnostics(bart_machine)
#' }
#' @export
bart_machine_convergence_diagnostics = function(bart_machine, num_rows = 50, rows = NULL, rhat_threshold = 1.01,
		geweke_frac1 = 0.1, geweke_frac2 = 0.5, geweke_z_threshold = 1.96, verbose = TRUE){
	assert_class(bart_machine, "bartMachine")
	assert_count(num_rows)
	assert_integerish(rows, lower = 1, upper = bart_machine$n, any.missing = FALSE, min.len = 1, null.ok = TRUE)
	assert_number(rhat_threshold, lower = 1, finite = TRUE)
	assert_number(geweke_frac1, lower = 0, upper = 1)
	assert_number(geweke_frac2, lower = 0, upper = 1)
	if (geweke_frac1 <= 0 || geweke_frac2 <= 0){
		stop("geweke_frac1 and geweke_frac2 must be positive")
	}
	if (geweke_frac1 + geweke_frac2 > 1){
		stop("geweke_frac1 + geweke_frac2 must not exceed 1 (the first and last segments would overlap)")
	}
	assert_number(geweke_z_threshold, lower = 0, finite = TRUE)
	assert_flag(verbose)

	check_model(bart_machine, multiclass_ok = TRUE)
	multiclass = identical(bart_machine$pred_type, "multiclass")
	if (multiclass && is.null(bart_machine$fit$num_leaves)){
		stop("This multiclass model has no record of its chains (it was loaded from a file): refit it to check convergence.", call. = FALSE)
	}

	num_chains = bart_machine_get_num_chains(bart_machine)
	#the diagnostics of some quantities, given as iterations x chains matrices, whose chains are the chain_ids of the model
	diagnose = function(draws, chain_ids) diagnose_draws(draws, chain_ids, num_chains, geweke_frac1, geweke_frac2)

	f_layout = kept_draws_chain_layout(bart_machine)
	#an imported model's chains are cut as those of f(x) are
	chain_ids = if (isTRUE(bart_machine$imported)) f_layout$chains else seq_len(num_chains)

	#sigma^2 and the number of leaves: every chain's full share of the kept post burn-in iterations (with thinning, the
	#kept sweeps only, as for f(x_i) below)
	if (is.null(rows)){
		if (num_rows > 0){
			need_training_data(bart_machine, "The check of f(x) at training rows (use num_rows = 0 to leave it out)")
		}
		rows = convergence_rows(bart_machine$n, num_rows)
	}
	rows = as.integer(rows)
	if (multiclass){ #the leaves of every forest, and the probability of every class at the rows (bart_package_multiclass.R)
		if (length(rows) > 0){
			need_training_data(bart_machine, "The check of the class probabilities at training rows (use num_rows = 0 to leave it out)")
		}
		mq = convergence_quantities_multiclass(bart_machine, rows)
		found = diagnose(mq$leaves, chain_ids)
		labels = names(mq$leaves)
		row_ids = rep(NA_integer_, length(labels))
		if (length(mq$probs) > 0){
			of_f = diagnose(mq$probs, f_layout$chains)
			found = list(stats = rbind(found$stats, of_f$stats), geweke_z = rbind(found$geweke_z, of_f$geweke_z))
			labels = c(labels, names(mq$probs))
			row_ids = c(row_ids, mq$prob_rows)
		}
		draws_per_chain = nrow(mq$leaves[[1]])
		rows_done = TRUE
	} else {
		rows_done = FALSE
	}
	leaves_chains = if (multiclass) NULL else get_num_leaves_by_chain(bart_machine)
	if (!multiclass) draws_per_chain = nrow(leaves_chains)
	quantities = if (multiclass) NULL else c(if (bart_machine$pred_type == "regression") list(sigsq = get_sigsqs_by_chain(bart_machine)),
			if (!is.null(bart_machine$fit$ks)) list(k = after_burn_in_by_chain(bart_machine, bart_machine$fit$ks)), list(num_leaves = leaves_chains))
	if (!multiclass){
		labels = names(quantities)
		row_ids = rep(NA_integer_, length(quantities))
		found = diagnose(quantities, chain_ids)
		if (!is.null(bart_machine$additions$group)){ #the variance between the groups of random intercepts: the kept draws, in the chains used for f(x_i)
			of_tau = diagnose(list(tau_sq = kept_draws_to_chains(get_linear_part(bart_machine)$tau_sq, f_layout)), f_layout$chains)
			found = list(stats = rbind(found$stats, of_tau$stats), geweke_z = rbind(found$geweke_z, of_tau$geweke_z))
			labels = c(labels, "tau_sq")
			row_ids = c(row_ids, NA_integer_)
		}
	}

	#f(x_i) at a sample of training rows: computed from the kept trees
	if (length(rows) > 0 && !rows_done){
		need_training_data(bart_machine, "The check of f(x) at training rows (use num_rows = 0 to leave it out)")
		of_f = diagnose_f(bart_machine, rows, f_layout, geweke_frac1, geweke_frac2)
		found = list(stats = rbind(found$stats, of_f$stats), geweke_z = rbind(found$geweke_z, of_f$geweke_z))
		labels = c(labels, paste0("f(x_", rows, ")"))
		row_ids = c(row_ids, rows)
	}

	stats = found$stats
	colnames(stats) = c("rhat", "ess_bulk", "ess_tail")
	geweke_z = found$geweke_z
	dimnames(geweke_z) = list(labels, paste0("chain_", seq_len(num_chains)))
	geweke_z_max = apply(abs(geweke_z), 1, function(z) if (all(is.na(z))) NA_real_ else max(z, na.rm = TRUE))
	diagnostics = data.frame(
		quantity = labels,
		row = row_ids,
		rhat = stats[, "rhat"],
		ess_bulk = stats[, "ess_bulk"],
		ess_tail = stats[, "ess_tail"],
		flag = !is.na(stats[, "rhat"]) & stats[, "rhat"] > rhat_threshold,
		geweke_z_max = unname(geweke_z_max),
		geweke_flag = unname(!is.na(geweke_z_max) & geweke_z_max > geweke_z_threshold),
		stringsAsFactors = FALSE
	)
	rownames(diagnostics) = NULL
	max_rhat = if (all(is.na(diagnostics$rhat))) NA_real_ else max(diagnostics$rhat, na.rm = TRUE)

	result = structure(list(
		diagnostics = diagnostics,
		max_rhat = max_rhat,
		converged = if (is.na(max_rhat)) NA else !any(diagnostics$flag),
		num_chains = num_chains,
		draws_per_chain = draws_per_chain,
		draws_per_chain_f = f_layout$length,
		chains_f = f_layout$chains,
		rows = rows,
		rhat_threshold = rhat_threshold,
		geweke_z = geweke_z,
		geweke_frac = c(geweke_frac1, geweke_frac2),
		geweke_z_threshold = geweke_z_threshold,
		dispersed_starts = isTRUE(bart_machine$dispersed_starts),
		thin = bart_machine_get_thin(bart_machine),
		pred_type = bart_machine$pred_type,
		censored = has_censored_response(bart_machine),
		heteroskedastic = isTRUE(bart_machine$additions$heteroskedastic),
		k_fold_cv = supports_k_fold_cv(bart_machine),
		f_scale = if (multiclass) "class probabilities" else if (bart_machine$pred_type == "classification") "latent (probit)" else if (models_log_response(bart_machine)) "log response" else "response"
	), class = "bartMachine_convergence")
	if (verbose){
		print(result)
	}
	invisible(result)
}

#' Print Convergence Diagnostics
#'
#' @description
#' Prints the result of \code{\link{bart_machine_convergence_diagnostics}}: \eqn{\hat{R}}{R-hat}, bulk ESS and tail
#' ESS for \eqn{\sigma^2} and the number of leaves, a summary over the training rows checked, the rows whose
#' \eqn{\hat{R}}{R-hat} is above the threshold, and the largest Geweke \eqn{|z|} over the chains with the number of
#' quantities flagged.
#' @param x An object of class ``bartMachine_convergence''.
#' @param max_rows_shown The largest number of flagged rows to list. Default 10.
#' @param ... Parameters that are ignored.
#'
#' @return
#' \code{x}, invisibly.
#'
#' @seealso
#' \code{\link{bart_machine_convergence_diagnostics}}
#'
#' @export
print.bartMachine_convergence = function(x, max_rows_shown = 10, ...){
	assert_count(max_rows_shown)
	d = x$diagnostics
	thr = x$rhat_threshold
	cat("bartMachine convergence diagnostics (rank-normalised split R-hat, bulk / tail ESS; Vehtari et al. 2021)\n")
	cat(x$num_chains, ifelse(x$num_chains == 1, "chain", "chains"), "of", x$draws_per_chain, "post burn-in draws each,",
		if (isTRUE(x$thin > 1)) paste0("thinned (1 of every ", x$thin, " sweeps kept),") else NULL,
		ifelse(x$dispersed_starts, "started from trees drawn from the prior\n", "all started from stumps\n"))
	if (x$num_chains == 1){
		cat("Only one chain: R-hat compares the two halves of the chain only.\n")
	}
	has_geweke = !is.null(d$geweke_z_max) #results from before the Geweke diagnostic was added have no such column
	gthr = x$geweke_z_threshold
	fmt_row = function(name, r){
		cat(sprintf("  %-12s R-hat %7s  ESS bulk %7s  ESS tail %7s%s%s\n", name, fmt_num(r$rhat, 3), fmt_num(r$ess_bulk, 0), fmt_num(r$ess_tail, 0),
			if (has_geweke) sprintf("  Geweke max|z| %5s", fmt_num(r$geweke_z_max, 2)) else "",
			paste0(ifelse(isTRUE(r$flag), sprintf("  <-- R-hat > %s", thr), ""),
				ifelse(has_geweke && isTRUE(r$geweke_flag), sprintf("  <-- Geweke |z| > %s", gthr), ""),
				if (name == "sigsq" && isTRUE(x$heteroskedastic)) "  (a constant here: the noise of this model is s(x))" else "")))
	}
	for (q in c("sigsq", "k", "num_leaves", grep("^num_leaves\\[", d$quantity, value = TRUE), "tau_sq")){ #a multiclass model: the leaves of each forest
		if (q %in% d$quantity){
			fmt_row(q, d[d$quantity == q, ])
		}
	}
	f = d[!is.na(d$row), , drop = FALSE]
	if (nrow(f) > 0){
		cat(sprintf(if (identical(x$pred_type, "multiclass")) "  probabilities at %d (row, class) pairs (%s; %d chain%s of %d draws):\n" else "  f(x) at %d training rows (%s scale; %d chain%s of %d draws):\n", nrow(f), x$f_scale, length(x$chains_f),
			ifelse(length(x$chains_f) == 1, "", "s"), x$draws_per_chain_f))
		if (all(is.na(f$rhat))){
			cat("    not available (too few draws per chain)\n")
		} else {
			cat(sprintf("    R-hat: median %s, max %s;  ESS bulk: min %s;  ESS tail: min %s\n",
				fmt_num(median(f$rhat, na.rm = TRUE), 3), fmt_num(max(f$rhat, na.rm = TRUE), 3),
				fmt_num(min(f$ess_bulk, na.rm = TRUE), 0), fmt_num(min(f$ess_tail, na.rm = TRUE), 0)))
			num_flagged = sum(f$flag) #same bits: a count of logicals
			cat(sprintf("    %d of %d rows with R-hat > %s", num_flagged, nrow(f), thr))
			if (num_flagged > 0){
				flagged = f[f$flag, , drop = FALSE]
				flagged = flagged[order(-flagged$rhat), , drop = FALSE]
				shown = head(flagged, max_rows_shown)
				cat(":", paste0(shown$row, " (", fmt_num(shown$rhat, 3), ")", collapse = ", "))
				if (nrow(flagged) > max_rows_shown){
					cat(", ...")
				}
			}
			cat("\n")
			if (has_geweke && any(!is.na(f$geweke_z_max))){
				cat(sprintf("    Geweke max|z|: median %s, max %s;  %d of %d rows with |z| > %s\n",
					fmt_num(median(f$geweke_z_max, na.rm = TRUE), 2), fmt_num(max(f$geweke_z_max, na.rm = TRUE), 2),
					sum(f$geweke_flag), nrow(f), gthr)) #same bits: a count of logicals, printed
			}
		}
	}
	if (has_geweke){
		cat(sprintf("Geweke z (within each chain, mean of the first %s vs the last %s of the draws): %d of %d quantities with max|z| > %s",
			paste0(100 * x$geweke_frac[1], "%"), paste0(100 * x$geweke_frac[2], "%"), sum(d$geweke_flag), nrow(d), gthr)) #same bits: a count of logicals, printed
		cat(" (with many chains and quantities some flags occur by chance).\n")
	}
	if (is.na(x$max_rhat)){
		cat("R-hat not available: each chain needs at least 4 draws after burn-in.\n")
	} else if (x$converged){
		cat(sprintf("No R-hat above %s.", thr))
		if (!x$dispersed_starts && x$num_chains > 1){
			cat(" The chains all started from the same state; use dispersed_starts = TRUE for a stronger check.")
		}
		cat("\n")
	} else {
		cat(sprintf("WARNING: R-hat > %s: the chains do not agree. BART chains mix slowly, and a longer burn-in can predict better or worse%s\n", thr,
			#neither summary() nor k_fold_cv() gives the held-out error of a model with a censored response
			if (isTRUE(x$censored)) "." else
				paste0(":\n  compare settings by their held-out error (", if (!isFALSE(x$k_fold_cv)) "k_fold_cv() or ", "test data), not by R-hat.")))
	}
	invisible(x)
}

#private function: format a number for the printed diagnostics
fmt_num = function(v, digits){
	ifelse(is.na(v), "NA", formatC(v, format = "f", digits = digits))
}

##private: the diagnostics of some quantities, given as iterations x chains matrices, whose chains are the chain_ids of the num_chains of the model
diagnose_draws = function(draws, chain_ids, num_chains, geweke_frac1 = 0.1, geweke_frac2 = 0.5, probit = FALSE){
	d = bart_convergence_cpp(lapply(draws, function(x) x + 0), geweke_frac1, geweke_frac2, probit, as.integer(bart_machine_num_cores()))
	z = matrix(NA_real_, length(draws), num_chains)
	z[, chain_ids] = t(d[-(1 : 3), , drop = FALSE])
	list(stats = t(d[1 : 3, , drop = FALSE]), geweke_z = z)
}

##private: num_rows evenly spaced rows of the n of the training data
convergence_rows = function(n, num_rows = 50){
	if (num_rows == 0) integer(0) else as.integer(unique(round(seq(1, n, length.out = min(num_rows, n)))))
}

##private: the diagnostics of f(x) at rows of the training data, for bart_machine_convergence_diagnostics() and summary(). sampling_error: that of the mean prediction too
diagnose_f = function(bart_machine, rows, layout = kept_draws_chain_layout(bart_machine), geweke_frac1 = 0.1, geweke_frac2 = 0.5, sampling_error = FALSE){
	f_draws = bart_machine_get_posterior(on_modelled_scale(bart_machine), training_data(bart_machine)[rows, , drop = FALSE], verbose = FALSE)$y_hat_posterior_samples
	#for classification on the probit scale, taken by the engine (bart_diagnostics.h: probit_scale), as in every language
	found = diagnose_draws(lapply(seq_along(rows), function(k) kept_draws_to_chains(f_draws[k, ], layout)), layout$chains,
		bart_machine_get_num_chains(bart_machine), geweke_frac1, geweke_frac2, probit = bart_machine$pred_type == "classification")
	if (sampling_error && bart_machine$pred_type %in% c("regression", "classification") && !has_censored_response(bart_machine)){
		y = as.double(if (bart_machine$pred_type == "classification") bart_machine$y == bart_machine$y_levels[1] else bart_machine$y)
		found$sampling_error = bart_sampling_error_cpp(f_draws, layout$chains, layout$share, layout$length, y)
	}
	found
}

##private: the sampling error of the mean prediction (value; NA with a reason) and the number of chains that it comes from
sampling_error_stats = function(value, num_chains, censored, reason = NA_character_){
	value = if (is.null(value) || !is.na(reason)) NA_real_ else value
	if (is.na(value) && is.na(reason)){
		reason = if (censored) "the variance of a censored response is not known" else if (num_chains < 2) "one chain cannot show it: see num_chains" else "y does not vary"
	}
	list(value = value, num_chains = num_chains, reason = reason)
}

##private: the line of it in summary() and bart_machine_progress(), without its end
sampling_error_line = function(stats){
	paste0("sampling error of the mean prediction: ", if (is.na(stats$value)) paste0("NA (", stats$reason, ")") else
		paste0(format(signif(stats$value, 2), scientific = FALSE), " of the variance of y (", stats$num_chains, " chains)"))
}

##private: why f(x) cannot be computed at the training rows; NULL if it can
no_f_at_training_rows = function(bart_machine){
	if (isTRUE(bart_machine$imported)){
		return("a loaded model has no training data")
	}
	NULL
}

##private: what summary() reports of the chains: the largest split R-hat of f(x) at the training rows that bart_machine_convergence_diagnostics() checks by
##default (rhat; NA with a reason if there is none), the number of these rows and that of the chains compared, and sampling_error_stats() of the same draws
convergence_summary_stats = function(bart_machine){
	unavailable = function(reason) list(name = "f(x)", rhat = NA_real_, reason = reason, sampling_error = sampling_error_stats(NULL, 0, FALSE, reason))
	reason = no_f_at_training_rows(bart_machine)
	if (!is.null(reason)){
		return(unavailable(reason))
	}
	tryCatch({
		rows = convergence_rows(bart_machine$n)
		layout = kept_draws_chain_layout(bart_machine)
		found = keeping_prediction_cache(diagnose_f(bart_machine, rows, layout, sampling_error = TRUE))
		rhat = found$stats[, 1]
		if (all(is.na(rhat))){
			return(unavailable("too few draws per chain"))
		}
		list(name = "f(x)", rhat = max(rhat, na.rm = TRUE), num_rows = length(rows), num_chains = length(layout$chains),
			sampling_error = sampling_error_stats(found$sampling_error, length(layout$chains), has_censored_response(bart_machine)))
	}, error = function(e) unavailable(conditionMessage(e)))
}

##private: code, after which the data and draws kept for the next prediction (prepare_prediction_data()) are those of the user's last one again
keeping_prediction_cache = function(code){
	cache = .bartMachine_pred_cache
	kept = as.list(cache, all.names = TRUE)
	on.exit({
		clear_prediction_cache()
		list2env(kept, cache)
	})
	force(code)
}

##private: the line of it in summary(). held_out: whether summary() can give the held-out error of the model, which the line then points to
convergence_summary_line = function(stats, held_out = TRUE, rhat_threshold = 1.01){
	if (is.na(stats$rhat)){
		return(paste0("split R-hat for ", stats$name, ": NA (", stats$reason, ")"))
	}
	paste0("split R-hat for ", stats$name, ", largest of ", stats$num_rows, " training rows: ", formatC(stats$rhat, format = "f", digits = 3),
		" (", stats$num_chains, ifelse(stats$num_chains == 1, " chain, halves only", " chains"), ")",
		ifelse(stats$rhat > rhat_threshold, paste0("  > ", rhat_threshold, ", common for BART: see bart_machine_convergence_diagnostics()",
			if (held_out) " and the held-out error"), ""))
}

#private function: the draws of sigma^2 after burn-in as an iterations x chains matrix, aligned with the kept trees.
#fit$sigsqs has a column per chain with iterations 0 (its start), 1, ..., num_burn_in + L, where m =
#ceiling(num_iterations_after_burn_in / num_chains) is its number of kept draws, thin its thinning and L = thin * m. The
#model keeps the trees of iterations num_burn_in + thin - 1, num_burn_in + 2 thin - 1, ..., num_burn_in + L - 1 (the last of
#every thin; without thinning num_burn_in, ..., num_burn_in + m - 1). With kept_only = FALSE, all L post burn-in draws of
#each chain are returned (an L x num_chains matrix) instead of the m kept ones.
get_sigsqs_by_chain = function(bart_machine, kept_only = TRUE){
	check_model(bart_machine, soft_ok = TRUE)
	if (is.null(bart_machine$fit$sigsqs)){ #an imported model has the kept draws only, the last chain's perhaps cut short
		return(kept_draws_to_chains(bart_machine$fit$kept_sigsqs, kept_draws_chain_layout(bart_machine)))
	}
	after_burn_in_by_chain(bart_machine, bart_machine$fit$sigsqs, kept_only)
}

#private function: the rows of a record with a row per iteration (0, 1, ...) and a column per chain that belong to the kept
#draws, or with kept_only = FALSE to all post burn-in iterations (see get_sigsqs_by_chain)
after_burn_in_by_chain = function(bart_machine, record, kept_only = TRUE){
	thin = bart_machine_get_thin(bart_machine)
	L = thin * ceiling(bart_machine$num_iterations_after_burn_in / bart_machine_get_num_chains(bart_machine))
	iterations = if (kept_only) seq(thin, L, by = thin) else seq_len(L)
	record[bart_machine$num_burn_in + iterations, , drop = FALSE] #row i is iteration i - 1
}

#private function: the whole record of sigma^2 as one vector: the first chain's iterations 0, ..., num_burn_in + L, then the
#post burn-in iterations num_burn_in, ..., num_burn_in + L - 1 of every other chain
get_sigsqs_record = function(bart_machine){
	if (is.null(bart_machine$fit$sigsqs)){
		stop("An imported model has no record of the burn-in: use after_burn_in = TRUE.", call. = FALSE)
	}
	c(bart_machine$fit$sigsqs[, 1], get_sigsqs_by_chain(bart_machine, kept_only = FALSE)[, -1])
}

#private function: the num_iterations_after_burn_in draws of sigma^2 that go with the kept trees, pooled in chain order.
#Entry g is the draw of the same Gibbs iteration of the same chain as the trees of kept sample g.
get_sigsqs_after_burn_in = function(bart_machine){
	check_model(bart_machine, soft_ok = TRUE)
	bart_machine$fit$kept_sigsqs
}

#private function: the total number of leaves of the sum of trees per kept draw, as an iterations x chains matrix
get_num_leaves_by_chain = function(bart_machine){
	check_model(bart_machine, soft_ok = TRUE)
	if (!is.null(bart_machine$fit$num_leaves)){
		return(after_burn_in_by_chain(bart_machine, bart_machine$fit$num_leaves))
	}
	num_nodes = rowSums(get_tree_num_nodes_and_leaves(bart_machine)) #same bits: sums of numbers of nodes, exact. An imported model has the kept trees only
	num_leaves = (num_nodes + bart_machine$num_trees) / 2 #a binary tree with k nodes has (k + 1) / 2 leaves
	kept_draws_to_chains(num_leaves, kept_draws_chain_layout(bart_machine))
}

#private function: which chains and how many draws per chain are used for quantities computed from the kept draws
#(pooled in chain order, the last chain cut short when num_iterations_after_burn_in is not a multiple of num_chains)
kept_draws_chain_layout = function(bart_machine){
	num_chains = bart_machine_get_num_chains(bart_machine)
	N = bart_machine$num_iterations_after_burn_in
	m = ceiling(N / num_chains)
	lengths = pmax(0, pmin(m, N - (0 : (num_chains - 1)) * m))
	chains = which(lengths > 0)
	last = max(chains)
	if (lengths[last] < m && length(chains) > 1){
		if (lengths[last] >= m / 2){
			m = lengths[last] #cut every chain to the last chain's length
		} else {
			chains = setdiff(chains, last) #leave out the short last chain
		}
	}
	#also leave out any other chain that got no draws at all (only when num_chains is close to N)
	chains = chains[lengths[chains] >= m]
	list(chains = chains, length = m, share = ceiling(N / num_chains))
}

#private function: the kept (pooled) draws of one quantity as an iterations x chains matrix following the layout
kept_draws_to_chains = function(draws, layout){
	idx = unlist(lapply(layout$chains, function(c) (c - 1) * layout$share + seq_len(layout$length)))
	matrix(draws[idx], nrow = layout$length, ncol = length(layout$chains))
}

#private function: R-hat, bulk ESS and tail ESS of an iterations x chains matrix of draws
convergence_stats = function(draws){
	setNames(bart_convergence_cpp(list(as.matrix(draws) + 0), 0.1, 0.5)[1 : 3, 1], c("rhat", "ess_bulk", "ess_tail"))
}

