# Applies the tree_prior = "exponential" option to the bartMachine copy in the current directory
def rep(s, old, new, count=1):
    assert s.count(old) == count, (old[:80], s.count(old))
    return s.replace(old, new)
J = 'java/bartMachine/'
p = J + 'bartMachine_b_hyperparams.java'; s = open(p).read()
s = rep(s, """	protected double beta = 2;
""", """	protected double beta = 2;
	/**
	 * Whether a node at depth d splits with probability alpha * depth_decay^d (the exponentially decaying split probability
	 * of Rockova and Saha, 2019, and Jeong and Rockova, 2023) instead of alpha / (1 + d)^beta (Chipman et al., 2010)
	 */
	protected transient boolean exponential_tree_prior = false;
	/** The per-level decay of the split probability when <code>exponential_tree_prior</code> is set (beta is then unused) */
	protected transient double depth_decay = 0.5;
""")
s = rep(s, """		double log_alpha = Math.log(alpha);
		for (int d = 0; d <= 100; d++) {
			double term1 = 1 - alpha / Math.pow(2 + d, beta);
			double term2 = Math.pow(1 + d, beta) - alpha;
			depth_prior_log_ratio_table[d] = log_alpha + 2 * Math.log(term1) - Math.log(term2);
		}""", """		if (exponential_tree_prior){
			//log p(d) + 2 log(1 - p(d + 1)) - log(1 - p(d)) with p(d) = alpha * depth_decay^d
			for (int d = 0; d <= 100; d++) {
				double p_d = alpha * Math.pow(depth_decay, d);
				double p_d_plus_1 = p_d * depth_decay;
				depth_prior_log_ratio_table[d] = Math.log(p_d) + 2 * Math.log1p(-p_d_plus_1) - Math.log1p(-p_d);
			}
		} else {
			double log_alpha = Math.log(alpha);
			for (int d = 0; d <= 100; d++) {
				double term1 = 1 - alpha / Math.pow(2 + d, beta);
				double term2 = Math.pow(1 + d, beta) - alpha;
				depth_prior_log_ratio_table[d] = log_alpha + 2 * Math.log(term1) - Math.log(term2);
			}
		}""")
old = """	public void setBeta(double beta){
		this.beta = beta;
	}
"""
s = rep(s, old, old + """
	/**
	 * Selects the split probability of the tree prior
	 * 
	 * @param exponential_tree_prior	true for alpha * depth_decay^d, false for alpha / (1 + d)^beta (the default)
	 * @param depth_decay				the per-level decay (used only when <code>exponential_tree_prior</code> is true)
	 */
	public void setTreePrior(boolean exponential_tree_prior, double depth_decay){
		this.exponential_tree_prior = exponential_tree_prior;
		this.depth_decay = depth_decay;
	}
	
	/**
	 * The prior probability that a node at the given depth splits
	 * 
	 * @param depth	the depth of the node (0 for the root)
	 * @return		alpha * depth_decay^depth or alpha / (1 + depth)^beta
	 */
	protected double probSplit(int depth){
		return exponential_tree_prior ? alpha * Math.pow(depth_decay, depth) : alpha / Math.pow(1 + depth, beta);
	}
""")
open(p, 'w').write(s)

p = J + 'bartMachine_d_init.java'; s = open(p).read()
s = rep(s, "a node at depth d splits with probability alpha / (1 + d)^beta. Only",
        "a node at depth d splits with probability alpha / (1 + d)^beta (or\n\t * alpha * depth_decay^d with the exponential tree prior, see bartMachine_b_hyperparams#probSplit). Only")
s = rep(s, "if (StatToolbox.rand() >= alpha / Math.pow(1 + node.depth, beta)){", "if (StatToolbox.rand() >= probSplit(node.depth)){")
open(p, 'w').write(s)

p = J + 'bartMachineRegressionMultThread.java'; s = open(p).read()
old = """	protected Double beta = 2.0;
"""
s = rep(s, old, old + """	/** Whether the tree prior's split probability is alpha * depth_decay^d instead of alpha / (1 + d)^beta */
	protected boolean exponential_tree_prior = false;
	/** The per-level decay of the split probability under the exponential tree prior */
	protected double depth_decay = 0.5;
""")
s = rep(s, """		bart.setAlpha(alpha);
		bart.setBeta(beta);
""", """		bart.setAlpha(alpha);
		bart.setBeta(beta);
		bart.setTreePrior(exponential_tree_prior, depth_decay);
""", 2)
old = """	public void setBeta(double beta){
		this.beta = beta;
	}"""
i = s.index(old) + len(old)
s = s[:i] + """

	/**
	 * Selects the split probability of the tree prior (the default is Chipman et al.'s alpha / (1 + d)^beta)
	 * 
	 * @param exponential_tree_prior	true for alpha * depth_decay^d (Rockova and Saha, 2019)
	 * @param depth_decay				the per-level decay (used only when <code>exponential_tree_prior</code> is true)
	 */
	public void setTreePrior(boolean exponential_tree_prior, double depth_decay){
		this.exponential_tree_prior = exponential_tree_prior;
		this.depth_decay = depth_decay;
	}""" + s[i:]
open(p, 'w').write(s)

p = J + 'LenientDeserializer.java'; s = open(p).read()
old = '''		"bartMachineRegressionMultThread.dispersed_starts", //false: chains start from stumps, as in every older release
'''
s = rep(s, old, old + '''		"bartMachineRegressionMultThread.exponential_tree_prior", //false: Chipman et al.'s tree prior, as in every older release
		"bartMachineRegressionMultThread.depth_decay", //unused when exponential_tree_prior is false
''')
open(p, 'w').write(s)

p = 'R/bart_package_builders.R'; s = open(p).read()
s = rep(s, """		num_chains = NULL,
		dispersed_starts = FALSE){
""", """		num_chains = NULL,
		dispersed_starts = FALSE,
		tree_prior = "cgm",
		depth_decay = 0.5){
""")
s = rep(s, """  assert_flag(dispersed_starts)

	if (verbose){
		cat("bartMachine initializing with""", """  assert_flag(dispersed_starts)
  assert_choice(tree_prior, c("cgm", "exponential"))
  assert_number(depth_decay, lower = .Machine$double.eps, upper = 1 - .Machine$double.eps)

	if (verbose){
		cat("bartMachine initializing with""")
s = rep(s, """		.jcall(java_bart_machine, "V", "setDispersedStarts", TRUE)
	}
""", """		.jcall(java_bart_machine, "V", "setDispersedStarts", TRUE)
	}
	if (tree_prior == "exponential"){
		#a node at depth d splits with probability alpha * depth_decay^d (by default alpha / (1 + d)^beta)
		.jcall(java_bart_machine, "V", "setTreePrior", TRUE, depth_decay)
	}
""")
s = rep(s, """		if (dispersed_starts){
			cat("Dispersed starting trees ON. ")
		}
""", """		if (dispersed_starts){
			cat("Dispersed starting trees ON. ")
		}
		if (tree_prior == "exponential"){
			cat("Exponential tree prior ON. ")
		}
""")
s = rep(s, """			alpha = alpha,
			beta = beta,
			k = k,""", """			alpha = alpha,
			beta = beta,
			tree_prior = tree_prior,
			depth_decay = depth_decay,
			k = k,""")
s = rep(s, """		alpha = bart_machine$alpha,
		beta = bart_machine$beta,
""", """		alpha = bart_machine$alpha,
		beta = bart_machine$beta,
		#models built before tree_prior existed used Chipman et al.'s tree prior
		tree_prior = if (is.null(bart_machine$tree_prior)) "cgm" else bart_machine$tree_prior,
		depth_decay = if (is.null(bart_machine$depth_decay)) 0.5 else bart_machine$depth_decay,
""")
open(p, 'w').write(s)

p = 'R/bartMachine.R'; s = open(p).read()
s = rep(s, """	num_chains = NULL,
	dispersed_starts = FALSE
""", """	num_chains = NULL,
	dispersed_starts = FALSE,
	tree_prior = "cgm",
	depth_decay = 0.5
""")
s = rep(s, """  assert_flag(dispersed_starts)

    	build_bart_machine(""", """  assert_flag(dispersed_starts)
  assert_choice(tree_prior, c("cgm", "exponential"))
  assert_number(depth_decay, lower = .Machine$double.eps, upper = 1 - .Machine$double.eps)

    	build_bart_machine(""")
s = rep(s, """			dispersed_starts = dispersed_starts
	   )""", """			dispersed_starts = dispersed_starts,
			tree_prior = tree_prior,
			depth_decay = depth_decay
	   )""")
s = rep(s, """#' @param beta Power hyperparameter in tree prior for whether a node is nonterminal or not.
""", """#' @param beta Power hyperparameter in tree prior for whether a node is nonterminal or not. Not used when
#'   \\code{tree_prior = "exponential"}.
""")
s = rep(s, """#' @param dispersed_starts If \\code{TRUE}, each MCMC""", """#' @param tree_prior The split probability of the tree prior. With \\code{"cgm"} (the default, Chipman et al., 2010) a node
#'   at depth \\eqn{d} (the root has depth 0) is nonterminal with probability \\eqn{\\alpha (1 + d)^{-\\beta}}. With
#'   \\code{"exponential"} it is nonterminal with probability \\eqn{\\alpha \\gamma^d} where \\eqn{\\gamma} is \\code{depth_decay}:
#'   the exponentially decaying split probability under which Rockova and Saha (2019) and Jeong and Rockova (2023) prove
#'   that the BART posterior contracts at the near-minimax rate (they use \\eqn{\\gamma < 1/2}; Jeong and Rockova's
#'   \\eqn{\\nu^{d+1}} is \\code{alpha = depth_decay = nu}). For the default \\code{alpha = 0.95}, \\code{depth_decay = 0.5}
#'   splits more readily than the default \\code{"cgm"} prior at depths 1 to 5 and less readily below that.
#' @param depth_decay The per-level decay \\eqn{\\gamma} in \\eqn{(0, 1)} of the split probability when
#'   \\code{tree_prior = "exponential"}; ignored otherwise.
#' @param dispersed_starts If \\code{TRUE}, each MCMC""")
s = rep(s, """with probability \\eqn{\\alpha (1 + d)^{-\\beta}} (where \\eqn{\\alpha} and \\eqn{\\beta} are \\code{alpha} and \\code{beta}), provided""", """with probability \\eqn{\\alpha (1 + d)^{-\\beta}} (where \\eqn{\\alpha} and \\eqn{\\beta} are \\code{alpha} and \\code{beta}; \\eqn{\\alpha \\gamma^d}
#'   with \\code{tree_prior = "exponential"}), provided""")
s = rep(s, """#'   \\item{dispersed_starts}{Whether the MCMC chains started from trees drawn from the tree prior.}
""", """#'   \\item{dispersed_starts}{Whether the MCMC chains started from trees drawn from the tree prior.}
#'   \\item{tree_prior, depth_decay}{The split probability of the tree prior and its depth decay (see the arguments).}
""")
open(p, 'w').write(s)

p = 'R/bart_package_summaries.R'; s = open(p).read()
s = rep(s, """			cat("Dispersed starting trees ON\\n")
		}
""", """			cat("Dispersed starting trees ON\\n")
		}
		if (identical(object$tree_prior, "exponential")){
			cat(paste0("Exponential tree prior ON: split probability ", object$alpha, " * ", object$depth_decay, "^depth\\n"))
		}
""")
open(p, 'w').write(s)
print("patched")
