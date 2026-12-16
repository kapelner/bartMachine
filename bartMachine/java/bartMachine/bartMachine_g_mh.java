package bartMachine;

import java.io.Serializable;
import java.util.ArrayList;

/**
 * This portion of the code performs the Metropolis-Hastings tree search step
 * 
 * @author Adam Kapelner and Justin Bleich
 */
@SuppressWarnings("serial")
public abstract class bartMachine_g_mh extends bartMachine_f_gibbs_internal implements Serializable{

	/**
	 * Fixed to the value Java computed for this class in bartMachine 1.4.4, so models saved with serialize = TRUE
	 * by 1.4.4 or later still load. Never change it: see the note in {@link Classifier}.
	 */
	private static final long serialVersionUID = 4922807682649468803L;
	
	/** turning this flag on prints out debugging information about the Metropolis-Hastings tree search step */
	private static final boolean DEBUG_MH = false;
	
	/** the hyperparameter of the probability of picking a grow step during the Metropolis-Hastings tree proposal */
	protected double prob_grow;
	/** the hyperparameter of the probability of picking a prune step during the Metropolis-Hastings tree proposal */
	protected double prob_prune;

	/** the types of steps in the Metropolis-Hastings tree search */
	public enum Steps {GROW, PRUNE, CHANGE};
	
	/** the node of the current proposal tree whose daughters' index arrays are still in the partition scratch buffers (see {@link bartMachineTreeNode#propagateDataToLeafDaughtersDeferred}) */
	private transient bartMachineTreeNode node_with_deferred_daughters;
	
	/*
	 * A proposal is made in place on the tree and undone if it is rejected (until version 1.4.5 it was made on a clone
	 * of the whole tree which was discarded on rejection). The tree after an accepted proposal, or after an undone
	 * proposal, is in exactly the state of the proposal tree, or of the original tree, before.
	 */
	/** the step of the proposal made in place on the current tree that has to be undone if it is rejected (or null if nothing to undo) */
	private transient Steps proposal_to_undo;
	/** the node grown or changed by the proposal, or the node to be pruned if the proposal is accepted */
	private transient bartMachineTreeNode proposal_node;
	/** the split rule of <code>proposal_node</code> before the grow or change proposal */
	private transient int proposal_old_splitAttributeM;
	private transient double proposal_old_splitValue;
	private transient boolean proposal_old_sendMissingDataRight;
	/** the daughters of <code>proposal_node</code> before the change proposal (the proposal works on clones of them) */
	private transient bartMachineTreeNode proposal_old_left;
	private transient bartMachineTreeNode proposal_old_right;
	/** the node chosen by the prune proposal: it is pruned only if the proposal is accepted */
	private transient bartMachineTreeNode node_to_prune_if_accepted;
	
	/**
	 * Performs one Metropolis-Hastings step for one tree. The proposal is made on the tree itself and undone if it is rejected.
	 * 
	 * @param T_i				The original tree to be changed by a proposal step
	 * @return 					the next tree (T_{i+1}) via one iteration of M-H which is <code>T_i</code> itself: changed by the proposal (if the step was accepted) or as it was (if the step was rejected)
	 * Debugging-only: iteration_name was used when naming the image file of this illustration
	 */
	protected bartMachineTreeNode metroHastingsPosteriorTreeSpaceIteration(bartMachineTreeNode T_i, int tree_num, boolean[][] accept_reject_mh, char[][] accept_reject_mh_steps) {
		clearProposal();
		//each proposal will calculate its own value, but this has to be initialized atop		
		double log_r = 0;
		
		//if it's a stump force a GROW change, otherwise pick randomly from the steps according to the "hidden parameters"
		log_r = switch (T_i.isStump() ? Steps.GROW : randomlyPickAmongTheProposalSteps()){
			case GROW -> {
				accept_reject_mh_steps[gibbs_sample_num][tree_num] = 'G';
				yield doMHGrowAndCalcLnR(T_i);
			}
			case PRUNE -> {
				accept_reject_mh_steps[gibbs_sample_num][tree_num] = 'P';
				yield doMHPruneAndCalcLnR(T_i);
			}
			case CHANGE -> {
				accept_reject_mh_steps[gibbs_sample_num][tree_num] = 'C';
				yield doMHChangeAndCalcLnR(T_i);
			}
		};
		//draw from a Uniform 0, 1 and log it
		double ln_u_0_1 = Math.log(StatToolbox.rand());
		if (DEBUG_MH){
			System.out.println("ln u = " + ln_u_0_1 + 
					" <? ln(r) = " + 
					(log_r < -99999 ? "very small" : log_r));
		}
		if (ln_u_0_1 < log_r){ //accept proposal if the draw is less than the ratio
			if (DEBUG_MH){
				System.out.println("proposal ACCEPTED\n\n");
			}
			//mark it was accepted
			accept_reject_mh[gibbs_sample_num][tree_num] = true;
			//the proposal is kept so its new daughters need their own index arrays
			if (node_with_deferred_daughters != null){
				node_with_deferred_daughters.materializeDeferredDaughterIndices();
				node_with_deferred_daughters = null;
			}
			//a prune is only carried out once it is accepted
			if (node_to_prune_if_accepted != null){
				bartMachineTreeNode.pruneTreeAt(node_to_prune_if_accepted);
			}
			clearProposal();
			return T_i;
		}		
		//reject proposal
		if (DEBUG_MH){
			System.out.println("proposal REJECTED\n\n");
		}
		accept_reject_mh[gibbs_sample_num][tree_num] = false;
		//the proposal is undone (the original data of the tree was never modified: the proposal's new daughters are discarded)
		node_with_deferred_daughters = null;
		undoProposal();
		return T_i;
	}
	
	/** Undoes the proposal made in place on the current tree (see {@link #metroHastingsPosteriorTreeSpaceIteration}) */
	private void undoProposal() {
		if (proposal_to_undo != null){
			bartMachineTreeNode node = proposal_node;
			node.splitAttributeM = proposal_old_splitAttributeM;
			node.splitValue = proposal_old_splitValue;
			node.sendMissingDataRight = proposal_old_sendMissingDataRight;
			if (proposal_to_undo == Steps.GROW){
				node.left = null;
				node.right = null;
				node.isLeaf = true;
			}
			else { //CHANGE
				node.left = proposal_old_left;
				node.right = proposal_old_right;
			}
		}
		clearProposal();
	}
	
	/** Forgets the proposal made in place on the current tree */
	private void clearProposal() {
		proposal_to_undo = null;
		proposal_node = null;
		proposal_old_left = null;
		proposal_old_right = null;
		node_to_prune_if_accepted = null;
	}
	
	/**
	 * Remembers the split rule of a node that a grow or change proposal will change so it can be undone
	 * 
	 * @param step	The proposal step
	 * @param node	The node whose split rule is changed
	 */
	private void rememberProposal(Steps step, bartMachineTreeNode node) {
		proposal_to_undo = step;
		proposal_node = node;
		proposal_old_splitAttributeM = node.splitAttributeM;
		proposal_old_splitValue = node.splitValue;
		proposal_old_sendMissingDataRight = node.sendMissingDataRight;
	}

	/**
	 * Perform the grow step on a tree in place (it is undone if the proposal is rejected) and return the log Metropolis-Hastings ratio
	 * log r = log(P(PRUNE) / P(GROW)) + log(|G(T)| p_adj n_adj / w_2*) + log likelihood ratio + log tree structure ratio, where
	 * G(T) is the set of leaves of T that can be grown (see {@link #isGrowableLeaf}) and P(GROW) = 1 if T is a stump (a stump 
	 * always proposes GROW). This is the paper's A.1 with its b (all leaves) replaced by |G(T)| and P(GROW) = 1 at a stump, as
	 * corrected in version 1.4.5 (the vignette's appendix has the corrected formulas); before, P(PRUNE) / P(GROW) was left out.
	 * 
	 * @param T			The root node of the tree where one node will be grown
	 * @return			The log Metropolis-Hastings ratio
	 * See Section A.1 of Kapelner, A and Bleich, J. bartMachine: Machine Learning with Bayesian Additive Regression Trees. Journal of Statistical Software, 70(4), 2016
	 */
	protected double doMHGrowAndCalcLnR(bartMachineTreeNode T) {
		//first select a node that can be grown: uniformly among the leaves that can be grown
		ArrayList<bartMachineTreeNode> growable_leaves = growableLeaves(T);
		//if no leaf can be grown, then we can't grow, so reject offhand
		if (growable_leaves.isEmpty()){
			return Double.NEGATIVE_INFINITY;					
		}
		bartMachineTreeNode grow_node = growable_leaves.get((int)Math.floor(StatToolbox.rand() * growable_leaves.size()));
		//the number of leaves of the original tree the grow step could have picked (not all b leaves: see calcLnTransRatioGrow)
		int b = growable_leaves.size();
		//the probability of proposing a grow step at the original tree (a stump is always grown)
		double prob_grow_at_T = T.isStump() ? 1 : prob_grow;
		rememberProposal(Steps.GROW, grow_node);
		
		//now start the growth process
		//first pick the attribute and then the split
		grow_node.splitAttributeM = pickRandomPredictorThatCanBeAssigned(grow_node);
		grow_node.splitValue = grow_node.pickRandomSplitValue();
		//now pick randomly which way the missing data goes - left (false) or right (true)
		grow_node.sendMissingDataRight = bartMachineTreeNode.pickRandomDirectionForMissingData();
		//inform the user if things go awry
		if (grow_node.splitValue == bartMachineTreeNode.BAD_FLAG_double){
			return Double.NEGATIVE_INFINITY;					
		}			
		grow_node.isLeaf = false;
		grow_node.left = new bartMachineTreeNode(grow_node);
		grow_node.right = new bartMachineTreeNode(grow_node);
		grow_node.propagateDataToLeafDaughtersDeferred();
		node_with_deferred_daughters = grow_node;

		if (grow_node.left.n_eta <= 0 || grow_node.right.n_eta <= 0){
			if (DEBUG_MH){
				System.err.println("ERROR GROW <<" + grow_node.stringLocation(true) + ">> cannot split a node where daughter only has NO data points   proposal ln(r) = -oo DUE TO CANNOT GROW");
			}
			return Double.NEGATIVE_INFINITY;
		}
		
		double ln_transition_ratio_grow = Math.log(prob_prune / prob_grow_at_T) + calcLnTransRatioGrow(b, T, grow_node);
		double ln_likelihood_ratio_grow = calcLnLikRatioGrow(grow_node);
		double ln_tree_structure_ratio_grow = calcLnTreeStructureRatioGrow(grow_node, numGrowableDaughters(grow_node));
		
		if (DEBUG_MH){
			System.out.println(gibbs_sample_num + " GROW  <<" + grow_node.stringLocation(true) + ">> ---- X_" + (grow_node.splitAttributeM) + 
				" < " + TreeIllustration.two_digit_format.format(grow_node.splitValue) + " & " + (grow_node.sendMissingDataRight ? "M -> R" : "M -> L")+ 
				"\n  ln trans ratio: " + ln_transition_ratio_grow + " ln lik ratio: " + ln_likelihood_ratio_grow + " ln structure ratio: " + ln_tree_structure_ratio_grow +			
				"\n  trans ratio: " + 
				(Math.exp(ln_transition_ratio_grow) < 0.00001 ? "very small" : Math.exp(ln_transition_ratio_grow)) +
				"  lik ratio: " + 
				(Math.exp(ln_likelihood_ratio_grow) < 0.00001 ? "very small" : Math.exp(ln_likelihood_ratio_grow)) +
				"  structure ratio: " + 
				(Math.exp(ln_tree_structure_ratio_grow) < 0.00001 ? "very small" : Math.exp(ln_tree_structure_ratio_grow)));
		}
		return ln_transition_ratio_grow + ln_likelihood_ratio_grow + ln_tree_structure_ratio_grow;
	}
	
	/**
	 * Perform the prune step on a tree and return the log Metropolis-Hastings ratio. The tree is not modified: the 
	 * node is pruned only if the proposal is accepted (see {@link #metroHastingsPosteriorTreeSpaceIteration}). The ratio is
	 * the inverse of the ratio of the grow step from the pruned tree T^- back to T: the paper's A.2 with b - 1 replaced by 
	 * |G(T^-)| (see {@link #calcLnTransRatioPrune}) and P(GROW) = 1 if T^- is a stump (corrected in version 1.4.5).
	 * 
	 * @param T			The root node of the tree where one set of terminal nodes will be pruned
	 * @return			The log Metropolis-Hastings ratio
	 * See Section A.2 of Kapelner, A and Bleich, J. bartMachine: Machine Learning with Bayesian Additive Regression Trees. Journal of Statistical Software, 70(4), 2016
	 */
	protected double doMHPruneAndCalcLnR(bartMachineTreeNode T) {
		//first select a node that can be pruned
		bartMachineTreeNode prune_node = pickPruneNodeOrChangeNode(T);
		//if we didn't find one to prune, then we can't prunce, so reject offhand
		if (prune_node == null){
			return Double.NEGATIVE_INFINITY;
		}
		//the reverse grow step is proposed at the pruned tree with probability 1 if it is a stump
		double prob_grow_at_T_star = prune_node.parent == null ? 1 : prob_grow;
		double ln_transition_ratio_prune = Math.log(prob_grow_at_T_star / prob_prune) + calcLnTransRatioPrune(T, prune_node);
		double ln_likelihood_ratio_prune = -calcLnLikRatioGrow(prune_node); //inverse of before (will speed up later)
		double ln_tree_structure_ratio_prune = -calcLnTreeStructureRatioGrow(prune_node, numGrowableDaughters(prune_node));
		
		if (DEBUG_MH){
			System.out.println(gibbs_sample_num + " PRUNE <<" + prune_node.stringLocation(true) + 
					">> ---- X_" + (prune_node.splitAttributeM == bartMachineTreeNode.BAD_FLAG_int ? "null" : (prune_node.splitAttributeM + 1)) + " < " + TreeIllustration.two_digit_format.format(prune_node.splitValue == bartMachineTreeNode.BAD_FLAG_double ? Double.NaN : prune_node.splitValue) + 
				"\n  ln trans ratio: " + ln_transition_ratio_prune + " ln lik ratio: " + ln_likelihood_ratio_prune + " ln structure ratio: " + ln_tree_structure_ratio_prune +
				"\n  trans ratio: " + 
				(Math.exp(ln_transition_ratio_prune) < 0.00001 ? "very small" : Math.exp(ln_transition_ratio_prune)) +
				"  lik ratio: " + 
				(Math.exp(ln_likelihood_ratio_prune) < 0.00001 ? "very small" : Math.exp(ln_likelihood_ratio_prune)) +
				"  structure ratio: " + 
				(Math.exp(ln_tree_structure_ratio_prune) < 0.00001 ? "very small" : Math.exp(ln_tree_structure_ratio_prune)));
		}
		node_to_prune_if_accepted = prune_node;
		return ln_transition_ratio_prune + ln_likelihood_ratio_prune + ln_tree_structure_ratio_prune;
	}	
	
	/**
	 * This function picks a node suitable for pruning or changing. In our implementation this is a 
	 * node that is "singly internal" (ie it has two children and its children are both terminal nodes)
	 * 
	 * @param T					The root of the tree we wish to find singly internal nodes	
	 * @return					A singly internal node selected at random from all candididates or null if none exist
	 */
	protected bartMachineTreeNode pickPruneNodeOrChangeNode(bartMachineTreeNode T) {
		
		//Two checks need to be performed first before we run a search on the tree structure
		//a) If this is the root, we can't prune so return null
		//b) If there are no prunable nodes (not sure how that could happen), return null as well
		
		if (T.isStump()){
			return null;			
		}
		
		ArrayList<bartMachineTreeNode> prunable_and_changeable_nodes = T.getPrunableAndChangeableNodes();
		if (prunable_and_changeable_nodes.size() == 0){
			return null;
		}		
		
		//now we pick one of these nodes randomly
		return prunable_and_changeable_nodes.get((int)Math.floor(StatToolbox.rand() * prunable_and_changeable_nodes.size()));
	}
	
	/**
	 * Calculates the log transition ratio for a grow step, without the factor P(PRUNE) / P(GROW) (see {@link #doMHGrowAndCalcLnR}).
	 * The paper's b is the number of leaves of the original tree; the grow step picks the leaf uniformly among the leaves
	 * that can be grown (see {@link #isGrowableLeaf}), so the probability of proposing a grow at a given leaf is 1 / b with
	 * b the number of those leaves (until version 1.4.5 b counted all leaves).
	 * 
	 * @param b					The number of leaves of the original tree that can be grown
	 * @param T_star				The root node of the proposal tree
	 * @param node_grown_in_Tstar	The node that was grown in the proposal tree
	 * @return						The log of the transition ratio
	 * See Section A.1.1 of Kapelner, A and Bleich, J. bartMachine: Machine Learning with Bayesian Additive Regression Trees. Journal of Statistical Software, 70(4), 2016
	 */
	protected double calcLnTransRatioGrow(int b, bartMachineTreeNode T_star, bartMachineTreeNode node_grown_in_Tstar) {
		double p_adj = pAdj(node_grown_in_Tstar);
		int n_adj = node_grown_in_Tstar.nAdj();
		int w_2_star = T_star.numPruneNodesAvailable();
		return log_table[b] + Math.log(p_adj) + log_table[n_adj] - log_table[w_2_star]; 
	}

	/**
	 * Calculates the log of the likelihood ratio for a grow step
	 * 
	 * @param grow_node		The node that was grown in the proposal tree
	 * @return				The log of the likelihood ratio
	 * See Section A.1.2 of Kapelner, A and Bleich, J. bartMachine: Machine Learning with Bayesian Additive Regression Trees. Journal of Statistical Software, 70(4), 2016
	 */
	protected double calcLnLikRatioGrow(bartMachineTreeNode grow_node) {
		double sigsq = gibbs_samples_of_sigsq[gibbs_sample_num - 1];
		int n_ell = grow_node.n_eta;
		int n_ell_L = grow_node.left.n_eta;
		int n_ell_R = grow_node.right.n_eta;

		//now go ahead and calculate it out	in an organized fashion:
		double c = 0.5 * (
				log_sigsq
				+ log_sigsq_plus_n_sigsq_mu_table[n_ell]
				- log_sigsq_plus_n_sigsq_mu_table[n_ell_L]
				- log_sigsq_plus_n_sigsq_mu_table[n_ell_R]);
		double d = hyper_sigsq_mu / (2 * sigsq);
		double e = grow_node.left.sumResponsesQuantitySqd() / (sigsq + n_ell_L * hyper_sigsq_mu)
				+ grow_node.right.sumResponsesQuantitySqd() / (sigsq + n_ell_R * hyper_sigsq_mu)
				- grow_node.sumResponsesQuantitySqd() / (sigsq + n_ell * hyper_sigsq_mu);
		return c + d * e;
	}	

	/**
	 * Calculates the log tree structure ratio for a grow step. In the tree prior a leaf that can be grown (see 
	 * {@link #isGrowableLeaf}) has the factor 1 - P_SPLIT(depth) and a leaf that cannot be grown has the factor 1 (it 
	 * splits with probability 0), as in Chipman et al. (1998, 2010) and in {@link bartMachine_d_init#GrowTreeFromPrior}. 
	 * Until version 1.4.5 every leaf had the factor 1 - P_SPLIT(depth). The grown node can be grown (it was), so it
	 * loses the factor 1 - P_SPLIT(d) and each daughter that can be grown has the factor 1 - P_SPLIT(d + 1).
	 * 
	 * @param grow_node				The node that was grown in the proposal tree
	 * @param num_growable_daughters	How many of its two daughters can be grown (0, 1 or 2)
	 * @return						The log of the tree structure ratio
	 * See Section A.1.3 of Kapelner, A and Bleich, J. bartMachine: Machine Learning with Bayesian Additive Regression Trees. Journal of Statistical Software, 70(4), 2016
	 */
	protected double calcLnTreeStructureRatioGrow(bartMachineTreeNode grow_node, int num_growable_daughters) {
		int d_eta = grow_node.depth;
		double p_adj = pAdj(grow_node);
		int n_adj = grow_node.nAdj();
		//the table has log P_SPLIT(d) + 2 log(1 - P_SPLIT(d + 1)) - log(1 - P_SPLIT(d)): take out the daughters that cannot be grown
		return depth_prior_log_ratio_table[Math.min(d_eta, 100)] 
				- (2 - num_growable_daughters) * lnOneMinusProbSplit(d_eta + 1)
				- Math.log(p_adj) 
				- log_table[n_adj];
	}
	
	/**
	 * @param depth	The depth of a node
	 * @return		log(1 - P_SPLIT(depth)) = log(1 - alpha / (1 + depth)^beta)
	 */
	private double lnOneMinusProbSplit(int depth) {
		return Math.log(1 - alpha / Math.pow(1 + depth, beta));
	}
	
	/**
	 * Can this leaf be grown, i.e. split by the grow step? This is the case if it has at least two records and some 
	 * predictor can split them (the checks of {@link bartMachine_d_init#GrowTreeFromPrior}). The tree prior gives a leaf that 
	 * cannot be grown split probability 0. The leaf must have its index array (see {@link #numGrowableDaughters}).
	 * 
	 * @param leaf	The leaf
	 * @return		Whether the grow step can split it
	 */
	protected boolean isGrowableLeaf(bartMachineTreeNode leaf) {
		return leaf.n_eta >= 2 && (everyLeafWithTwoRecordsIsGrowable() || pAdj(leaf) > 0);
	}
	
	/** cache of {@link #everyLeafWithTwoRecordsIsGrowable} (set on first use) */
	private transient Boolean every_leaf_with_two_records_is_growable;
	
	/**
	 * Can every leaf with at least two records be grown? This is the case if some predictor has n distinct non-missing
	 * values (it splits any two records) and there are no interaction constraints (which can take it out of a node's
	 * candidate predictors), so {@link #isGrowableLeaf} need not tabulate the leaf's predictors. Typical with a 
	 * continuous predictor.
	 * 
	 * @return	Whether every leaf with at least two records can be grown
	 */
	private boolean everyLeafWithTwoRecordsIsGrowable() {
		if (every_leaf_with_two_records_is_growable == null){
			boolean any_no_ties = false;
			if (interaction_constraints == null || interaction_constraints.isEmpty()){
				for (boolean no_ties : getSplitValueRanks().noTiesByCol()){
					if (no_ties){
						any_no_ties = true;
						break;
					}
				}
			}
			every_leaf_with_two_records_is_growable = any_no_ties;
		}
		return every_leaf_with_two_records_is_growable;
	}
	
	/**
	 * The leaves of a tree that the grow step can split
	 * 
	 * @param T		The root of the tree
	 * @return		The leaves that can be grown (see {@link #isGrowableLeaf})
	 */
	protected ArrayList<bartMachineTreeNode> growableLeaves(bartMachineTreeNode T) {
		ArrayList<bartMachineTreeNode> leaves = T.getTerminalNodesWithDataAboveOrEqualToN(2);
		leaves.removeIf(leaf -> !isGrowableLeaf(leaf));
		return leaves;
	}
	
	/**
	 * How many of the two daughters (both leaves) of a node can be grown? A daughter of a proposal whose index array is
	 * still in the partition scratch buffers (see {@link bartMachineTreeNode#propagateDataToLeafDaughtersDeferred}) gets
	 * it now if it has at least two records, since the predictors that can split it depend on its records (unless 
	 * {@link #everyLeafWithTwoRecordsIsGrowable}).
	 * 
	 * @param node	The node whose daughters are checked
	 * @return		0, 1 or 2
	 */
	private int numGrowableDaughters(bartMachineTreeNode node) {
		if (node == node_with_deferred_daughters && !everyLeafWithTwoRecordsIsGrowable() && (node.left.n_eta >= 2 || node.right.n_eta >= 2)){
			node.materializeDeferredDaughterIndices();
		}
		return (isGrowableLeaf(node.left) ? 1 : 0) + (isGrowableLeaf(node.right) ? 1 : 0);
	}
	
	/**
	 * This calculates the log transition ratio for the prune step, without the factor P(GROW) / P(PRUNE) (see 
	 * {@link #doMHPruneAndCalcLnR}). The reverse grow step picks the leaf among the leaves of the pruned tree that can be
	 * grown (see {@link #calcLnTransRatioGrow}): those of the original tree less the daughters of the pruned node that can 
	 * be grown, plus the pruned node itself (it can be grown: it has a valid split rule). The paper's b - 1 counts all 
	 * leaves of the pruned tree (as did this function until version 1.4.5).
	 * 
	 * @param T_i			The root node of the original tree
	 * @param prune_node	The node that is to be pruned
	 * @return				The log transition ratio
	 * See Section A.2.1 of Kapelner, A and Bleich, J. bartMachine: Machine Learning with Bayesian Additive Regression Trees. Journal of Statistical Software, 70(4), 2016
	 */
	protected double calcLnTransRatioPrune(bartMachineTreeNode T_i, bartMachineTreeNode prune_node) {
		int w_2 = T_i.numPruneNodesAvailable();
		int b_star = growableLeaves(T_i).size() - numGrowableDaughters(prune_node) + 1;
		double p_adj = pAdj(prune_node);
		int n_adj = prune_node.nAdj();
		return log_table[w_2] - log_table[b_star] - Math.log(p_adj) - log_table[n_adj]; 
	}

	/**
	 * Perform the change step on a tree in place (it is undone if the proposal is rejected) and return the log Metropolis-Hastings ratio:
	 * the likelihood ratio times (1 - P_SPLIT(d + 1))^(g(eta*_L) + g(eta*_R) - g(eta_L) - g(eta_R)), where g is 1 for a daughter
	 * that can be grown (see {@link #isGrowableLeaf}). The paper's A.3 has the likelihood ratio alone, which is right when every 
	 * leaf has the prior factor 1 - P_SPLIT; with the factor 1 for a leaf that cannot be split (version 1.4.5) the second factor
	 * is not 1 when the change makes a daughter splittable or not.
	 * 
	 * @param T			The root node of the tree where one node will be changed
	 * @return			The log Metropolis-Hastings ratio
	 * See Section A.3 of Kapelner, A and Bleich, J. bartMachine: Machine Learning with Bayesian Additive Regression Trees. Journal of Statistical Software, 70(4), 2016
	 */
	protected double doMHChangeAndCalcLnR(bartMachineTreeNode T) {
		bartMachineTreeNode eta_star = pickPruneNodeOrChangeNode(T);
		//the original daughters are kept aside (they are put back if the proposal is rejected) and the proposal works on
		//clones of them, i.e. on the same daughters the proposal made on a clone of the whole tree had
		rememberProposal(Steps.CHANGE, eta_star);
		bartMachineTreeNode old_left = eta_star.left;
		bartMachineTreeNode old_right = eta_star.right;
		proposal_old_left = old_left;
		proposal_old_right = old_right;
		eta_star.left = old_left.clone();
		eta_star.left.parent = eta_star;
		eta_star.right = old_right.clone();
		eta_star.right.parent = eta_star;
		//whether the original daughters can be grown is decided now, under the original split rule: with interaction
		//constraints the predictors a daughter can split on depend on its parent's split predictor, which is changed in
		//place below (this used to be checked after the change, so a daughter's candidate predictors, and
		//the predictor count and list it caches, were those of the proposed rule)
		int num_growable_old = (isGrowableLeaf(old_left) ? 1 : 0) + (isGrowableLeaf(old_right) ? 1 : 0);
		
		//now start the growth process
		//first pick the attribute and then the split and then which way to send the missing data		
		eta_star.splitAttributeM = pickRandomPredictorThatCanBeAssigned(eta_star);
		eta_star.splitValue = eta_star.pickRandomSplitValue();
		eta_star.sendMissingDataRight = bartMachineTreeNode.pickRandomDirectionForMissingData();
		//inform the user if things go awry
		if (eta_star.splitValue == bartMachineTreeNode.BAD_FLAG_double){
			return Double.NEGATIVE_INFINITY;					
		}
		
		eta_star.propagateDataToLeafDaughtersDeferred();
		node_with_deferred_daughters = eta_star;
		//the children no longer have the right data!
		eta_star.left.clearRulesAndSplitCache();
		eta_star.right.clearRulesAndSplitCache();
		
		double ln_tree_structure_ratio_change = calcLnLikRatioChange(old_left, old_right, eta_star);
		if (ln_tree_structure_ratio_change == Double.NEGATIVE_INFINITY){
			return ln_tree_structure_ratio_change;
		}
		//the tree prior: a daughter that can be grown has the factor 1 - P_SPLIT(d + 1), one that cannot has the factor 1,
		//and whether a daughter can be grown depends on its records, which the change step changes (the split rule priors
		//cancel with the transition ratio)
		int num_growable_change = numGrowableDaughters(eta_star) - num_growable_old;
		if (num_growable_change != 0){
			ln_tree_structure_ratio_change += num_growable_change * lnOneMinusProbSplit(eta_star.depth + 1);
		}
		if (DEBUG_MH){
			System.out.println(gibbs_sample_num + " CHANGE  <<" + eta_star.stringLocation(true) + ">> ---- X_" + (eta_star.splitAttributeM + 1) + 
				" < " + TreeIllustration.two_digit_format.format(eta_star.splitValue) + " & " + (eta_star.sendMissingDataRight ? "M -> R" : "M -> L") + " from " + 
				"X_" + (proposal_old_splitAttributeM + 1) + 
				" < " + TreeIllustration.two_digit_format.format(proposal_old_splitValue) + " & " + (proposal_old_sendMissingDataRight ? "M -> R" : "M -> L") + 	
				"\n  ln lik ratio: " + ln_tree_structure_ratio_change  +			
				"  lik ratio: " + 
				(Math.exp(ln_tree_structure_ratio_change) < 0.00001 ? "very small" : Math.exp(ln_tree_structure_ratio_change)));
		}		
		return ln_tree_structure_ratio_change; //the transition ratio cancels the split rule part of the tree structure ratio
	}
	
	/**
	 * Calculates the log likelihood ratio for a change step
	 * 
	 * @param eta_left		The left daughter of the node targeted for a change in the splitting rule (before the change)
	 * @param eta_right		The right daughter of the node targeted for a change in the splitting rule (before the change)
	 * @param eta_star		The node now with a different splitting rule
	 * @return				The log likelihood ratio
	 * See Section A.3.2 of Kapelner, A and Bleich, J. bartMachine: Machine Learning with Bayesian Additive Regression Trees. Journal of Statistical Software, 70(4), 2016
	 */
	private double calcLnLikRatioChange(bartMachineTreeNode eta_left, bartMachineTreeNode eta_right, bartMachineTreeNode eta_star) {
		int n_1_star = eta_star.left.n_eta;
		int n_2_star = eta_star.right.n_eta;
		int n_1 = eta_left.n_eta;
		int n_2 = eta_right.n_eta;
		
		double sigsq = gibbs_samples_of_sigsq[gibbs_sample_num - 1];
		double ratio_sigsqs = sigsq / hyper_sigsq_mu;
		double n_1_plus_ratio_sigsqs = n_1 + ratio_sigsqs;
		double n_2_plus_ratio_sigsqs = n_2 + ratio_sigsqs;
		
		//NOTE: this can be sped up by just taking the diffs
		double sum_sq_1_star = eta_star.left.sumResponsesQuantitySqd(); 
		double sum_sq_2_star = eta_star.right.sumResponsesQuantitySqd(); 
		double sum_sq_1 = eta_left.sumResponsesQuantitySqd();
		double sum_sq_2 = eta_right.sumResponsesQuantitySqd();
		
		//couple checks
		if (n_1_star == 0 || n_2_star == 0){
			eta_star.materializeDeferredDaughterIndices(); //the debug info prints the daughters' indices
			//the node as it was before the change (for the debug info only)
			bartMachineTreeNode eta = eta_star.clone();
			eta.splitAttributeM = proposal_old_splitAttributeM;
			eta.splitValue = proposal_old_splitValue;
			eta.sendMissingDataRight = proposal_old_sendMissingDataRight;
			eta.left = eta_left.clone();
			eta.left.parent = eta;
			eta.right = eta_right.clone();
			eta.right.parent = eta;
			eta.printNodeDebugInfo("PARENT BEFORE");
			eta_star.printNodeDebugInfo("PARENT AFTER");
			eta.left.printNodeDebugInfo("LEFT BEFORE");
			eta.right.printNodeDebugInfo("RIGHT BEFORE");
			eta_star.left.printNodeDebugInfo("LEFT AFTER");
			eta_star.right.printNodeDebugInfo("RIGHT AFTER");
			return Double.NEGATIVE_INFINITY;
		}

		//do simplified calculation if the n's remain the same
		if (n_1_star == n_1){
			return 1 / (2 * sigsq) * (
					(sum_sq_1_star - sum_sq_1) / n_1_plus_ratio_sigsqs + 
					(sum_sq_2_star - sum_sq_2) / n_2_plus_ratio_sigsqs
				);
		}
		//otherwise do the lengthy calculation
		else {
			double n_1_star_plus_ratio_sigsqs = n_1_star + ratio_sigsqs;
			double n_2_star_plus_ratio_sigsqs = n_2_star + ratio_sigsqs;
			
			double a = log_sigsq_plus_n_sigsq_mu_table[n_1] + 
						log_sigsq_plus_n_sigsq_mu_table[n_2] - 
						log_sigsq_plus_n_sigsq_mu_table[n_1_star] - 
						log_sigsq_plus_n_sigsq_mu_table[n_2_star];
			double b = (
					sum_sq_1_star / n_1_star_plus_ratio_sigsqs + 
					sum_sq_2_star / n_2_star_plus_ratio_sigsqs -
					sum_sq_1 / n_1_plus_ratio_sigsqs - 
					sum_sq_2 / n_2_plus_ratio_sigsqs 					
				);
			
			return 0.5 * a + 1 / (2 * sigsq) * b;
		}
	}

	/**
	 * Randomly chooses among the valid tree proposal steps from a multinomial distribution
	 * 
	 * @return	The step that was chosen
	 */
	protected Steps randomlyPickAmongTheProposalSteps() {
		double roll = StatToolbox.rand();
		if (roll < prob_grow){
			return Steps.GROW;
		}			
		if (roll < prob_grow + prob_prune){
			return Steps.PRUNE;
		}
		return Steps.CHANGE;	
	}

	public void setProbGrow(double prob_grow) {
		this.prob_grow = prob_grow;
	}

	public void setProbPrune(double prob_prune) {
		this.prob_prune = prob_prune;
	}
	
}
