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
	 * 
	 * @param T			The root node of the tree where one node will be grown
	 * @return			The log Metropolis-Hastings ratio
	 * See Section A.1 of Kapelner, A and Bleich, J. bartMachine: Machine Learning with Bayesian Additive Regression Trees. Journal of Statistical Software, 70(4), 2016
	 */
	protected double doMHGrowAndCalcLnR(bartMachineTreeNode T) {
		//first select a node that can be grown
		bartMachineTreeNode grow_node = pickGrowNode(T);
		//if we couldn't find a node that be grown, then we can't grow, so reject offhand
		if (grow_node == null){
			return Double.NEGATIVE_INFINITY;					
		}
		//the number of leaves of the original tree
		int b = T.numLeaves();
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
		
		double ln_transition_ratio_grow = calcLnTransRatioGrow(b, T, grow_node);
		double ln_likelihood_ratio_grow = calcLnLikRatioGrow(grow_node);
		double ln_tree_structure_ratio_grow = calcLnTreeStructureRatioGrow(grow_node);
		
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
	 * node is pruned only if the proposal is accepted (see {@link #metroHastingsPosteriorTreeSpaceIteration}).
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
		double ln_transition_ratio_prune = calcLnTransRatioPrune(T, prune_node);
		double ln_likelihood_ratio_prune = -calcLnLikRatioGrow(prune_node); //inverse of before (will speed up later)
		double ln_tree_structure_ratio_prune = -calcLnTreeStructureRatioGrow(prune_node);
		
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
	 * Calculates the log transition ratio for a grow step
	 * 
	 * @param b					The number of leaves of the original tree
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
	 * Calculates the log transition ratio for a grow step
	 * 
	 * @param grow_node		The node that was grown in the proposal tree
	 * @return				The log of the transition ratio
	 * See Section A.1.3 of Kapelner, A and Bleich, J. bartMachine: Machine Learning with Bayesian Additive Regression Trees. Journal of Statistical Software, 70(4), 2016
	 */
	protected double calcLnTreeStructureRatioGrow(bartMachineTreeNode grow_node) {
		int d_eta = grow_node.depth;
		double p_adj = pAdj(grow_node);
		int n_adj = grow_node.nAdj();
		return depth_prior_log_ratio_table[Math.min(d_eta, 100)] 
				- Math.log(p_adj) 
				- log_table[n_adj];
	}	
	
	/**
	 * This calculates the log transition ratio for the prune step.
	 * 
	 * @param T_i			The root node of the original tree
	 * @param prune_node	The node that is to be pruned
	 * @return				The log transition ratio
	 * See Section A.2.1 of Kapelner, A and Bleich, J. bartMachine: Machine Learning with Bayesian Additive Regression Trees. Journal of Statistical Software, 70(4), 2016
	 */
	protected double calcLnTransRatioPrune(bartMachineTreeNode T_i, bartMachineTreeNode prune_node) {
		int w_2 = T_i.numPruneNodesAvailable();
		int b = T_i.numLeaves();
		double p_adj = pAdj(prune_node);
		int n_adj = prune_node.nAdj();
		return log_table[w_2] - log_table[b - 1] - Math.log(p_adj) - log_table[n_adj]; 
	}

	/**
	 * Selects a node in a tree that is eligible for being grown with two children
	 * 
	 * @param T		The root node of the tree to be searched
	 * @return		The node that is viable for growing
	 */
	protected bartMachineTreeNode pickGrowNode(bartMachineTreeNode T) {
		ArrayList<bartMachineTreeNode> growth_nodes = T.getTerminalNodesWithDataAboveOrEqualToN(2);
		
		//2 checks
		//a) If there is no nodes to grow, return null
		//b) If the node we picked CANNOT grow due to no available predictors, return null as well
		
		//do check a
		if (growth_nodes.size() == 0){
			return null;
		}		
		
		//now we pick one of these nodes with enough data points randomly
		bartMachineTreeNode growth_node = growth_nodes.get((int)Math.floor(StatToolbox.rand() * growth_nodes.size()));

		//do check b
		if (pAdj(growth_node) == 0){
			return null;			
		}
		//if we passed, we can use this node
		return growth_node;
	}

	/**
	 * Perform the change step on a tree in place (it is undone if the proposal is rejected) and return the log Metropolis-Hastings ratio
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
		if (DEBUG_MH){
			System.out.println(gibbs_sample_num + " CHANGE  <<" + eta_star.stringLocation(true) + ">> ---- X_" + (eta_star.splitAttributeM + 1) + 
				" < " + TreeIllustration.two_digit_format.format(eta_star.splitValue) + " & " + (eta_star.sendMissingDataRight ? "M -> R" : "M -> L") + " from " + 
				"X_" + (proposal_old_splitAttributeM + 1) + 
				" < " + TreeIllustration.two_digit_format.format(proposal_old_splitValue) + " & " + (proposal_old_sendMissingDataRight ? "M -> R" : "M -> L") + 	
				"\n  ln lik ratio: " + ln_tree_structure_ratio_change  +			
				"  lik ratio: " + 
				(Math.exp(ln_tree_structure_ratio_change) < 0.00001 ? "very small" : Math.exp(ln_tree_structure_ratio_change)));
		}		
		return ln_tree_structure_ratio_change; //the transition ratio cancels out the tree structure ratio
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
