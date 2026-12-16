package bartMachine;

import java.io.Serializable;
import java.util.ArrayDeque;

/**
 * This portion of the code initializes the Gibbs sampler
 * 
 * @author Adam Kapelner and Justin Bleich
 */
@SuppressWarnings("serial")
public abstract class bartMachine_d_init extends bartMachine_c_debug implements Serializable{

	/**
	 * Fixed to the value Java computed for this class in bartMachine 1.4.4, so models saved with serialize = TRUE
	 * by 1.4.4 or later still load. Never change it: see the note in {@link Classifier}.
	 */
	private static final long serialVersionUID = 2956967751039656226L;

	/** during debugging, we may want to fix sigsq */
	protected transient double fixed_sigsq;
	/** the number of the current Gibbs sample */
	protected int gibbs_sample_num;
	/** cached current sum of residuals vector */
	protected transient double[] sum_resids_vec;	
	/** 
	 * start this chain from trees drawn from the tree prior with leaf values drawn from their prior (see 
	 * {@link #GrowTreeFromPrior} and {@link #InitializeMus}) instead of from stumps with leaves at zero
	 */
	protected transient boolean dispersed_starts;
	/**
	 * the thinning of this chain: only the last of every <code>thin</code> post burn-in Gibbs samples is kept (see
	 * bartMachine_e_gibbs_base#sampleIsKept). It only steers the sampling, so it is not saved with the model.
	 */
	protected transient int thin = 1;

	/** Initializes the Gibbs sampler setting all zero entries and moves the counter to the first sample */
	protected void SetupGibbsSampling(){
		InitGibbsSamplingData();	
		InitizializeSigsq();
		InitializeTrees();
		InitializeMus();
		if (tree_illust){
			InitTreeIllustrations();
		}
		//the zeroth gibbs sample is the initialization we just did; now we're onto the first in the chain
		gibbs_sample_num = 1;
		
		sum_resids_vec = new double[n];
		//sum_resids_vec is the running sum of the trees' yhats (see SampleTree): zero for stumps with leaves at zero
		if (dispersed_starts){
			for (bartMachineTreeNode tree : gibbs_samples_of_bart_trees[0]){
				final double[] yhats = tree.yhats;
				for (int i = 0; i < n; i++){
					sum_resids_vec[i] += yhats[i];
				}
			}
		}
	}
	
	/** Initializes the vectors that hold information across the Gibbs sampler */
	protected void InitGibbsSamplingData(){
		//now initialize the gibbs sampler array for trees and error variances
		gibbs_samples_of_bart_trees = new bartMachineTreeNode[num_gibbs_total_iterations + 1][num_trees];
		gibbs_samples_of_bart_trees_after_burn_in = new bartMachineTreeNode[num_gibbs_total_iterations - num_gibbs_burn_in + 1][num_trees];
		gibbs_samples_of_sigsq = new double[num_gibbs_total_iterations + 1];	
		gibbs_samples_of_sigsq_after_burn_in = new double[num_gibbs_total_iterations - num_gibbs_burn_in];
		
		accept_reject_mh = new boolean[num_gibbs_total_iterations + 1][num_trees];	
		accept_reject_mh_steps = new char[num_gibbs_total_iterations + 1][num_trees];
	}
	
	/** Initializes the tree structures in the zeroth Gibbs sample to be merely stumps */
	protected void InitializeTrees() {
		//create the array of trees for the zeroth gibbs sample
		bartMachineTreeNode[] bart_trees = new bartMachineTreeNode[num_trees];		
		for (int i = 0; i < num_trees; i++){
			bartMachineTreeNode stump = new bartMachineTreeNode(this);
			stump.setStumpData(X_y, y_trans, p);
			bart_trees[i] = stump;
		}	
		//optionally grow each stump into a draw from the tree prior (from this chain's own generator which Build has seeded)
		if (dispersed_starts){
			for (int i = 0; i < num_trees; i++){
				GrowTreeFromPrior(bart_trees[i]);
			}
		}
		gibbs_samples_of_bart_trees[0] = bart_trees;	
	}
	
	/**
	 * Grows a stump into a draw from the tree prior: a node at depth d splits with probability alpha / (1 + d)^beta. Only
	 * nodes the Metropolis-Hastings grow step could grow are split (at least two records and a predictor that can split
	 * them, see bartMachine_g_mh#isGrowableLeaf), and the split rule is drawn exactly as the grow step draws it: the predictor 
	 * by {@link #pickRandomPredictorThatCanBeAssigned} (so the covariate prior and the interaction constraints apply), then 
	 * the split value uniformly among the node's valid split values, then the direction of the missing data. A node whose
	 * rule cannot be drawn or that would leave a daughter with no records stays a leaf. The nodes are visited breadth first
	 * and the daughters get their records as in an accepted grow step, so the tree is ready for the Gibbs sampler.
	 * 
	 * @param stump		The stump to grow (with its data set, see {@link bartMachineTreeNode#setStumpData})
	 */
	protected void GrowTreeFromPrior(bartMachineTreeNode stump) {
		ArrayDeque<bartMachineTreeNode> to_visit = new ArrayDeque<bartMachineTreeNode>();
		to_visit.add(stump);
		while (!to_visit.isEmpty()){
			bartMachineTreeNode node = to_visit.poll();
			//the grow step's checks: enough records and at least one predictor that can split them
			if (node.n_eta < 2 || pAdj(node) == 0){
				continue;
			}
			if (StatToolbox.rand() >= alpha / Math.pow(1 + node.depth, beta)){
				continue;
			}
			node.splitAttributeM = pickRandomPredictorThatCanBeAssigned(node);
			node.splitValue = node.pickRandomSplitValue();
			node.sendMissingDataRight = bartMachineTreeNode.pickRandomDirectionForMissingData();
			if (node.splitValue == bartMachineTreeNode.BAD_FLAG_double){
				node.splitAttributeM = bartMachineTreeNode.BAD_FLAG_int;
				continue;
			}
			node.isLeaf = false;
			node.left = new bartMachineTreeNode(node);
			node.right = new bartMachineTreeNode(node);
			//give the daughters their records (and index arrays) now
			node.propagateDataByChangedRule();
			if (node.left.n_eta <= 0 || node.right.n_eta <= 0){
				bartMachineTreeNode.pruneTreeAt(node);
				continue;
			}
			to_visit.add(node.left);
			to_visit.add(node.right);
		}
	}

	
	/** 
	 * Initializes the leaf structure (the mean predictions) by setting them to zero (in the transformed scale, this is the center of the range).
	 * With dispersed starts, each leaf value is drawn from its prior N(hyper_mu_mu, hyper_sigsq_mu) instead, tree by tree and leaf
	 * by leaf from left to right, and the trees' yhats are set to the leaf values.
	 */
	protected void InitializeMus() {
		if (dispersed_starts){
			for (bartMachineTreeNode tree : gibbs_samples_of_bart_trees[0]){
				for (bartMachineTreeNode leaf : tree.getTerminalNodes()){
					leaf.y_pred = StatToolbox.sample_from_norm_dist(hyper_mu_mu, hyper_sigsq_mu);
					leaf.updateYHatsWithPrediction();
				}
			}
			return;
		}
		for (bartMachineTreeNode stump : gibbs_samples_of_bart_trees[0]){
			stump.y_pred = 0;
		}
	}
	
	/** Initializes the first variance value by drawing from the prior */
	protected void InitizializeSigsq() {
		gibbs_samples_of_sigsq[0] = StatToolbox.sample_from_inv_gamma(hyper_nu / 2, 2 / (hyper_nu * hyper_lambda));
		updateLogSigsqTable(gibbs_samples_of_sigsq[0]);
	}	
	
	/**
	 * this is the number of Gibbs samples after burn-in of this chain (with thinning, see {@link #setThin}, only every
	 * <code>thin</code>-th of them is kept)
	 */
	public int numSamplesAfterBurningAndThinning(){
		return num_gibbs_total_iterations - num_gibbs_burn_in;
	}

	public void setNumGibbsBurnIn(int num_gibbs_burn_in){
		this.num_gibbs_burn_in = num_gibbs_burn_in;
	}
	
	public void setNumGibbsTotalIterations(int num_gibbs_total_iterations){
		this.num_gibbs_total_iterations = num_gibbs_total_iterations;
	}
	
	/**
	 * Start this chain from trees drawn from the tree prior instead of from stumps (see {@link #GrowTreeFromPrior})
	 * 
	 * @param dispersed_starts	Whether to start from trees drawn from the prior
	 */
	public void setDispersedStarts(boolean dispersed_starts){
		this.dispersed_starts = dispersed_starts;
	}

	/**
	 * Keep only the last of every <code>thin</code> Gibbs samples after burn-in (see bartMachine_e_gibbs_base#sampleIsKept);
	 * the others are sampled in place and dropped like the burn-in samples
	 *
	 * @param thin	The thinning (1 keeps every sample after burn-in)
	 */
	public void setThin(int thin){
		if (thin < 1){
			throw new IllegalArgumentException("thin must be at least 1");
		}
		this.thin = thin;
	}
	
	/** see bartMachine_f_gibbs_internal and bartMachine_i_prior_cov_spec */
	public abstract int pickRandomPredictorThatCanBeAssigned(bartMachineTreeNode node);
	
	/** see bartMachine_f_gibbs_internal and bartMachine_i_prior_cov_spec */
	public abstract double pAdj(bartMachineTreeNode node);
	
	public void setSigsq(double fixed_sigsq){
		this.fixed_sigsq = fixed_sigsq;
	}
	
	public boolean[][] getAcceptRejectMH(){
		return accept_reject_mh;
	}
}
