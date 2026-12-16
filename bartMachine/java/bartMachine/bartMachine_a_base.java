package bartMachine;

import java.io.Serializable;

/**
 * The base class for any BART implementation. Contains
 * mostly instance variables and settings for the algorithm
 * 
 * @author Adam Kapelner and Justin Bleich
 */
@SuppressWarnings("serial")
public abstract class bartMachine_a_base extends Classifier implements Serializable {

	/**
	 * Fixed to the value Java computed for this class in bartMachine 1.4.4, so models saved with serialize = TRUE
	 * by 1.4.4 or later still load. Never change it: see the note in {@link Classifier}.
	 */
	private static final long serialVersionUID = 6117843958070523464L;

	/** all Gibbs samples for burn-in and post burn-in where each entry is a vector of pointers to the <code>num_trees</code> trees in the sum-of-trees model */
	protected bartMachineTreeNode[][] gibbs_samples_of_bart_trees;
	/** Gibbs samples post burn-in where each entry is a vector of pointers to the <code>num_trees</code> trees in the sum-of-trees model */
	protected bartMachineTreeNode[][] gibbs_samples_of_bart_trees_after_burn_in;
	/** Gibbs samples for burn-in and post burn-in of the variances */
	protected double[] gibbs_samples_of_sigsq;
	/** Gibbs samples for post burn-in of the variances */
	protected double[] gibbs_samples_of_sigsq_after_burn_in;
	/** a record of whether each Gibbs sample accepted or rejected the MH step within each of the <code>num_trees</code> trees */
	protected boolean[][] accept_reject_mh;
	/** a record of the proposal of each Gibbs sample within each of the <code>m</code> trees: G, P or C for "grow", "prune", "change" */
	protected char[][] accept_reject_mh_steps;

	/** the number of trees in our sum-of-trees model */
	protected int num_trees;
	/** how many Gibbs samples we burn-in for */
	protected int num_gibbs_burn_in;
	/** how many total Gibbs samples in a BART model creation */
	protected int num_gibbs_total_iterations;

	/** the current thread being used to run this Gibbs sampler */
	protected int threadNum;
	/** how many CPU cores to use during model creation */
	protected int num_cores;
	/** 
	 * whether or not we use the memory cache feature
	 * 
	 * See Section 3.1 of Kapelner, A and Bleich, J. bartMachine: Machine Learning with Bayesian Additive Regression Trees. Journal of Statistical Software, 70(4), 2016
	 */
	protected boolean mem_cache_for_speed;	
	/** saves indices in nodes (useful for computing weights) */
	protected boolean flush_indices_to_save_ram;
	/** should we print stuff out to screen? */
	protected boolean verbose = true;
	
	/** the seed for the random number generator */
	protected Long seed;

	/** whether or not to use the Xoshiro256PlusPlus random number generator */
	protected boolean use_xoshiro;

	/** the training data pre-ranked for tabulating the valid split values at nodes (only needed while building) */
	private transient SplitValueRanks split_value_ranks;
	
	/** a reusable buffer of length n that the tree nodes gather their responses into to compute sums (avoids per-node allocation) */
	private transient double[] node_responses_scratch;
	/** a reusable buffer of length n for the responses each tree sees (R_j) during the Gibbs sampler (avoids allocation per tree per sample) */
	protected transient double[] R_j_buffer;
	
	/**
	 * Gets the reusable scratch buffer the tree nodes use to gather their responses
	 * 
	 * @return	A buffer of length at least n (its contents are arbitrary)
	 */
	protected double[] getNodeResponsesScratch() {
		if (node_responses_scratch == null || node_responses_scratch.length < n){
			node_responses_scratch = new double[n];
		}
		return node_responses_scratch;
	}
	
	/** reusable buffers of length n into which a node's records are partitioned among its daughters (see {@link bartMachineTreeNode#propagateDataToLeafDaughtersDeferred}) */
	private transient int[] partition_scratch_indices_left;
	private transient int[] partition_scratch_indices_right;
	private transient double[] partition_scratch_responses_left;
	private transient double[] partition_scratch_responses_right;
	
	/** @return	A reusable buffer of length at least n for the indices of a left daughter */
	protected int[] getPartitionScratchIndicesLeft() {
		if (partition_scratch_indices_left == null || partition_scratch_indices_left.length < n){
			partition_scratch_indices_left = new int[n];
		}
		return partition_scratch_indices_left;
	}
	
	/** @return	A reusable buffer of length at least n for the indices of a right daughter */
	protected int[] getPartitionScratchIndicesRight() {
		if (partition_scratch_indices_right == null || partition_scratch_indices_right.length < n){
			partition_scratch_indices_right = new int[n];
		}
		return partition_scratch_indices_right;
	}
	
	/** @return	A reusable buffer of length at least n for the responses of a left daughter */
	protected double[] getPartitionScratchResponsesLeft() {
		if (partition_scratch_responses_left == null || partition_scratch_responses_left.length < n){
			partition_scratch_responses_left = new double[n];
		}
		return partition_scratch_responses_left;
	}
	
	/** @return	A reusable buffer of length at least n for the responses of a right daughter */
	protected double[] getPartitionScratchResponsesRight() {
		if (partition_scratch_responses_right == null || partition_scratch_responses_right.length < n){
			partition_scratch_responses_right = new double[n];
		}
		return partition_scratch_responses_right;
	}


	/** Remove unnecessary data from the Gibbs chain to conserve RAM */
	protected void FlushData() {
		for (bartMachineTreeNode[] bart_trees : gibbs_samples_of_bart_trees){
			FlushDataForSample(bart_trees);
		}	
	}
	
	/** Remove unnecessary data from an individual Gibbs sample */
	protected void FlushDataForSample(bartMachineTreeNode[] bart_trees) {
		for (bartMachineTreeNode tree : bart_trees){
			tree.flushNodeData();
		}
	}	

	/**
	 * The training data pre-ranked for tabulating the valid split values at nodes. It is built
	 * on first use and released at the end of model building.
	 * 
	 * @return	The pre-ranked training data
	 */
	protected SplitValueRanks getSplitValueRanks() {
		if (split_value_ranks == null){
			split_value_ranks = new SplitValueRanks(X_y_by_col, n, p);
		}
		return split_value_ranks;
	}
	
	/** Release the split rule caches of the final Gibbs sample (earlier samples were flushed during sampling) and the pre-ranked training data */
	protected void FlushSplitCachesAfterBuild() {
		bartMachineTreeNode[] bart_trees = gibbs_samples_of_bart_trees[gibbs_samples_of_bart_trees.length - 1];
		if (bart_trees != null){
			for (bartMachineTreeNode tree : bart_trees){
				if (tree != null){
					tree.clearRulesAndSplitCacheRecursively();
				}
			}
		}
		split_value_ranks = null;
	}

	/** Must be implemented, but does nothing */
	public void StopBuilding(){}	

	public void setThreadNum(int threadNum) {
		this.threadNum = threadNum;
	}
	
	public void setVerbose(boolean verbose){
		this.verbose = verbose;
	}
	
	public void setTotalNumThreads(int num_cores) {
		this.num_cores = num_cores;
	}

	public void setMemCacheForSpeed(boolean mem_cache_for_speed){
		this.mem_cache_for_speed = mem_cache_for_speed;
	}
	
	public void setFlushIndicesToSaveRAM(boolean flush_indices_to_save_ram) {
		this.flush_indices_to_save_ram = flush_indices_to_save_ram;
	}

	public void setNumTrees(int m){
		this.num_trees = m;
	}

	public void setSeed(int seed){
		this.seed = (long)seed;
	}

	public void setUseXoshiro(boolean use_xoshiro){
		this.use_xoshiro = use_xoshiro;
	}
}
