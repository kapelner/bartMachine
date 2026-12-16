package bartMachine;

import java.io.Serializable;
import java.util.Arrays;

import jdk.incubator.vector.DoubleVector;

/**
 * This portion of the code performs everything in 
 * the Gibbs sampling except for the posterior sampling itself
 * 
 * @author Adam Kapelner and Justin Bleich
 */
@SuppressWarnings("serial")
public abstract class bartMachine_e_gibbs_base extends bartMachine_d_init implements Serializable{

	/**
	 * Fixed to the value Java computed for this class in bartMachine 1.4.4, so models saved with serialize = TRUE
	 * by 1.4.4 or later still load. Never change it: see the note in {@link Classifier}.
	 */
	private static final long serialVersionUID = 4981569282050986370L;

	/** Builds a BART model by unleashing the Gibbs sampler */
	public void Build() {
		//seed this chain's generator here, on the thread that runs the chain: every thread draws from its own generator
		//(with no seed, the chain gets a freshly seeded one)
		StatToolbox.setThreadRng(use_xoshiro, seed);
		SetupGibbsSampling();
		//the zeroth (initialization) sample is a post burn-in sample when there is no burn-in
		AccumulateInSampleEstimates(0);
		DoGibbsSampling();
		FlushSplitCachesAfterBuild();
	}	

	/** Run the Gibbs sampler for the total number of samples prespecified while flushing unneeded memory from the previous sample */
	protected void DoGibbsSampling(){
		while (gibbs_sample_num <= num_gibbs_total_iterations){			
			DoOneGibbsSample();
			//while this sample's trees still hold their in-sample predictions, add them to the in-sample sums
			AccumulateInSampleEstimates(gibbs_sample_num);
			//now flush the previous previous gibbs sample to not leak memory
			FlushDataForPreviousSample();
			//keep one previous for interaction constraints
//			if (gibbs_sample_num > 1) {
//				FlushDataForSample(gibbs_samples_of_bart_trees[gibbs_sample_num - 2]);
//			}			
			DeleteBurnInsOnPreviousSamples();
			gibbs_sample_num++;
		}
	}
	
	/** Run one Gibbs sample at the current sample number */ 
	protected void DoOneGibbsSample(){
		//stop early if this chain was cancelled because another chain failed (see ParallelTasks.invokeAll)
		if (Thread.currentThread().isInterrupted()){
			throw new java.util.concurrent.CancellationException("Gibbs chain " + (threadNum + 1) + " was cancelled at iteration " + gibbs_sample_num);
		}
		//this array is the array of trees for this given sample
		final bartMachineTreeNode[] bart_trees = new bartMachineTreeNode[num_trees];				
		final TreeArrayIllustration tree_array_illustration = new TreeArrayIllustration(gibbs_sample_num, unique_name);

		//we cycle over each tree and update it according to formulas 15, 16 on p274
		double[] R_j = new double[n];
		for (int t = 0; t < num_trees; t++){
			if (verbose){
				GibbsSampleDebugMessage(t);
			}
			R_j = SampleTree(gibbs_sample_num, t, bart_trees, tree_array_illustration);
			SampleMusWrapper(gibbs_sample_num, t);				
		}
		//now we have the last residual vector which we pass on to sample sigsq
		SampleSigsq(gibbs_sample_num, getResidualsFromFullSumModel(gibbs_sample_num, R_j));
		if (tree_illust){
			illustrate(tree_array_illustration);
		}
	}

	/** Print a Gibbs sample debug message */
	protected void GibbsSampleDebugMessage(int t) {
		if (t == 0 && gibbs_sample_num % 100 == 0){
			String message = "Iteration " + gibbs_sample_num + "/" + num_gibbs_total_iterations;
			if (num_cores > 1){
				message += "  thread: " + (threadNum + 1);
			}
			if (ON_WINDOWS){
				long mem_used = Runtime.getRuntime().totalMemory() - Runtime.getRuntime().freeMemory();
				long max_mem = Runtime.getRuntime().maxMemory();
				message += "  mem: " + TreeIllustration.one_digit_format.format(mem_used / 1000000.0) + "/" + TreeIllustration.one_digit_format.format(max_mem / 1000000.0) + "MB";
			}
			System.out.println(message);
		}
	}

	/** 
	 * A wrapper for sampling the mus (mean predictions at terminal nodes). This function implements part of the "residual diffing" explained in the paper.
	 * 
	 * @param sample_num	The current sample number of the Gibbs sampler
	 * @param t				The tree index number in 1...<code>num_trees</code>
	 * See Section 3.1 of Kapelner, A and Bleich, J. bartMachine: Machine Learning with Bayesian Additive Regression Trees. Journal of Statistical Software, 70(4), 2016
	 */
	protected void SampleMusWrapper(int sample_num, int t) {
		//The previous tree's yhats were already subtracted from sum_resids_vec in the pass of SampleTree that built R_j.
		//The leaf assignment below writes the new yhats and adds each leaf's prediction into sum_resids_vec at that
		//leaf's records (the leaves partition the records so each entry gets exactly one addition). Per entry this is 
		//the same arithmetic in the same order as subtracting the previous yhats and adding the new yhats in two 
		//separate passes, so sum_resids_vec is unchanged bit for bit.
		//If this sample's sum of trees is needed (see needSumOfTrees), the leaf assignment also adds the leaf predictions
		//into sum_of_trees_vec which starts at zero, tree by tree in tree order: exactly the sum that adding up the
		//trees' yhats afterwards gives
		if (t == 0){
			sum_of_trees_sample = -1;
			sum_of_trees_target = null;
			if (needSumOfTrees(sample_num)){
				if (sum_of_trees_vec == null || sum_of_trees_vec.length != n){
					sum_of_trees_vec = new double[n];
				}
				Arrays.fill(sum_of_trees_vec, 0.0);
				sum_of_trees_target = sum_of_trees_vec;
			}
		}
		bartMachineTreeNode tree = gibbs_samples_of_bart_trees[sample_num][t];

		double current_sigsq = gibbs_samples_of_sigsq[sample_num - 1];
		assignLeafValsBySamplingFromPosteriorMeanAndSigsqAndUpdateYhats(tree, current_sigsq);
		
		if (t == num_trees - 1 && sum_of_trees_target != null){
			sum_of_trees_sample = sample_num;
			sum_of_trees_target = null;
		}
	}
	
	/** the sum of the trees' yhats of one Gibbs sample accumulated during its leaf assignments (see SampleMusWrapper) */
	protected transient double[] sum_of_trees_vec;
	/** the Gibbs sample whose complete sum of trees is in <code>sum_of_trees_vec</code> (or -1 if none) */
	protected transient int sum_of_trees_sample = -1;
	/** while a sum of trees is accumulated, <code>sum_of_trees_vec</code>, which the leaf assignment adds the leaf predictions into (otherwise null) */
	protected transient double[] sum_of_trees_target;
	
	/**
	 * Should the sum of trees of this Gibbs sample be accumulated during the leaf assignments?
	 * 
	 * @param sample_num	The current sample number of the Gibbs sampler
	 * @return				True if it is used by {@link #AccumulateInSampleEstimates(int)}
	 */
	protected boolean needSumOfTrees(int sample_num) {
		return inSampleWillAccumulate(sample_num);
	}

	/**
	 * Is this Gibbs sample kept after the build? With thinning <code>thin</code> (see {@link #setThin}) the kept samples
	 * are the last of every <code>thin</code> post burn-in samples: <code>num_gibbs_burn_in + thin - 1</code>,
	 * <code>num_gibbs_burn_in + 2 thin - 1</code>, ... (with <code>thin = 1</code>, every post burn-in sample). The trees
	 * of a kept sample are never modified once the sample is drawn, while those of a sample that is not kept (burn-in
	 * or thinned out) are sampled in place to give the next sample's trees (see {@link #SampleTree}).
	 *
	 * @param sample_num	The index of the Gibbs sample
	 * @return				True if it is a kept sample
	 */
	protected boolean sampleIsKept(int sample_num) {
		return sample_num >= num_gibbs_burn_in && (sample_num - num_gibbs_burn_in) % thin == thin - 1;
	}

	/**
	 * Flushes the data of the trees of the previous Gibbs sample (see {@link #FlushDataForSample}) except the trees that
	 * were sampled in place and so are also the current sample's trees
	 */
	private void FlushDataForPreviousSample() {
		bartMachineTreeNode[] previous_trees = gibbs_samples_of_bart_trees[gibbs_sample_num - 1];
		bartMachineTreeNode[] current_trees = gibbs_samples_of_bart_trees[gibbs_sample_num];
		for (int t = 0; t < previous_trees.length; t++){
			if (current_trees == null || previous_trees[t] != current_trees[t]){
				previous_trees[t].flushNodeData();
			}
		}
	}

	/** deletes from memory tree Gibbs samples that are not kept (the burn-in and, with thinning, the thinned out samples) */
	private void DeleteBurnInsOnPreviousSamples() {
		if (gibbs_sample_num >= 2 && !sampleIsKept(gibbs_sample_num - 2)){
			gibbs_samples_of_bart_trees[gibbs_sample_num - 2] = null;
		}
	}

	/**
	 * A wrapper that is responsible for drawing variance values
	 *  
	 * @param sample_num	The current sample number of the Gibbs sampler
	 * @param es			The vector of residuals at this point in the Gibbs chain
	 */
	protected void SampleSigsq(int sample_num, double[] es) {
		double sigsq = drawSigsqFromPosterior(sample_num, es);
		gibbs_samples_of_sigsq[sample_num] = sigsq;
		updateLogSigsqTable(sigsq);
	}
	
	/**
	 * This function calculates the residuals from the sum-of-trees model using the diff trick explained in the paper
	 * 
	 * @param sample_num	The current sample number of the Gibbs sampler
	 * @param R_j			The residuals of the model save the last tree's contribution
	 * @return				The vector of residuals at this point in the Gibbs chain
	 * See Section 3.1 of Kapelner, A and Bleich, J. bartMachine: Machine Learning with Bayesian Additive Regression Trees. Journal of Statistical Software, 70(4), 2016
	 */
	protected double[] getResidualsFromFullSumModel(int sample_num, double[] R_j){	
		//all we need to do is subtract the last tree's yhats now
		bartMachineTreeNode last_tree = gibbs_samples_of_bart_trees[sample_num][num_trees - 1];
		for (int i = 0; i < n; i++){
			R_j[i] -= last_tree.yhats[i];
		}
		return R_j;
	}
	
	/**
	 * A wrapper for sampling one tree during the Gibbs sampler
	 * 
	 * @param sample_num					The current sample number of the Gibbs sampler
	 * @param t								The current tree to be sampled
	 * @param trees							The trees in this Gibbs sampler
	 * @param tree_array_illustration		The tree array (for debugging purposes only)
	 * @return								The responses minus the sum of the trees' contribution up to this point
	 */
	protected double[] SampleTree(int sample_num, int t, bartMachineTreeNode[] trees, TreeArrayIllustration tree_array_illustration) {
		//first copy the tree from the previous gibbs position. The copy is only needed if the previous sample is kept
		//(a post burn-in sample, whose trees must stay as they are): a burn-in sample is discarded so its tree is
		//sampled in place, after resetting the fields a clone would not have copied (see updateWithNewResponsesRecursively)
		final bartMachineTreeNode old_jth_tree = gibbs_samples_of_bart_trees[sample_num - 1][t];
		final boolean sample_in_place = !sampleIsKept(sample_num - 1);
		final bartMachineTreeNode copy_of_old_jth_tree = sample_in_place ? old_jth_tree : old_jth_tree.clone();
		
		//okay so first we need to get "y" that this tree sees. This is defined as R_j in formula 12 on p274
		//just go to sum_residual_vec and subtract it from y_trans
		//the buffer is reused across trees and samples: once this tree's mus are sampled its node sums are never
		//recomputed from R_j (the next Gibbs sample updates its clone with a new R_j first)
		if (R_j_buffer == null || R_j_buffer.length != n){
			R_j_buffer = new double[n];
		}
		double[] R_j = R_j_buffer;
		//in the same pass, subtract the previous tree's yhats out of sum_resids_vec (formerly a separate pass in
		//SampleMusWrapper): nothing reads sum_resids_vec until the new mus are added back in SampleMusWrapper and 
		//the old tree's yhats (the array the clone shares) are not overwritten before then
		final double[] old_yhats = copy_of_old_jth_tree.yhats;
		var species = DoubleVector.SPECIES_PREFERRED;
		int i = 0;
		int upperBound = species.loopBound(n);
		for (; i < upperBound; i += species.length()) {
			var v_y = DoubleVector.fromArray(species, y_trans, i);
			var v_sum = DoubleVector.fromArray(species, sum_resids_vec, i);
			var v_yhat = DoubleVector.fromArray(species, old_yhats, i);
			v_y.sub(v_sum).add(v_yhat).intoArray(R_j, i);
			v_sum.sub(v_yhat).intoArray(sum_resids_vec, i);
		}
		for (; i < n; i++){
			double sum_i = sum_resids_vec[i];
			double old_yhat_i = old_yhats[i];
			R_j[i] = y_trans[i] - sum_i + old_yhat_i;
			sum_resids_vec[i] = sum_i - old_yhat_i;
		}
		
		//now, (important!) set the R_j's as this tree's data.
		//(the tree illustrations read the node averages after all trees are sampled so they need their own copy)
		copy_of_old_jth_tree.updateWithNewResponsesRecursively(tree_illust ? R_j.clone() : R_j, sample_in_place);
		
		//sample from T_j | R_j, \sigma
		//now we will run one M-H step on this tree with the y as the R_j
		bartMachineTreeNode new_jth_tree = metroHastingsPosteriorTreeSpaceIteration(copy_of_old_jth_tree, t, accept_reject_mh, accept_reject_mh_steps);
		
		//add it to the vector of current sample's trees
		trees[t] = new_jth_tree;
		
		//now set the new trees in the gibbs sample pantheon
		gibbs_samples_of_bart_trees[sample_num] = trees;
		tree_array_illustration.AddTree(new_jth_tree);		
		//return the updated residuals
		return R_j;
	}
	
	protected abstract double drawSigsqFromPosterior(int sample_num, double[] es);
	
	protected abstract bartMachineTreeNode metroHastingsPosteriorTreeSpaceIteration(bartMachineTreeNode copy_of_old_jth_tree, int t, boolean[][] accept_reject_mh, char[][] accept_reject_mh_steps);

	protected abstract void assignLeafValsBySamplingFromPosteriorMeanAndSigsqAndUpdateYhats(bartMachineTreeNode node, double current_sigsq);
	
	/** whether the in-sample posterior mean is to be computed during the Gibbs sampling */
	private transient boolean in_sample_requested;
	/** how many of this chain's post burn-in samples are part of the pooled posterior */
	private transient int in_sample_num_samples_to_accumulate;
	/** how many of this chain's post burn-in samples have been added to the in-sample sums */
	private transient int in_sample_num_samples_accumulated;
	/** the running sums of the in-sample predictions over the post burn-in samples (high and low parts of a double-double) */
	private transient double[] in_sample_sum_hi;
	private transient double[] in_sample_sum_lo;
	/** scratch space for the sum-of-trees in-sample predictions of one Gibbs sample */
	private transient double[] in_sample_yt;
	/** set if the in-sample predictions could not be computed during sampling (the caller should then evaluate the training data the usual way) */
	private transient boolean in_sample_failed;
	
	/**
	 * Asks this Gibbs chain to compute the sums of its post burn-in in-sample predictions while sampling. This avoids
	 * re-evaluating the entire forest on the training data after the model is built. As the trees are grown on exactly
	 * the training records the caller holds, the trees' <code>yhats</code> are exactly the predictions
	 * {@link bartMachineRegressionMultThread#getGibbsSamplesForPrediction} returns for the training records.
	 * 
	 * @param num_samples_to_accumulate			How many of this chain's post burn-in samples are part of the pooled posterior
	 */
	protected void setInSampleAccumulation(int num_samples_to_accumulate) {
		in_sample_requested = true;
		in_sample_num_samples_to_accumulate = num_samples_to_accumulate;
		in_sample_num_samples_accumulated = 0;
		in_sample_sum_hi = new double[n];
		in_sample_sum_lo = new double[n];
		in_sample_yt = new double[n];
		in_sample_failed = false;
	}
	
	/**
	 * Adds the in-sample predictions of one Gibbs sample to the running sums if it is a kept sample that is part of
	 * the pooled posterior. This must be called while the sample's trees still carry their <code>yhats</code>, i.e. before
	 * the next Gibbs sample is drawn. The sum of trees for record i is accumulated in the same tree order and with the same
	 * arithmetic as {@link bartMachineTreeNode#evaluateBatch} so each prediction is identical to the one obtained by evaluating
	 * the training records after the build.
	 * 
	 * @param sample_num	The index of the Gibbs sample
	 */
	protected void AccumulateInSampleEstimates(int sample_num) {
		if (!inSampleWillAccumulate(sample_num)){
			return;
		}
		bartMachineTreeNode[] trees = gibbs_samples_of_bart_trees[sample_num];
		if (trees == null){
			in_sample_failed = true;
			return;
		}
		double[] yt = in_sample_yt;
		//the sum of trees accumulated during this sample's leaf assignments is the same sum computed here otherwise
		boolean summed = sum_of_trees_sample == sample_num;
		if (summed){
			System.arraycopy(sum_of_trees_vec, 0, yt, 0, n);
		}
		else {
			Arrays.fill(yt, 0.0);
		}
		for (int t = 0; t < num_trees; t++){
			bartMachineTreeNode tree = trees[t];
			if (tree == null || tree.yhats == null || tree.yhats.length != n){
				in_sample_failed = true;
				return;
			}
			//the yhats are the tree's leaf predictions for the training records
			if (!summed){
				addInPlace(yt, tree.yhats);
			}
		}
		transformInSampleSumOfTrees(yt);
		for (int i = 0; i < n; i++){
			double s = in_sample_sum_hi[i] + yt[i];
			in_sample_sum_lo[i] += twoSumError(in_sample_sum_hi[i], yt[i], s);
			in_sample_sum_hi[i] = s;
		}
		in_sample_num_samples_accumulated++;
	}
	
	/**
	 * Will this Gibbs sample be added to the in-sample sums by {@link #AccumulateInSampleEstimates(int)}?
	 * 
	 * @param sample_num	The index of the Gibbs sample
	 * @return				True if it is a post burn-in sample that is part of the pooled posterior and the in-sample sums are wanted
	 */
	protected boolean inSampleWillAccumulate(int sample_num) {
		if (!in_sample_requested || in_sample_failed){
			return false;
		}
		//the post burn-in samples are those with indices num_gibbs_burn_in, ..., num_gibbs_total_iterations - 1, of which
		//the kept ones (see sampleIsKept) have kept index (sample_num - num_gibbs_burn_in) / thin (see
		//bartMachineRegressionMultThread#ConstructBurnedChainForTreesAndOtherInformation)
		return !(sample_num < num_gibbs_burn_in || sample_num >= num_gibbs_total_iterations || !sampleIsKept(sample_num) ||
				(sample_num - num_gibbs_burn_in) / thin >= in_sample_num_samples_to_accumulate);
	}
	
	/**
	 * Converts the sum-of-trees in-sample predictions of one Gibbs sample to the scale of the posterior predictions
	 * (the original response scale for regression)
	 * 
	 * @param yt	The sum-of-trees predictions which are overwritten
	 */
	protected void transformInSampleSumOfTrees(double[] yt) {
		un_transform_y_batch(yt, yt);
	}
	
	/** @return	The high parts of the in-sample sums or <code>null</code> if they could not be computed */
	protected double[] getInSampleSumHi() {
		return in_sample_failed ? null : in_sample_sum_hi;
	}
	
	/** @return	The low parts of the in-sample sums or <code>null</code> if they could not be computed */
	protected double[] getInSampleSumLo() {
		return in_sample_failed ? null : in_sample_sum_lo;
	}
	
	/** @return	The number of post burn-in samples in the in-sample sums */
	protected int getInSampleNumSamplesAccumulated() {
		return in_sample_num_samples_accumulated;
	}
	
	/** Release the memory used to compute the in-sample sums */
	protected void flushInSampleData() {
		in_sample_requested = false;
		in_sample_sum_hi = null;
		in_sample_sum_lo = null;
		in_sample_yt = null;
	}
	
	/**
	 * The exact rounding error of the floating point sum <code>s = a + b</code> (Knuth's TwoSum) 
	 * so that a + b = s + error exactly
	 */
	protected static double twoSumError(double a, double b, double s) {
		double b_virtual = s - a;
		return (a - (s - b_virtual)) + (b - b_virtual);
	}
	
	/**
	 * Divides the double-double number <code>hi + lo</code> by <code>d</code> and rounds to a double
	 * (this is the correctly rounded quotient except in rare near-halfway cases)
	 */
	protected static double doubleDoubleDivide(double hi, double lo, double d) {
		double s = hi + lo;
		double e = twoSumError(hi, lo, s);
		double q = s / d;
		double r = Math.fma(-q, d, s) + e;
		return q + r / d;
	}
	
	protected static void addInPlace(double[] target, double[] addend) {
		var species = DoubleVector.SPECIES_PREFERRED;
		int i = 0;
		int upperBound = species.loopBound(target.length);
		for (; i < upperBound; i += species.length()) {
			var v_target = DoubleVector.fromArray(species, target, i);
			var v_addend = DoubleVector.fromArray(species, addend, i);
			v_target.add(v_addend).intoArray(target, i);
		}
		for (; i < target.length; i++){
			target[i] += addend[i];
		}
	}

}
