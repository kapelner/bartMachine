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

	/** Builds a BART model by unleashing the Gibbs sampler */
	public void Build() {
		StatToolbox.setUseXoshiro(use_xoshiro);
		if (seed != null) {
			StatToolbox.setSeed(seed);
		}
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
			FlushDataForSample(gibbs_samples_of_bart_trees[gibbs_sample_num - 1]);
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
	 * See Section 3.1 of Kapelner, A and Bleich, J. bartMachine: A Powerful Tool for Machine Learning in R. ArXiv e-prints, 2013
	 */
	protected void SampleMusWrapper(int sample_num, int t) {
		bartMachineTreeNode previous_tree = gibbs_samples_of_bart_trees[sample_num - 1][t];
		//subtract out previous tree's yhats
		subtractInPlace(sum_resids_vec, previous_tree.yhats);
		bartMachineTreeNode tree = gibbs_samples_of_bart_trees[sample_num][t];

		double current_sigsq = gibbs_samples_of_sigsq[sample_num - 1];
		assignLeafValsBySamplingFromPosteriorMeanAndSigsqAndUpdateYhats(tree, current_sigsq);
		
		//after mus are sampled, we need to update the sum_resids_vec
		//add in current tree's yhats		
		addInPlace(sum_resids_vec, tree.yhats);
	}

	/** deletes from memory tree Gibbs samples in the burn-in portion of the chain */
	private void DeleteBurnInsOnPreviousSamples() {
		if (gibbs_sample_num <= num_gibbs_burn_in + 1 && gibbs_sample_num >= 2){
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
	 * See Section 3.1 of Kapelner, A and Bleich, J. bartMachine: A Powerful Tool for Machine Learning in R. ArXiv e-prints, 2013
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
		//first copy the tree from the previous gibbs position
		final bartMachineTreeNode copy_of_old_jth_tree = gibbs_samples_of_bart_trees[sample_num - 1][t].clone();
		
		//okay so first we need to get "y" that this tree sees. This is defined as R_j in formula 12 on p274
		//just go to sum_residual_vec and subtract it from y_trans
		//the buffer is reused across trees and samples: once this tree's mus are sampled its node sums are never
		//recomputed from R_j (the next Gibbs sample updates its clone with a new R_j first)
		if (R_j_buffer == null || R_j_buffer.length != n){
			R_j_buffer = new double[n];
		}
		double[] R_j = R_j_buffer;
		var species = DoubleVector.SPECIES_PREFERRED;
		int i = 0;
		int upperBound = species.loopBound(n);
		for (; i < upperBound; i += species.length()) {
			var v_y = DoubleVector.fromArray(species, y_trans, i);
			var v_sum = DoubleVector.fromArray(species, sum_resids_vec, i);
			var v_yhat = DoubleVector.fromArray(species, copy_of_old_jth_tree.yhats, i);
			v_y.sub(v_sum).add(v_yhat).intoArray(R_j, i);
		}
		for (; i < n; i++){
			R_j[i] = y_trans[i] - sum_resids_vec[i] + copy_of_old_jth_tree.yhats[i];
		}
		
		//now, (important!) set the R_j's as this tree's data.
		//(the tree illustrations read the node averages after all trees are sampled so they need their own copy)
		copy_of_old_jth_tree.updateWithNewResponsesRecursively(tree_illust ? R_j.clone() : R_j);
		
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
	 * Adds the in-sample predictions of one Gibbs sample to the running sums if it is a post burn-in sample that is part of 
	 * the pooled posterior. This must be called while the sample's trees still carry their <code>yhats</code>, i.e. before
	 * the next Gibbs sample is drawn. The sum of trees for record i is accumulated in the same tree order and with the same
	 * arithmetic as {@link bartMachineTreeNode#evaluateBatch} so each prediction is identical to the one obtained by evaluating
	 * the training records after the build.
	 * 
	 * @param sample_num	The index of the Gibbs sample
	 */
	protected void AccumulateInSampleEstimates(int sample_num) {
		if (!in_sample_requested || in_sample_failed){
			return;
		}
		//the post burn-in samples are those with indices num_gibbs_burn_in, ..., num_gibbs_total_iterations - 1 (see bartMachineRegressionMultThread#ConstructBurnedChainForTreesAndOtherInformation)
		if (sample_num < num_gibbs_burn_in || sample_num >= num_gibbs_total_iterations || sample_num - num_gibbs_burn_in >= in_sample_num_samples_to_accumulate){
			return;
		}
		bartMachineTreeNode[] trees = gibbs_samples_of_bart_trees[sample_num];
		if (trees == null){
			in_sample_failed = true;
			return;
		}
		double[] yt = in_sample_yt;
		Arrays.fill(yt, 0.0);
		for (int t = 0; t < num_trees; t++){
			bartMachineTreeNode tree = trees[t];
			if (tree == null || tree.yhats == null || tree.yhats.length != n){
				in_sample_failed = true;
				return;
			}
			//the yhats are the tree's leaf predictions for the training records
			addInPlace(yt, tree.yhats);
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
	
	private static void subtractInPlace(double[] target, double[] subtrahend) {
		var species = DoubleVector.SPECIES_PREFERRED;
		int i = 0;
		int upperBound = species.loopBound(target.length);
		for (; i < upperBound; i += species.length()) {
			var v_target = DoubleVector.fromArray(species, target, i);
			var v_sub = DoubleVector.fromArray(species, subtrahend, i);
			v_target.sub(v_sub).intoArray(target, i);
		}
		for (; i < target.length; i++){
			target[i] -= subtrahend[i];
		}
	}
}
