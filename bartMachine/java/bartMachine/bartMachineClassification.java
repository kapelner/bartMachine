package bartMachine;

import java.io.Serializable;

import OpenSourceExtensions.StatUtil;

/**
 * The class that is instantiated to build a binary classification BART model
 * 
 * @author Adam Kapelner and Justin Bleich
 *
 */
@SuppressWarnings("serial")
public class bartMachineClassification extends bartMachineRegression implements Serializable{

	/**
	 * Fixed to the value Java computed for this class in bartMachine 1.4.4, so models saved with serialize = TRUE
	 * by 1.4.4 or later still load. Never change it: see the note in {@link Classifier}.
	 */
	private static final long serialVersionUID = 2767626197515678818L;

	public bartMachineClassification() {
		super();		
	}

	/**
	 * A Gibbs sample for binary classification BART is a little different
	 * than for regression BART. We no longer sample sigsq's. We instead {@link #SampleZs()},
	 * the latent variables that allow us to estimate the prob(Y = 1).
	 */
	protected void DoOneGibbsSample(){
		//this array is the array of trees for this given sample
		final bartMachineTreeNode[] bart_trees = new bartMachineTreeNode[num_trees];				
		final TreeArrayIllustration tree_array_illustration = new TreeArrayIllustration(gibbs_sample_num, unique_name);

		//get Z's
		if (SampleZs()) {return;}
//		System.out.println("g = " + gibbs_sample_num + " y_trans = " + Tools.StringJoin(y_trans));
		for (int t = 0; t < num_trees; t++){
			if (verbose){
				GibbsSampleDebugMessage(t);
			}
			SampleTree(gibbs_sample_num, t, bart_trees, tree_array_illustration);
			SampleMusWrapper(gibbs_sample_num, t);				
		}
		if (tree_illust){
			illustrate(tree_array_illustration);
		}		
	}
	
	/** We sample the latent variables, Z, for each of the n observations
	 * 
	 * The sum-of-trees prediction for each record is the running sum of the trees' <code>yhats</code> (their leaf predictions
	 * for the training records) kept by the Gibbs sampler. Since version 1.4.5 it is not re-added tree by tree, so it can 
	 * differ from that sum in the last bits. If a tree prediction is infinite or NaN, the Z's of the records before the 
	 * first such record are sampled and we return true, as when evaluating each record in turn.
	 * 
	 * See Section 2.3 of Kapelner, A and Bleich, J. bartMachine: Machine Learning with Bayesian Additive Regression Trees. Journal of Statistical Software, 70(4), 2016
	 */
	private boolean SampleZs() {
		bartMachineTreeNode[] trees = gibbs_samples_of_bart_trees[gibbs_sample_num - 1];
		//the running sum of the trees' yhats that the Gibbs sampler keeps for the residuals (see SampleTree and
		//SampleMusWrapper): after the previous sample's last tree it holds that sample's sum of trees at every record
		final double[] g_x = sum_resids_vec;
		//a non-finite tree prediction makes the sum non-finite so we only need to check the trees for records with non-finite sums
		int first_bad_record = n;
		for (int i = 0; i < n; i++){
			if (!Double.isFinite(g_x[i])){
				for (int t = 0; t < num_trees; t++){
					double g_x_i_t = trees[t].yhats[i];
					if (Double.isInfinite(g_x_i_t) || Double.isNaN(g_x_i_t)){
						first_bad_record = i;
						break;
					}
				}
				if (first_bad_record < n){
					break;
				}
			}
		}
		for (int i = 0; i < first_bad_record; i++){
			//y_trans is the Z's from the paper
			y_trans[i] = SampleZi(g_x[i], y_orig[i]);
		}
		return first_bad_record < n;
	}

	/** We sample one latent variable, Z_i
	 * 
	 * See Section 2.3 of Kapelner, A and Bleich, J. bartMachine: Machine Learning with Bayesian Additive Regression Trees. Journal of Statistical Software, 70(4), 2016
	 */
	private double SampleZi(double g_x_i, double y_i) {
		//Z_i ~ N(g_x_i, 1) truncated to Z_i > 0 if y_i = 1 and to Z_i < 0 if y_i = 0, i.e. Z_i = g_x_i + X with X >= -g_x_i, 
		//or Z_i = g_x_i - X with X >= g_x_i, for X ~ N(0, 1) drawn by rejection (since version 1.4.5)
		if (y_i == 1){
			double x = StatToolbox.sample_from_lower_truncated_std_norm(-g_x_i);
			if (!Double.isNaN(x)){
				return g_x_i + x;
			}
		}
		else if (y_i == 0){
			double x = StatToolbox.sample_from_lower_truncated_std_norm(g_x_i);
			if (!Double.isNaN(x)){
				return g_x_i - x;
			}
		}
		return SampleZiByInverseCdf(g_x_i, y_i);
	}

	/** The inverse-cdf draw of Z_i used before version 1.4.5, now only a fallback if the rejection sampler gives up */
	private double SampleZiByInverseCdf(double g_x_i, double y_i) {
		double u = StatToolbox.rand();
		if (y_i == 1){ 
			double p_i = StatUtil.normal_cdf(-g_x_i);
//			System.out.println("       u = " + u + ", g_x_i = " + g_x_i + ", p_i = " + p_i + ", (1 - u) * p_i = " + ((1 - u) * p_i) + ", (1 - u) * p_i + u = " + ((1 - u) * p_i + u));
			return g_x_i + StatUtil.getInvCDF((1 - u) * p_i + u);
		} 
		else if (y_i == 0){
			double p_i = StatUtil.normal_cdf(g_x_i);
//			System.out.println("       u = " + u + ", g_x_i = " + g_x_i + ", p_i = " + p_i + ", (1 - u) * p_i = " + ((1 - u) * p_i) + ", (1 - u) * p_i + u = " + ((1 - u) * p_i + u));
			return g_x_i - StatUtil.getInvCDF((1 - u) * p_i + u);
		}
		//never end the JVM (and with it the R session): throw, so the caller gets a catchable error
		throw new IllegalStateException("classification response must be 0 or 1 but is " + y_i);
	}

	/** A dummy value for the unused sigsq's in binary classification BART */
	private static final double SIGSQ_FOR_PROBIT = 1;
	/** 
	 * Sets up Gibbs sampling. We should also blank out the vector <code>gibbs_samples_of_sigsq</code> with dummy values.
	 */
	protected void SetupGibbsSampling(){
		super.SetupGibbsSampling();
		//all sigsqs are now 1 all the time
		for (int g = 0; g < num_gibbs_total_iterations; g++){
			gibbs_samples_of_sigsq[g] = SIGSQ_FOR_PROBIT;
		}
		updateLogSigsqTable(SIGSQ_FOR_PROBIT);
	}

	/**
	 * Calculates the hyperparameters needed for binary classifcation BART.
	 * This only need <code>hyper_sigsq_mu</code>
	 */
	protected void calculateHyperparameters() {
		hyper_mu_mu = 0;
		hyper_sigsq_mu = Math.pow(3 / (hyper_k * Math.sqrt(num_trees)), 2);	
	}		
	
	protected void transformResponseVariable() {
		y_trans = new double[y_orig.length]; //do nothing		
	}	
	
	/** For binary classification the in-sample predictions are the probability estimates */
	@Override
	protected void transformInSampleSumOfTrees(double[] yt) {
		for (int i = 0; i < yt.length; i++){
			yt[i] = StatUtil.normal_cdf(yt[i]);
		}
	}
	
	public double un_transform_y(double yt_i){
		return yt_i; //do nothing
	}	

	@Override
	public void un_transform_y_batch(double[] yt, double[] y_out) {
		if (yt == y_out) {
			return;
		}
		System.arraycopy(yt, 0, y_out, 0, yt.length);
	}
}
