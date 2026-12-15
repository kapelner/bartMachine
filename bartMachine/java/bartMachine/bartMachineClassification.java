package bartMachine;

import java.io.Serializable;
import java.util.Arrays;

import OpenSourceExtensions.StatUtil;

/**
 * The class that is instantiated to build a binary classification BART model
 * 
 * @author Adam Kapelner and Justin Bleich
 *
 */
@SuppressWarnings("serial")
public class bartMachineClassification extends bartMachineRegression implements Serializable{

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
	
	/** scratch space for the sum-of-trees predictions of the previous Gibbs sample at the training records */
	private transient double[] g_x;
	
	/** We sample the latent variables, Z, for each of the n observations
	 * 
	 * The sum-of-trees prediction for each record is assembled from the trees' <code>yhats</code> (their leaf predictions
	 * for the training records) in tree order starting from zero, which is exactly the sum obtained by evaluating each tree 
	 * on each training record. If a tree prediction is infinite or NaN, the Z's of the records before the first such record
	 * are sampled and we return true, as when evaluating each record in turn.
	 * 
	 * See Section 2.3 of Kapelner, A and Bleich, J. bartMachine: A Powerful Tool for Machine Learning in R. ArXiv e-prints, 2013
	 */
	private boolean SampleZs() {
		bartMachineTreeNode[] trees = gibbs_samples_of_bart_trees[gibbs_sample_num - 1];
		final double[] g_x;
		if (sum_of_trees_sample == gibbs_sample_num - 1){
			//the same sum accumulated tree by tree during the previous sample's leaf assignments (see SampleMusWrapper)
			g_x = sum_of_trees_vec;
		}
		else {
			if (this.g_x == null || this.g_x.length != n){
				this.g_x = new double[n];
			}
			g_x = this.g_x;
			Arrays.fill(g_x, 0.0);
			for (int t = 0; t < num_trees; t++){
				addInPlace(g_x, trees[t].yhats);
			}
		}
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
	 * See Section 2.3 of Kapelner, A and Bleich, J. bartMachine: A Powerful Tool for Machine Learning in R. ArXiv e-prints, 2013
	 */
	private double SampleZi(double g_x_i, double y_i) {
		double u = StatToolbox.rand();
//		System.out.println("       u = " + u);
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
		System.err.println("SampleZi RESPONSE NOT ZERO / ONE");
		System.exit(0);
		return -1;
	}

	/** The latent variables need the sum of trees of every Gibbs sample */
	@Override
	protected boolean needSumOfTrees(int sample_num) {
		return true;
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
