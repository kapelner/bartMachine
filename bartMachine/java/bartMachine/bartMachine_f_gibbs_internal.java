package bartMachine;

import java.io.Serializable;

import jdk.incubator.vector.DoubleVector;
import jdk.incubator.vector.VectorOperators;

import it.unimi.dsi.fastutil.ints.IntArrayList;

/**
 * This portion of the code that performs the posterior sampling
 * in the Gibbs sampler except for the Metropolis-Hastings tree search step
 * 
 * @author Adam Kapelner and Justin Bleich
 */
@SuppressWarnings("serial")
public abstract class bartMachine_f_gibbs_internal extends bartMachine_e_gibbs_base implements Serializable{

	/**
	 * Fixed to the value Java computed for this class in bartMachine 1.4.4, so models saved with serialize = TRUE
	 * by 1.4.4 or later still load. Never change it: see the note in {@link Classifier}.
	 */
	private static final long serialVersionUID = 5279721667517118907L;

	/**
	 * Assigns a value to this terminal node; the value is the prediction at this corner of X space.
	 * 
	 * @param node		The node to assign a prediction guess for
	 * @param sigsq		The current guess of the variance of the model errors
	 */
	protected void assignLeafValsBySamplingFromPosteriorMeanAndSigsqAndUpdateYhats(bartMachineTreeNode node, double sigsq) {
		if (node.isLeaf){
			//update ypred
			node.posterior_var = calcLeafPosteriorVar(node, sigsq);
			//draw from posterior distribution
			node.posterior_mean = calcLeafPosteriorMean(node, sigsq, node.posterior_var);
			node.y_pred = StatToolbox.sample_from_norm_dist(node.posterior_mean, node.posterior_var, samps_std_normal);
//			System.out.println("  assignLeaf " + node.y_pred + " (mean = " + node.posterior_mean + " var = " + node.posterior_var + " sigsq = " + sigsq + ")");
			if (node.y_pred == StatToolbox.ILLEGAL_FLAG){				
				node.y_pred = 0.0; //this could happen on an empty node
				System.err.println("ERROR assignLeafFINAL " + node.y_pred + " (sigsq = " + sigsq + ")");
			}
			//now update yhats and add this leaf's prediction into the running sums (see SampleMusWrapper)
			node.updateYHatsWithPrediction(sum_resids_vec, sum_of_trees_target);
		}
		else {
			assignLeafValsBySamplingFromPosteriorMeanAndSigsqAndUpdateYhats(node.left, sigsq);
			assignLeafValsBySamplingFromPosteriorMeanAndSigsqAndUpdateYhats(node.right, sigsq);
		}
	}

	/**
	 * Calculate the posterior mean of the prediction distribution at a certain node
	 * 
	 * @param node				The node we are calculating the posterior mean for
	 * @param sigsq				The current guess of the variance of the model errors
	 * @param posterior_var		The posterior variance of the prediction distribution at this node
	 * @return					The posterior mean for this node
	 */
	protected double calcLeafPosteriorMean(bartMachineTreeNode node, double sigsq, double posterior_var) {
//		System.out.println("      node.responses " + Tools.StringJoin(node.responses));
		//the sum of the responses is computed at most once per node and tree update (it is cached and often already known from the Metropolis-Hastings step)
		node.y_avg = node.sumResponses() / (double)node.n_eta;
//		System.out.println("    node.y_avg " + node.y_avg);
		return (hyper_mu_mu / hyper_sigsq_mu + node.n_eta / sigsq * node.y_avg) * posterior_var;
	}

	/**
	 * Calculate the posterior variance of the prediction distribution at a certain node
	 * 
	 * @param node		The node we are calculating the posterior variance for
	 * @param sigsq		The current guess of the variance of the model errors
	 * @return			The posterior variance for this node
	 */
	protected double calcLeafPosteriorVar(bartMachineTreeNode node, double sigsq) {
		return 1 / (1 / hyper_sigsq_mu + node.n_eta / sigsq);
	}
	
	/**
	 * Draws one variance from the posterior distribution
	 * 
	 * @param sample_num	The current sample number of the Gibbs sampler
	 * @param es			The vector of residuals at this point in the Gibbs chain
	 */
	protected double drawSigsqFromPosterior(int sample_num, double[] es) {
		//first calculate the SSE
		var species = DoubleVector.SPECIES_PREFERRED;
		var sseVec = DoubleVector.zero(species);
		int i = 0;
		int upperBound = species.loopBound(es.length);
		for (; i < upperBound; i += species.length()) {
			var v = DoubleVector.fromArray(species, es, i);
			sseVec = v.fma(v, sseVec);
		}
		double sse = sseVec.reduceLanes(VectorOperators.ADD);
		for (; i < es.length; i++){
			sse = Math.fma(es[i], es[i], sse); 
		}
		//we're sampling from sigsq ~ InvGamma((nu + n) / 2, 1/2 * (sum_i error^2_i + lambda * nu))
		//which is equivalent to sampling (1 / sigsq) ~ Gamma((nu + n) / 2, 2 / (sum_i error^2_i + lambda * nu))
		return StatToolbox.sample_from_inv_gamma((hyper_nu + es.length) / 2, 2 / (sse + hyper_nu * hyper_lambda), samps_chi_sq_df_eq_nu_plus_n);
	}

	/**
	 * Pick a random predictor from the set of valid, possible predictors at this point in the tree
	 * 
	 * @param node	The node to pick a predictor for
	 * @return		The index of the picked predictor
	 */
	public int pickRandomPredictorThatCanBeAssigned(bartMachineTreeNode node){
		IntArrayList predictors = node.predictorsThatCouldBeUsedToSplitAtNode();
        return predictors.getInt((int)Math.floor(StatToolbox.rand() * pAdj(node)));
	}
	
	/**
	 * Gets the total number of predictors that could be used for rules at this point in the tree
	 * 
	 * @param node 	The node to calculate the number of predictors for
	 * @return		The number of valid predictors
	 */
	public double pAdj(bartMachineTreeNode node){
		if (node.padj == -1){
			node.padj = node.predictorsThatCouldBeUsedToSplitAtNode().size();
		}
		return node.padj;
	}	
}
