package bartMachine;

import java.io.Serializable;

/**
 * This portion of the code performs the evaluation / prediction on a single BART chain.
 * <p>
 * The models R builds are {@link bartMachineRegressionMultThread} and {@link bartMachineClassificationMultThread}. They
 * pool the posterior samples of all their chains and predict on their own, so this class is never used for prediction.
 * It remains only because {@link Classifier#Evaluate(double[], int)} must be implemented by every chain. The chains
 * drop their trees once the multithreaded model has pooled them, so evaluating a chain after
 * {@link #Build()} throws a {@link NullPointerException}.
 *
 * @author Adam Kapelner and Justin Bleich
 */
@SuppressWarnings("serial")
public abstract class bartMachine_h_eval extends bartMachine_g_mh implements Serializable{

	/**
	 * Fixed to the value Java computed for this class in bartMachine 1.4.4, so models saved with serialize = TRUE
	 * by 1.4.4 or later still load. Never change it: see the note in {@link Classifier}.
	 */
	private static final long serialVersionUID = -8713337566146369770L;

	/**
	 * Evaluates a new observation via the sample average of the posterior predictions (the sum of the trees of each
	 * of the Gibbs samples after burn-in). Do not use this on a chain that has been built, see the class comment.
	 *
	 * @param record				The observation to be evaluated / predicted
	 * @param num_cores_evaluate	The number of CPU cores to use during evaluation (unused)
	 */
	public double Evaluate(double[] record, int num_cores_evaluate) {
		double[] y_gibbs_samples = new double[numSamplesAfterBurningAndThinning()];
		for (int g = 0; g < y_gibbs_samples.length; g++){
			double yt_g = 0;
			for (bartMachineTreeNode tree : gibbs_samples_of_bart_trees_after_burn_in[g]){ //sum of trees right?
				yt_g += tree.Evaluate(record);
			}
			y_gibbs_samples[g] = un_transform_y(yt_g);
		}
		return StatToolbox.sample_average(y_gibbs_samples);
	}
}
