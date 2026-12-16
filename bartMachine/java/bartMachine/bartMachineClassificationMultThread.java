package bartMachine;

import java.io.Serializable;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.concurrent.Callable;
import java.util.concurrent.Executors;

import OpenSourceExtensions.StatUtil;

/**
 * This class handles the parallelization of many Gibbs chains over many CPU cores
 * to create one BART regression model. It also handles all operations on the completed model.
 * @author Adam Kapelner and Justin Bleich
 * 
 */
@SuppressWarnings("serial")
public class bartMachineClassificationMultThread extends bartMachineRegressionMultThread implements Serializable{

	/**
	 * Fixed to the value Java computed for this class in bartMachine 1.4.4, so models saved with serialize = TRUE
	 * by 1.4.4 or later still load. Never change it: see the note in {@link Classifier}.
	 */
	private static final long serialVersionUID = 1242754514803709971L;
	
	/** The default value of the <code>classification_rule</code> */
	private static double DEFAULT_CLASSIFICATION_RULE = 0.5;
	/** The value of the classification rule which if the probability estimate of Y = 1 is greater than, we predict 1 */
	private double classification_rule;

	/** Set up an array of binary classification BARTs with length equal to <code>numChains()</code>, the number of Gibbs chains */
	protected void SetupBARTModels() {
		bart_gibbs_chain_threads = new bartMachineClassification[numChains()];
		for (int t = 0; t < numChains(); t++){
			SetupBartModel(new bartMachineClassification(), t);
		}
		classification_rule = DEFAULT_CLASSIFICATION_RULE;
	}
	
	/**
	 * Predicts the best guess of the class for an observation
	 * 
	 * @param record				The record who's class we wish to predict
	 * @param num_cores_evaluate	The number of CPU cores to use during this operation
	 * @return						The best guess of the class based on the probability estimate evaluated against the {@link classification_rule}
	 */
	public double Evaluate(double[] record, int num_cores_evaluate) {
		return EvaluateViaSampAvg(record, num_cores_evaluate) > classification_rule ? 1 : 0;
	}	
	
	@Override
	public double[] getPosteriorMeanForPrediction(final double[][] records, final int num_cores_evaluate){
		final int num_samples_after_burn_in = numSamplesAfterBurning();
		final int n_star = records.length;
		if (n_star == 0 || num_samples_after_burn_in <= 0){
			return new double[n_star];
		}

		double[][] cached = getCachedGibbsSamplesForPrediction(records, num_cores_evaluate);
		if (cached != null){
			return posteriorMeanFromSamples(cached, num_samples_after_burn_in, posteriorMeanChunks(num_cores_evaluate));
		}

		if (use_gpu && GpuPredictorBridge.GPU_AVAILABLE && n_star >= 1000) {
			try {
				Object forest = GpuPredictorBridge.flatten(
						gibbs_samples_of_bart_trees_after_burn_in,
						num_samples_after_burn_in, num_trees);
				return GpuPredictorBridge.predictClassMeans(
						records, forest);
			} catch (Exception e) {
				// GPU path failed — fall through to CPU
			}
		}

		final double[] p_hat_sum = new double[n_star];
		int[] allIndices = new int[n_star];
		for (int i = 0; i < n_star; i++){
			allIndices[i] = i;
		}

		final int num_chunks = posteriorMeanChunks(num_cores_evaluate);
		if (num_chunks == 1){
			double[] yt_g = new double[n_star];
			for (int g = 0; g < num_samples_after_burn_in; g++){
				Arrays.fill(yt_g, 0.0);
				bartMachineTreeNode[] trees = gibbs_samples_of_bart_trees_after_burn_in[g];
				for (int m = 0; m < num_trees; m++){
					trees[m].evaluateBatch(records, allIndices, yt_g);
				}
				for (int i = 0; i < n_star; i++){
					p_hat_sum[i] += StatUtil.normal_cdf(yt_g[i]);
				}
			}
		} else {
			int chunk = Math.max(1, num_samples_after_burn_in / num_chunks);
			ArrayList<Callable<double[]>> tasks = new ArrayList<>();
			for (int g_start = 0; g_start < num_samples_after_burn_in; g_start += chunk){
				final int start = g_start;
				final int end = Math.min(num_samples_after_burn_in, g_start + chunk);
				tasks.add(() -> {
					double[] localSum = new double[n_star];
					double[] yt_g = new double[n_star];
					for (int g = start; g < end; g++){
						Arrays.fill(yt_g, 0.0);
						int[] localIndices = allIndices.clone();
						bartMachineTreeNode[] trees = gibbs_samples_of_bart_trees_after_burn_in[g];
						for (int m = 0; m < num_trees; m++){
							trees[m].evaluateBatch(records, localIndices, yt_g);
						}
						for (int i = 0; i < n_star; i++){
							localSum[i] += StatUtil.normal_cdf(yt_g[i]);
						}
					}
					return localSum;
				});
			}
			//combine the chunks in submission order so the sum is the same as before
			for (double[] local : ParallelTasks.invokeAll(posteriorMeanExecutor(num_cores_evaluate), tasks, "prediction task")){
				for (int i = 0; i < n_star; i++){
					p_hat_sum[i] += local[i];
				}
			}
		}

		for (int i = 0; i < n_star; i++){
			p_hat_sum[i] /= num_samples_after_burn_in;
		}
		return p_hat_sum;
	}

	/**
	 * This returns the Gibbs sample predictions for all trees and all posterior samples.
	 * This differs from the parent implementation because we convert the response value to
	 * a probability estimate using the normal CDF.
	 * 
	 *  @param data					The data for which to generate predictions
	 *  @param num_cores_evaluate	The number of CPU cores to use during this operation
	 *  @return						The predictions as a vector of size number of posterior samples of vectors of size number of trees
	 */
	protected double[][] getGibbsSamplesForPrediction(final double[][] data, final int num_cores_evaluate){
		final int num_samples_after_burn_in = numSamplesAfterBurning();
		final int n_star = data.length;
		if (n_star == 0 || num_samples_after_burn_in <= 0){
			return new double[n_star][num_samples_after_burn_in];
		}

		if (use_gpu && GpuPredictorBridge.GPU_AVAILABLE && n_star >= 1000) {
			try {
				Object forest = GpuPredictorBridge.flatten(
						gibbs_samples_of_bart_trees_after_burn_in,
						num_samples_after_burn_in, num_trees);
				return GpuPredictorBridge.predictClassSamples(
						data, forest);
			} catch (Exception e) {
				// GPU path failed or was too large — fall through to CPU
			}
		}

		final double[][] y_gibbs_samples_probs = new double[n_star][num_samples_after_burn_in];
		
		int[] allIndices = new int[n_star];
		for (int i = 0; i < n_star; i++){
			allIndices[i] = i;
		}
		
		if (num_cores_evaluate == 1){
			double[] yt_g = new double[n_star];
			for (int g = 0; g < num_samples_after_burn_in; g++){
				Arrays.fill(yt_g, 0.0);
				bartMachineTreeNode[] trees = gibbs_samples_of_bart_trees_after_burn_in[g];
				for (int m = 0; m < num_trees; m++){
					trees[m].evaluateBatch(data, allIndices, yt_g);
				}
				for (int i = 0; i < n_star; i++){
					y_gibbs_samples_probs[i][g] = StatUtil.normal_cdf(yt_g[i]);
				}
			}
		} else {
			int chunk = Math.max(1, num_samples_after_burn_in / num_cores_evaluate);
			ArrayList<Callable<Void>> tasks = new ArrayList<>();
			for (int g_start = 0; g_start < num_samples_after_burn_in; g_start += chunk){
				final int start = g_start;
				final int end = Math.min(num_samples_after_burn_in, g_start + chunk);
				tasks.add(() -> {
					double[] yt_g = new double[n_star];
					for (int g = start; g < end; g++){
						Arrays.fill(yt_g, 0.0);
						int[] localIndices = allIndices.clone();
						bartMachineTreeNode[] trees = gibbs_samples_of_bart_trees_after_burn_in[g];
						for (int m = 0; m < num_trees; m++){
							trees[m].evaluateBatch(data, localIndices, yt_g);
						}
						for (int i = 0; i < n_star; i++){
							y_gibbs_samples_probs[i][g] = StatUtil.normal_cdf(yt_g[i]);
						}
					}
					return null;
				});
			}
			ParallelTasks.invokeAll(Executors.newVirtualThreadPerTaskExecutor(), tasks, "prediction task");
		}
		return y_gibbs_samples_probs;
	}
	
	@Override
	public double[][] getCredibleIntervalsForPrediction(double[][] records, double coverage, int num_cores_evaluate){
		final int n_star = records.length;
		if (n_star == 0) return new double[0][2];

		if (use_gpu && GpuPredictorBridge.GPU_AVAILABLE && n_star >= 1000) {
			try {
				final int num_samples_after_burn_in = numSamplesAfterBurning();
				Object forest = GpuPredictorBridge.flatten(
						gibbs_samples_of_bart_trees_after_burn_in,
						num_samples_after_burn_in, num_trees);
				return GpuPredictorBridge.predictClassCredibleIntervals(
						records, forest, coverage);
			} catch (Exception e) {
				// GPU path failed — fall through to CPU
			}
		}

		return super.getCredibleIntervalsForPrediction(records, coverage, num_cores_evaluate);
	}

	public void setClassificationRule(double classification_rule) {
		this.classification_rule = classification_rule;
	}	
}
