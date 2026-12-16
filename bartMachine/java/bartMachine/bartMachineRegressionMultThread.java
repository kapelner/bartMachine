package bartMachine;

import java.io.Serializable;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.HashSet;
import java.util.concurrent.Callable;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.TimeUnit;

import OpenSourceExtensions.UnorderedPair;
import it.unimi.dsi.fastutil.doubles.DoubleArrayList;
import it.unimi.dsi.fastutil.ints.IntOpenHashSet;

/**
 * This class handles the parallelization of many Gibbs chains over many CPU cores
 * to create one BART regression model. It also handles all operations on the completed model.
 * 
 * @author Adam Kapelner and Justin Bleich
 */
@SuppressWarnings("serial")
public class bartMachineRegressionMultThread extends Classifier implements Serializable {

	/**
	 * Fixed to the value Java computed for this class in bartMachine 1.4.4, so models saved with serialize = TRUE
	 * by 1.4.4 or later still load. Never change it: see the note in {@link Classifier}.
	 */
	private static final long serialVersionUID = 2476718750239999415L;
	private static final int PARALLEL_SORT_THRESHOLD = 1 << 14;
	private static final ThreadLocal<double[]> EVAL_BUFFER = ThreadLocal.withInitial(() -> new double[0]);
	
	/** the number of CPU cores (threads) that run the Gibbs chains of this BART model */
	protected int num_cores = 1; //default
	/** 
	 * the number of Gibbs chains; 0 (the default, and the value in models saved before this setting existed) means one
	 * chain per core, see {@link #numChains}
	 */
	protected int num_chains = 0;
	/** start every Gibbs chain from trees drawn from the tree prior instead of from stumps (see bartMachine_d_init#GrowTreeFromPrior) */
	protected boolean dispersed_starts = false;
	/** 
	 * the number of cuts of the uniform split point grid of each predictor (see bartMachine_a_base#setNumCuts); 0 (the
	 * default, and the value in models saved before this setting existed) means the node's distinct values
	 */
	protected int num_cuts = 0;
	/** 
	 * the thinning: each chain keeps only the last of every <code>thin</code> Gibbs samples after burn-in, so it runs 
	 * <code>thin</code> times as many iterations after burn-in for the same number of kept samples (see {@link #setThin}).
	 * 0, the value in models saved before this setting existed, means 1 (no thinning), see {@link #getThin}.
	 */
	protected int thin = 1;
	/** the number of trees in this BART model on all Gibbs chains */
	protected int num_trees = 50; //default
	
	/** the collection of <code>numChains()</code> BART models which will run separate Gibbs chains */
	protected bartMachineRegression[] bart_gibbs_chain_threads;
	/** this is the combined gibbs samples after burn in from all of the <code>numChains()</code> chains */
	protected bartMachineTreeNode[][] gibbs_samples_of_bart_trees_after_burn_in;
	
	/** the estimate of some upper limit of the variance of the response which is usually the MSE from a a linear regression */
	private Double sample_var_y;
	/** the number of burn-in samples in each Gibbs chain */
	protected int num_gibbs_burn_in = 250; //default
	/** the total number of gibbs samples where each chain gets a number of burn-in and then the difference from the total divided by <code>numChains()</code> */ 
	protected int num_gibbs_total_iterations = 1250; //default
	/** 
	 * the total number of Gibbs samples for each of the <code>numChains()</code> chains: the burn-in and then 
	 * <code>getThin()</code> times the chain's number of kept samples, {@link #numKeptSamplesPerChain}
	 */
	protected int total_iterations_multithreaded;

	/** The probability vector that samples covariates for selecting split rules */
	protected double[] cov_split_prior;
	/** A hyperparameter that controls how easy it is to grow new nodes in a tree independent of depth */
	protected Double alpha = 0.95;
	/** A hyperparameter that controls how easy it is to grow new nodes in a tree dependent on depth which makes it more difficult as the tree gets deeper */
	protected Double beta = 2.0;
	/** this controls where to set <code>hyper_sigsq_mu</code> by forcing the variance to be this number of standard deviations on the normal CDF */
	protected Double hyper_k = 2.0;
	/** At a fixed <code>hyper_nu</code>, this controls where to set <code>hyper_lambda</code> by forcing q proportion to be at that value in the inverse gamma CDF */
	protected Double hyper_q = 0.9;
	/** half the shape parameter and half the multiplicand of the scale parameter of the inverse gamma prior on the variance */
	protected Double hyper_nu = 3.0;
	/** the hyperparameter of the probability of picking a grow step during the Metropolis-Hastings tree proposal */
	protected Double prob_grow = 2.5 / 9.0;
	/** the hyperparameter of the probability of picking a prune step during the Metropolis-Hastings tree proposal */
	protected Double prob_prune = 2.5 / 9.0;
	
	/** should we print select messages to the screen */
	protected boolean verbose = true;
	/** 
	 * whether or not we use the memory cache feature
	 * 
	 * See Section 3.1 of Kapelner, A and Bleich, J. bartMachine: Machine Learning with Bayesian Additive Regression Trees. Journal of Statistical Software, 70(4), 2016
	 */
	protected boolean mem_cache_for_speed = true;
	/** saves indices in nodes (useful for computing weights) */
	protected boolean flush_indices_to_save_ram = true;
	private boolean tree_illust;
	private HashMap<Integer, IntOpenHashSet> interaction_constraints;
	/** the seed for the random number generator */
	protected Integer seed;
	/** whether or not to use the Xoshiro256PlusPlus random number generator */
	protected boolean use_xoshiro;
	/** whether to attempt GPU-accelerated prediction (requires GpuForestPredictor.GPU_AVAILABLE) */
	protected boolean use_gpu = true;
	/** whether the in-sample posterior mean is to be computed during the Gibbs sampling */
	private transient boolean compute_in_sample_posterior_mean;
	/** the posterior mean of the predictions at the training records computed during the Gibbs sampling */
	private transient double[] in_sample_posterior_mean;
	/** 
	 * the generator for the draws this model makes outside its Gibbs chains (prediction intervals), seeded from 
	 * {@link #seed} on first use so that these draws do not depend on other models or on the calling thread
	 */
	private transient Object model_rng;

	
	/** the default constructor sets the number of total iterations each Gibbs chain is charged with sampling */
	public bartMachineRegressionMultThread(){	
		setNumGibbsTotalIterations(num_gibbs_total_iterations);
	}
	
	/**
	 * This is a simple setter for the number of total Gibbs samples and
	 * it also sets the total iterations per Gibbs chain (see formula in the code)
	 * 
	 * @param num_gibbs_total_iterations	The number of total Gibbs iterations to set
	 */
	public void setNumGibbsTotalIterations(int num_gibbs_total_iterations){
		this.num_gibbs_total_iterations = num_gibbs_total_iterations;
		total_iterations_multithreaded = num_gibbs_burn_in + getThin() * (int)Math.ceil((num_gibbs_total_iterations - num_gibbs_burn_in) / (double) numChains());
	}
	
	/** @return	The thinning (see {@link #setThin}); 1 for models saved before thinning existed */
	public int getThin(){
		return thin > 0 ? thin : 1;
	}
	
	/** 
	 * @return	The number of samples each chain keeps after burn-in, <code>numSamplesAfterBurning() / numChains()</code>
	 * 			rounded up (the pooled chain keeps the first <code>numSamplesAfterBurning()</code> of them, see
	 * 			{@link #ConstructBurnedChainForTreesAndOtherInformation}). A chain runs <code>getThin()</code> times as
	 * 			many iterations after burn-in.
	 */
	public int numKeptSamplesPerChain(){
		return (total_iterations_multithreaded - num_gibbs_burn_in) / getThin();
	}
	
	/** 
	 * @param j	The index of a kept sample of a chain (0, ..., numKeptSamplesPerChain() - 1)
	 * @return	The index of its Gibbs iteration in the chain: the last of the j-th block of <code>getThin()</code> 
	 * 			iterations after burn-in (see bartMachine_e_gibbs_base#sampleIsKept)
	 */
	protected int keptSampleIteration(int j){
		return num_gibbs_burn_in + (j + 1) * getThin() - 1;
	}
	
	/** 
	 * @return	The number of Gibbs chains: the number set by {@link #setNumChains} or, if none was set, one per core. A chain's
	 * 			seed, burn-in and share of the post burn-in samples depend only on this number and the chain's index, so for a 
	 * 			given seed and number of chains the model is the same whatever the number of cores.
	 */
	public int numChains(){
		return num_chains > 0 ? num_chains : num_cores;
	}
	
	/** The number of samples after burning is simply the title minus the burn-in */
	public int numSamplesAfterBurning(){
		return num_gibbs_total_iterations - num_gibbs_burn_in;
	}
	
	/** Set up an array of regression BARTs with length equal to <code>numChains()</code>, the number of Gibbs chains */
	protected void SetupBARTModels() {
		bart_gibbs_chain_threads = new bartMachineRegression[numChains()];
		for (int t = 0; t < numChains(); t++){
			bartMachineRegression bart = new bartMachineRegression();
			SetupBartModel(bart, t);
		}
	}

	/**
	 * Initialize one of the <code>numChains()</code> BART models by setting
	 * all its custom parameters
	 * 
	 * @param bart		The BART model to initialize
	 * @param t			The index of the Gibbs chain this BART model corresponds to
	 */
	protected void SetupBartModel(bartMachineRegression bart, int t) {
		bart.setVerbose(verbose);
		//now set specs on each of the bart models
		bart.num_trees = num_trees;
		bart.num_gibbs_total_iterations = total_iterations_multithreaded;
		bart.num_gibbs_burn_in = num_gibbs_burn_in;
		bart.sample_var_y = sample_var_y;		
		//now some hyperparams
		bart.setAlpha(alpha);
		bart.setBeta(beta);
		bart.setK(hyper_k);
		bart.setProbGrow(prob_grow);
		bart.setProbPrune(prob_prune);
		//set thread num and data
		bart.setThreadNum(t);
		//the chain seeds its generator with this on the thread that runs it (see bartMachine_e_gibbs_base.Build)
		if (seed != null) {
			bart.setSeed((int)(seed + t));
		}
		bart.setTotalNumThreads(numChains());
		bart.setMemCacheForSpeed(mem_cache_for_speed);
		bart.setFlushIndicesToSaveRAM(flush_indices_to_save_ram);
		bart.setUseXoshiro(use_xoshiro);
		bart.setDispersedStarts(dispersed_starts);
		bart.setNumCuts(num_cuts);
		bart.setThin(getThin());
		
		//set features
		if (cov_split_prior != null){
			bart.setCovSplitPrior(cov_split_prior);
		}
		//set interaction constraints
		if (interaction_constraints != null) {
			bart.setInteractionConstraints(interaction_constraints);
		}
		//do special stuff for regression model
		if (!(bart instanceof bartMachineClassification)){
			bart.setNu(hyper_nu);		
			bart.setQ(hyper_q);
		}
		//once the params are set, now you can set the data
		bart.setData(X_y);
		bart.tree_illust = tree_illust;
		//have the chain accumulate its share of the in-sample posterior predictions (see ConstructBurnedChainForTreesAndOtherInformation)
		if (compute_in_sample_posterior_mean){
			int num_samples_per_chain = numKeptSamplesPerChain();
			int num_samples_to_accumulate = Math.max(0, Math.min(num_samples_per_chain, numSamplesAfterBurning() - t * num_samples_per_chain));
			bart.setInSampleAccumulation(num_samples_to_accumulate);
		}
		bart_gibbs_chain_threads[t] = bart;
	}
	
	/** @return	the generator for this model's draws outside its Gibbs chains (see {@link #model_rng}), made on first use */
	private Object getModelRng(){
		if (model_rng == null){
			model_rng = StatToolbox.newRng(use_xoshiro, seed == null ? null : Long.valueOf(seed));
		}
		return model_rng;
	}

	/** This function actually initiates the Gibbs sampling to build all the BART models */
	public void Build() {
		SetupBARTModels();
		//run a build on all threads
		long t0 = System.currentTimeMillis();
		if (verbose){
			System.out.println("building BART " + (mem_cache_for_speed ? "with" : "without") + " mem-cache speedup...");
		}
		BuildOnAllThreads();
		long t1 = System.currentTimeMillis();
		if (verbose){
			System.out.println("done building BART in " + ((t1 - t0) / 1000.0) + " sec \n");
		}
		//once it's done, now put together the chains
		ConstructBurnedChainForTreesAndOtherInformation();
		if (compute_in_sample_posterior_mean){
			PoolInSamplePosteriorMeans();
		}
	}	
	
	/**
	 * Requests that the posterior mean of the predictions at the training records be computed during the Gibbs sampling. 
	 * This must be called after the training data is set and before {@link #Build}. After the build, 
	 * {@link #getInSamplePosteriorMean} returns the row means of {@link #getGibbsSamplesForPrediction} at the training 
	 * records without evaluating the forest again.
	 * 
	 * @param compute	Whether to compute the in-sample posterior mean during the Gibbs sampling
	 */
	public void setComputeInSamplePosteriorMean(boolean compute) {
		in_sample_posterior_mean = null;
		compute_in_sample_posterior_mean = compute && X_y != null;
	}
	
	/**
	 * After {@link #Build}, the posterior mean of the predictions at the training records (if requested via
	 * {@link #setComputeInSamplePosteriorMean}) pooled 
	 * over all chains. This agrees with the row means of {@link #getGibbsSamplesForPrediction} at those records up to the
	 * rounding of the final average as the sums are carried in double-double precision. 
	 * 
	 * @return	The posterior means or an empty array if they were not computed
	 */
	public double[] getInSamplePosteriorMean() {
		return in_sample_posterior_mean == null ? new double[0] : in_sample_posterior_mean;
	}
	
	/** Pool the in-sample sums of all chains in the order of the post burn-in chain and average them */
	private void PoolInSamplePosteriorMeans() {
		in_sample_posterior_mean = null;
		int num_samples_after_burn_in = numSamplesAfterBurning();
		double[] sum_hi = new double[n];
		double[] sum_lo = new double[n];
		int num_samples_accumulated = 0;
		boolean failed = false;
		for (int t = 0; t < numChains(); t++){
			bartMachineRegression bart = bart_gibbs_chain_threads[t];
			double[] chain_sum_hi = bart.getInSampleSumHi();
			double[] chain_sum_lo = bart.getInSampleSumLo();
			if (chain_sum_hi == null || chain_sum_lo == null){
				failed = true;
			}
			else {
				for (int i = 0; i < n; i++){
					double s = sum_hi[i] + chain_sum_hi[i];
					sum_lo[i] += bartMachine_e_gibbs_base.twoSumError(sum_hi[i], chain_sum_hi[i], s) + chain_sum_lo[i];
					sum_hi[i] = s;
				}
				num_samples_accumulated += bart.getInSampleNumSamplesAccumulated();
			}
			bart.flushInSampleData();
		}
		compute_in_sample_posterior_mean = false;
		if (failed || num_samples_after_burn_in <= 0 || num_samples_accumulated != num_samples_after_burn_in){
			return;
		}
		double[] posterior_mean = new double[n];
		for (int i = 0; i < n; i++){
			posterior_mean[i] = bartMachine_e_gibbs_base.doubleDoubleDivide(sum_hi[i], sum_lo[i], num_samples_after_burn_in);
		}
		in_sample_posterior_mean = posterior_mean;
	}
	
	/** Create a post burn-in chain for ease of manipulation later */
	protected void ConstructBurnedChainForTreesAndOtherInformation() {
		gibbs_samples_of_bart_trees_after_burn_in = new bartMachineTreeNode[numSamplesAfterBurning()][num_trees];

		if (verbose){
			System.out.print("burning and aggregating chains from all threads... ");
		}
		//go through each chain (in chain order) and get the kept samples after burn-in and put them together
		final int num_kept_per_chain = numKeptSamplesPerChain();
		for (int t = 0; t < numChains(); t++){
			bartMachineRegression bart_model = bart_gibbs_chain_threads[t];
			for (int j = 0; j < num_kept_per_chain; j++){
				int offset = t * num_kept_per_chain;
				int g = offset + j;
				if (g >= numSamplesAfterBurning()){
					break;
				}
				gibbs_samples_of_bart_trees_after_burn_in[g] = bart_model.gibbs_samples_of_bart_trees[keptSampleIteration(j)];
			}			
		}
		if (verbose){
			System.out.print("done\n");
		}
	}

	/**
	 * Test/debug-only hook: if this system property is set to "k" (or "k:oom"), Gibbs chain k (1-based) throws
	 * an IllegalStateException (or an OutOfMemoryError) at its start so the error reporting of {@link #Build}
	 * can be tested. The property is read once per build, so this costs nothing when it is not set.
	 */
	public static final String DEBUG_FAIL_CHAIN_PROPERTY = "bartMachine.debug.failChain";

	/**
	 * This is the core of BART's parallelization for model creation: build the <code>numChains()</code> BART models
	 * (Gibbs chains) in parallel on <code>num_cores</code> threads. With no more chains than cores (e.g. the default), each chain gets
	 * its own (virtual) thread as before; otherwise at most <code>num_cores</code> chains run at once and a thread runs 
	 * the next waiting chain when its chain is done. Which thread runs which chain does not matter as each chain seeds
	 * its own generator when it starts (see bartMachine_e_gibbs_base.Build). If a chain fails, the other chains are
	 * cancelled and a {@link ParallelTasks.TaskFailedException} naming the chain
	 * is thrown here on the calling thread (see {@link ParallelTasks#invokeAll}). The chains are then released as the model
	 * is unusable, which also frees their memory e.g. after an OutOfMemoryError.
	 */
	private void BuildOnAllThreads(){
		final String debug_fail_chain = System.getProperty(DEBUG_FAIL_CHAIN_PROPERTY);
		final int num_chains_to_run = numChains();
		ArrayList<Callable<Void>> chains = new ArrayList<>(num_chains_to_run);
		for (int t = 0; t < num_chains_to_run; t++){
			final int tf = t;
			chains.add(() -> {
				if (debug_fail_chain != null){
					debugFailChain(debug_fail_chain, tf + 1);
				}
				bart_gibbs_chain_threads[tf].Build();
				return null;
			});
		}
		try {
			ParallelTasks.invokeAll(num_chains_to_run <= num_cores ? 
					Executors.newVirtualThreadPerTaskExecutor() : 
					Executors.newFixedThreadPool(Math.max(1, num_cores), Thread.ofVirtual().factory()), 
				chains, "Gibbs chain");
		} catch (RuntimeException e) {
			Arrays.fill(bart_gibbs_chain_threads, null);
			throw e;
		}
	}

	/** See {@link #DEBUG_FAIL_CHAIN_PROPERTY} */
	private static void debugFailChain(String spec, int chain_num) {
		String[] parts = spec.trim().split(":");
		int k;
		try {
			k = Integer.parseInt(parts[0].trim());
		} catch (NumberFormatException e) {
			return;
		}
		if (k != chain_num){
			return;
		}
		if (parts.length > 1 && parts[1].trim().equalsIgnoreCase("oom")){
			throw new OutOfMemoryError("Java heap space (forced by " + DEBUG_FAIL_CHAIN_PROPERTY + " debug hook)");
		}
		throw new IllegalStateException("failure forced by " + DEBUG_FAIL_CHAIN_PROPERTY + " debug hook");
	}

	protected boolean[][][][] getNodePredictionTrainingIndicies(double[][] records){
		if (records == null) {
			records = new double[n][p];
			for (int i = 0; i < n; i++) {
				records[i] = X_y.get(i); //this will include y but it is never used in evaluation
			}		 	
		}
		int n_star = records.length;
		int num_samples_after_burn_in = numSamplesAfterBurning();
		
		boolean[][][][] node_prediction_training_indices = new boolean[n_star][num_samples_after_burn_in][num_trees][n];
		
		for (int i_star = 0; i_star < n_star; i_star++) {
			for (int g = 0; g < num_samples_after_burn_in; g++){				
				bartMachineTreeNode[] trees = gibbs_samples_of_bart_trees_after_burn_in[g];
				for (int m = 0; m < num_trees; m++){					
					for (int i : trees[m].EvaluateNode(records[i_star]).indicies) {
						node_prediction_training_indices[i_star][g][m][i] = true;
					}
				}
			}
		}
		return node_prediction_training_indices;
	}
	

	protected double[][] getProjectionWeights(double[][] records){
		if (records == null) {
			records = new double[n][p];
			for (int i = 0; i < n; i++) {
				records[i] = X_y.get(i); //this will include y but it is never used in evaluation
			}		 	
		}
		int n_star = records.length;
		int num_samples_after_burn_in = numSamplesAfterBurning();
		
//		double[][] all_gibbs_samples = getGibbsSamplesForPrediction(records, 1);
		
		boolean[][][][] node_prediction_training_indices = getNodePredictionTrainingIndicies(records);
		
		double[][] sample_weights = new double[n_star][];
		
		for (int i_star = 0; i_star < n_star; i_star++) {
//			double y_hat_i_star = StatToolbox.sample_average(all_gibbs_samples[i_star]);
			double[] sample_weights_i_star = new double[n];
			for (int g = 0; g < num_samples_after_burn_in; g++){
//				bartMachineTreeNode[] trees = gibbs_samples_of_bart_trees_after_burn_in[g];

				for (int m = 0; m < num_trees; m++){
					boolean[] indicies_m_i_star = node_prediction_training_indices[i_star][g][m];
					
					int n_g_m = Tools.sum_array(indicies_m_i_star);
					for (int i = 0; i < n; i++) {
						sample_weights_i_star[i] += (indicies_m_i_star[i] ? 1 : 0) / ((double)n_g_m * num_trees);
					}					
				}
			}
			//we need to scale by 1 / G
			for (int i = 0; i < n; i++) {
				sample_weights_i_star[i] *= 1 / (double)num_samples_after_burn_in;
			}
			
			sample_weights[i_star] = sample_weights_i_star;
		}
		return sample_weights;
	}

	/**
	 * The records of the last posterior matrix computed for prediction, compared by reference: R passes the same array 
	 * when it predicts on the same data again. Held weakly, so the array is not kept alive once R has let go of it (and 
	 * then no later call can pass it, so the cached matrix is useless and is dropped at the next call).
	 */
	private transient java.lang.ref.WeakReference<double[][]> cached_posterior_records;
	/**
	 * The last posterior matrix computed for prediction (<code>n_star x num_samples_after_burn_in</code>); never handed out 
	 * to code that modifies it. Held softly: the JVM frees it before it runs out of memory (it is then recomputed if 
	 * needed, with identical entries).
	 */
	private transient java.lang.ref.SoftReference<double[][]> cached_posterior_samples;
	/** the largest posterior matrix (in entries) that is kept between calls: 10^7 doubles, 80 MB */
	private static final long POSTERIOR_CACHE_MAX_ENTRIES = 10_000_000L;
	/** the source of {@link #prediction_cache_id} */
	private static final java.util.concurrent.atomic.AtomicLong NEXT_PREDICTION_CACHE_ID = new java.util.concurrent.atomic.AtomicLong();
	/** see {@link #getPredictionCacheId} (0 until it is first asked for) */
	private transient long prediction_cache_id;

	/**
	 * A number that identifies this model object in this JVM (it is never given to another model, not even after this one 
	 * is garbage collected; a model reloaded from a serialization gets a new one). R keys its cache of prepared new data 
	 * on it, so that it need not hold a reference to the model, which would keep a model the user removed in memory.
	 * 
	 * @return	This model's identifier, at least 1
	 */
	public synchronized long getPredictionCacheId(){
		if (prediction_cache_id == 0){
			prediction_cache_id = NEXT_PREDICTION_CACHE_ID.incrementAndGet();
		}
		return prediction_cache_id;
	}

	/** would the GPU path compute predictions for this many records? (then the posterior cache is not used, so GPU results are unchanged) */
	private boolean gpuWouldPredict(int n_star){
		return use_gpu && GpuPredictorBridge.GPU_AVAILABLE && n_star >= 1000;
	}

	/**
	 * The posterior matrix of {@link #getGibbsSamplesForPrediction} for these records, computed once and reused by later 
	 * calls with the same records array (as R's <code>predict</code>, <code>calc_credible_intervals</code>, 
	 * <code>calc_prediction_intervals</code> and <code>bart_machine_get_posterior</code> make on the same data). The entries 
	 * are exactly those {@link #getGibbsSamplesForPrediction} returns: each sample is evaluated independently, so the number 
	 * of cores does not change them. Returns null if the matrix should not be cached (the GPU would be used, or it is too 
	 * large), in which case the caller computes as before. The returned matrix is shared: callers must not modify it.
	 * <p>
	 * The key is the identity of the array, not its contents, so the records must not be changed after the call: R never 
	 * changes an array it passed, and Java code that builds its own records array does not reuse it with other contents.
	 *
	 * @param records				the observations / records for which to return predictions
	 * @param num_cores_evaluate	The number of CPU cores to use during evaluation
	 * @return						The shared posterior matrix, or null
	 */
	protected synchronized double[][] getCachedGibbsSamplesForPrediction(final double[][] records, final int num_cores_evaluate){
		final int n_star = records.length;
		final int num_samples_after_burn_in = numSamplesAfterBurning();
		if (n_star == 0 || num_samples_after_burn_in <= 0 || gpuWouldPredict(n_star) ||
				(long)n_star * num_samples_after_burn_in > POSTERIOR_CACHE_MAX_ENTRIES){
			return null;
		}
		double[][] samples = cachedPosteriorFor(records);
		if (samples == null){
			clearPosteriorCache(); //release the old matrix before computing the new one
			samples = getGibbsSamplesForPrediction(records, num_cores_evaluate);
			cached_posterior_samples = new java.lang.ref.SoftReference<>(samples);
			cached_posterior_records = new java.lang.ref.WeakReference<>(records);
		}
		return samples;
	}

	/** The cached posterior matrix if it was computed for this records array and is still held, otherwise null */
	private double[][] cachedPosteriorFor(double[][] records){
		if (cached_posterior_records == null || cached_posterior_samples == null || cached_posterior_records.get() != records){
			return null;
		}
		return cached_posterior_samples.get();
	}

	/** 
	 * Forget the cached posterior matrix (see {@link #getCachedGibbsSamplesForPrediction}). Later predictions are 
	 * computed again and are identical.
	 */
	public synchronized void clearPosteriorCache(){
		cached_posterior_samples = null;
		cached_posterior_records = null;
	}

	/** @return	The number of entries of the cached posterior matrix that is still held (0 if none), for tests */
	public synchronized long getPosteriorCacheEntries(){
		double[][] samples = cached_posterior_samples == null ? null : cached_posterior_samples.get();
		if (samples == null || cached_posterior_records == null || cached_posterior_records.get() == null){
			return 0;
		}
		return samples.length == 0 ? 0 : (long)samples.length * samples[0].length;
	}

	/**
	 * The posterior mean of each record from a posterior matrix, adding the samples in exactly the order the direct
	 * computations of {@link #getPosteriorMeanForPrediction} do: one running sum over the samples with one chunk, and with 
	 * more chunks one running sum per chunk of samples (chunks of <code>max(1, G / num_chunks)</code> samples) added together 
	 * in chunk order. The means are therefore bit-identical to computing them directly.
	 * 
	 * @param num_chunks	The number of chunks, see {@link #posteriorMeanChunks}
	 */
	protected static double[] posteriorMeanFromSamples(double[][] samples, int num_samples_after_burn_in, int num_chunks){
		final int n_star = samples.length;
		final double[] sum = new double[n_star];
		if (num_chunks == 1){
			for (int g = 0; g < num_samples_after_burn_in; g++){
				for (int i = 0; i < n_star; i++){
					sum[i] += samples[i][g];
				}
			}
		}
		else {
			final int chunk = Math.max(1, num_samples_after_burn_in / num_chunks);
			final double[] local = new double[n_star];
			for (int g_start = 0; g_start < num_samples_after_burn_in; g_start += chunk){
				final int end = Math.min(num_samples_after_burn_in, g_start + chunk);
				Arrays.fill(local, 0.0);
				for (int g = g_start; g < end; g++){
					for (int i = 0; i < n_star; i++){
						local[i] += samples[i][g];
					}
				}
				for (int i = 0; i < n_star; i++){
					sum[i] += local[i];
				}
			}
		}
		for (int i = 0; i < n_star; i++){
			sum[i] /= num_samples_after_burn_in;
		}
		return sum;
	}
	
	/**
	 * The number of chunks of posterior samples whose sums are added up (in chunk order) to give the posterior means of
	 * {@link #getPosteriorMeanForPrediction}. As floating point addition is not associative, this fixes the rounding of
	 * the means: by default it is the number of cores used to predict (as before), but when the number of chains was set
	 * (see {@link #setNumChains}) it is the number of chains, so the means do not depend on the number of cores either.
	 * 
	 * @param num_cores_evaluate	The number of CPU cores to use during evaluation
	 * @return						The number of chunks
	 */
	protected int posteriorMeanChunks(int num_cores_evaluate){
		return num_chains > 0 ? num_chains : num_cores_evaluate;
	}
	
	/**
	 * @param num_cores_evaluate	The number of CPU cores to use during evaluation
	 * @return						A fresh executor for the chunks of {@link #posteriorMeanChunks}: a virtual thread per chunk by
	 * 								default (one chunk per core), else <code>num_cores_evaluate</code> threads
	 */
	protected ExecutorService posteriorMeanExecutor(int num_cores_evaluate){
		return num_chains > 0 ? 
			Executors.newFixedThreadPool(Math.max(1, num_cores_evaluate), Thread.ofVirtual().factory()) : 
			Executors.newVirtualThreadPerTaskExecutor();
	}

	/**
	 * Return the predictions from each tree for each burned-in Gibbs sample
	 * 
	 * @param records				the observations / records for which to return predictions
	 * @param num_cores_evaluate	The number of CPU cores to use during evaluation	
	 * @return						Predictions for all records further indexed by Gibbs sample
	 */
	protected double[][] getGibbsSamplesForPrediction(final double[][] records, final int num_cores_evaluate){
		final int num_samples_after_burn_in = numSamplesAfterBurning();
		final bartMachineRegression first_bart = bart_gibbs_chain_threads[0];

		final int n_star = records.length;
		if (n_star == 0 || num_samples_after_burn_in <= 0){
			return new double[n_star][num_samples_after_burn_in];
		}

		if (use_gpu && GpuPredictorBridge.GPU_AVAILABLE && n_star >= 1000) {
			try {
				Object forest = GpuPredictorBridge.flatten(
						gibbs_samples_of_bart_trees_after_burn_in,
						num_samples_after_burn_in, num_trees);
				return GpuPredictorBridge.predictSamples(
						records, forest,
						bartMachine_b_hyperparams.YminAndYmaxHalfDiff,
						first_bart.y_max - first_bart.y_min,
						first_bart.y_min);
			} catch (Exception e) {
				// GPU path failed or was too large — fall through to CPU
			}
		}

		final double[][] y_hats = new double[n_star][num_samples_after_burn_in];

		int[] allIndices = new int[n_star];
		for (int i = 0; i < n_star; i++) allIndices[i] = i;

		if (num_cores_evaluate == 1){
			double[] yt_g = getThreadLocalBuffer(n_star);
			for (int g = 0; g < num_samples_after_burn_in; g++){
				Arrays.fill(yt_g, 0.0);
				bartMachineTreeNode[] trees = gibbs_samples_of_bart_trees_after_burn_in[g];
				for (int m = 0; m < num_trees; m++){ 
					trees[m].evaluateBatch(records, allIndices, yt_g);
				}
				first_bart.un_transform_y_batch(yt_g, yt_g);
				for (int i = 0; i < n_star; i++) {
					y_hats[i][g] = yt_g[i];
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
					for (int g = start; g < end; g++) {
						Arrays.fill(yt_g, 0.0);
						int[] localIndices = allIndices.clone();
						bartMachineTreeNode[] trees = gibbs_samples_of_bart_trees_after_burn_in[g];
						for (int m = 0; m < num_trees; m++){ 
							trees[m].evaluateBatch(records, localIndices, yt_g);
						}
						first_bart.un_transform_y_batch(yt_g, yt_g);
						for (int i = 0; i < n_star; i++) {
							y_hats[i][g] = yt_g[i];
						}
					}
					return null;
				});
			}
			ParallelTasks.invokeAll(Executors.newVirtualThreadPerTaskExecutor(), tasks, "prediction task");
		}
		return y_hats;
	}

	/** rows per block when transposing a row-major matrix into a column-major vector (keeps the source reads cache friendly) */
	private static final int COLUMN_MAJOR_BLOCK = 64;

	/**
	 * Copy a rectangular row-major matrix into a flat column-major vector (R's matrix storage order), so that R can
	 * receive it as one primitive array and set its dimensions instead of having rJava convert every row reflectively.
	 * Element <code>[i][j]</code> lands at <code>i + j * nrow</code>. The rows of <code>matrix</code> are released while
	 * copying to keep the peak memory down, so pass only a matrix the caller owns and will not use again.
	 *
	 * @param matrix	a rectangular matrix (all rows the same length); consumed by this call
	 * @return			the entries in column-major order (empty if there are no rows)
	 */
	protected static double[] toColumnMajorAndRelease(double[][] matrix){
		final int nrow = matrix.length;
		if (nrow == 0){
			return new double[0];
		}
		final int ncol = matrix[0].length;
		final long size = (long)nrow * ncol;
		if (size > Integer.MAX_VALUE - 8){
			throw new IllegalArgumentException("the result matrix (" + nrow + " x " + ncol + ") has too many entries to return to R; predict on fewer rows at a time");
		}
		final double[] flat = new double[(int)size];
		for (int i0 = 0; i0 < nrow; i0 += COLUMN_MAJOR_BLOCK){
			final int i1 = Math.min(nrow, i0 + COLUMN_MAJOR_BLOCK);
			for (int i = i0; i < i1; i++){
				if (matrix[i].length != ncol){
					throw new IllegalArgumentException("the result matrix is not rectangular");
				}
			}
			for (int j = 0; j < ncol; j++){
				final int base = j * nrow;
				for (int i = i0; i < i1; i++){
					flat[base + i] = matrix[i][j];
				}
			}
			for (int i = i0; i < i1; i++){
				matrix[i] = null;
			}
		}
		return flat;
	}

	/** The <code>int</code> version of {@link #toColumnMajorAndRelease(double[][])} */
	protected static int[] toColumnMajorAndRelease(int[][] matrix){
		final int nrow = matrix.length;
		if (nrow == 0){
			return new int[0];
		}
		final int ncol = matrix[0].length;
		final long size = (long)nrow * ncol;
		if (size > Integer.MAX_VALUE - 8){
			throw new IllegalArgumentException("the result matrix (" + nrow + " x " + ncol + ") has too many entries to return to R");
		}
		final int[] flat = new int[(int)size];
		for (int i = 0; i < nrow; i++){
			final int[] row = matrix[i];
			if (row.length != ncol){
				throw new IllegalArgumentException("the result matrix is not rectangular");
			}
			for (int j = 0; j < ncol; j++){
				flat[i + j * nrow] = row[j];
			}
			matrix[i] = null;
		}
		return flat;
	}

	/**
	 * {@link #getGibbsSamplesForPrediction} as one column-major vector for R: entry <code>i + g * n_star</code> is the
	 * prediction for record <code>i</code> at burned-in Gibbs sample <code>g</code> (R sets the dimensions to
	 * <code>n_star x num_samples_after_burn_in</code>). The values are exactly those of {@link #getGibbsSamplesForPrediction},
	 * including the GPU path and the classification override (probabilities).
	 *
	 * @param records				the observations / records for which to return predictions
	 * @param num_cores_evaluate	The number of CPU cores to use during evaluation
	 * @return						Predictions for all records and Gibbs samples in column-major order
	 */
	public double[] getGibbsSamplesForPredictionColumnMajor(final double[][] records, final int num_cores_evaluate){
		double[][] cached = getCachedGibbsSamplesForPrediction(records, num_cores_evaluate);
		if (cached != null){
			return toColumnMajor(cached);
		}
		return toColumnMajorAndRelease(getGibbsSamplesForPrediction(records, num_cores_evaluate));
	}

	/** {@link #toColumnMajorAndRelease(double[][])} without releasing the rows, for a matrix that is kept (the same entries in the same order) */
	protected static double[] toColumnMajor(double[][] matrix){
		final int nrow = matrix.length;
		if (nrow == 0){
			return new double[0];
		}
		final int ncol = matrix[0].length;
		final double[] flat = new double[nrow * ncol]; //the cache holds at most POSTERIOR_CACHE_MAX_ENTRIES entries
		for (int i0 = 0; i0 < nrow; i0 += COLUMN_MAJOR_BLOCK){
			final int i1 = Math.min(nrow, i0 + COLUMN_MAJOR_BLOCK);
			for (int j = 0; j < ncol; j++){
				final int base = j * nrow;
				for (int i = i0; i < i1; i++){
					flat[base + i] = matrix[i][j];
				}
			}
		}
		return flat;
	}

	/** {@link #getCredibleIntervalsForPrediction} in column-major order (lower bounds of all records, then the upper bounds) */
	public double[] getCredibleIntervalsForPredictionColumnMajor(double[][] records, double coverage, int num_cores_evaluate){
		return toColumnMajorAndRelease(getCredibleIntervalsForPrediction(records, coverage, num_cores_evaluate));
	}

	/** {@link #getPredictionIntervalsForPrediction} in column-major order (lower bounds of all records, then the upper bounds) */
	public double[] getPredictionIntervalsForPredictionColumnMajor(double[][] records, double coverage, int num_samples_per_data_point, int num_cores_evaluate){
		return toColumnMajorAndRelease(getPredictionIntervalsForPrediction(records, coverage, num_samples_per_data_point, num_cores_evaluate));
	}

	/** {@link #getProjectionWeights} in column-major order (<code>n_star x n</code>) */
	public double[] getProjectionWeightsColumnMajor(double[][] records){
		return toColumnMajorAndRelease(getProjectionWeights(records));
	}

	/** {@link #getCountsForAllAttribute} in column-major order (<code>num_samples_after_burn_in x p</code>) */
	public int[] getCountsForAllAttributeColumnMajor(final String type){
		return toColumnMajorAndRelease(getCountsForAllAttribute(type));
	}

	/**
	 * Return posterior mean predictions for each record without storing all Gibbs samples.
	 *
	 * @param records				the observations / records for which to return predictions
	 * @param num_cores_evaluate	The number of CPU cores to use during evaluation
	 * @return						Posterior mean predictions
	 */
	public double[] getPosteriorMeanForPrediction(final double[][] records, final int num_cores_evaluate){
		final int num_samples_after_burn_in = numSamplesAfterBurning();
		final int n_star = records.length;
		final double[] y_hat_sum = new double[n_star];
		if (n_star == 0 || num_samples_after_burn_in <= 0){
			return y_hat_sum;
		}
		final bartMachineRegression first_bart = bart_gibbs_chain_threads[0];

		double[][] cached = getCachedGibbsSamplesForPrediction(records, num_cores_evaluate);
		if (cached != null){
			return posteriorMeanFromSamples(cached, num_samples_after_burn_in, posteriorMeanChunks(num_cores_evaluate));
		}

		if (use_gpu && GpuPredictorBridge.GPU_AVAILABLE && n_star >= 1000) {
			try {
				Object forest = GpuPredictorBridge.flatten(
						gibbs_samples_of_bart_trees_after_burn_in,
						num_samples_after_burn_in, num_trees);
				return GpuPredictorBridge.predictMeans(
						records, forest,
						bartMachine_b_hyperparams.YminAndYmaxHalfDiff,
						first_bart.y_max - first_bart.y_min,
						first_bart.y_min);
			} catch (Exception e) {
				// GPU path failed — fall through to CPU
			}
		}

		int[] allIndices = new int[n_star];
		for (int i = 0; i < n_star; i++) allIndices[i] = i;
		
		final int num_chunks = posteriorMeanChunks(num_cores_evaluate);
		if (num_chunks == 1){
			double[] yt_g = getThreadLocalBuffer(n_star);
			for (int g = 0; g < num_samples_after_burn_in; g++){
				Arrays.fill(yt_g, 0.0);
				bartMachineTreeNode[] trees = gibbs_samples_of_bart_trees_after_burn_in[g];
				for (int m = 0; m < num_trees; m++){
					trees[m].evaluateBatch(records, allIndices, yt_g);
				}
				first_bart.un_transform_y_batch(yt_g, yt_g);
				addInPlace(y_hat_sum, yt_g);
			}
		}
		else {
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
						first_bart.un_transform_y_batch(yt_g, yt_g);
						addInPlace(localSum, yt_g);
					}
					return localSum;
				});
			}
			//combine the chunks in submission order so the sum is the same as before
			for (double[] local : ParallelTasks.invokeAll(posteriorMeanExecutor(num_cores_evaluate), tasks, "prediction task")){
				addInPlace(y_hat_sum, local);
			}
		}
		
		for (int i = 0; i < n_star; i++){
			y_hat_sum[i] /= num_samples_after_burn_in;
		}
		return y_hat_sum;
	}

	/**
	 * Using the {@link #getGibbsSamplesForPrediction} function, return a credible interval at a specified
	 * level of coverage
	 * 
	 * @param record				The record for which to obtain an interval
	 * @param coverage				The desired coverage
	 * @param num_cores_evaluate	The number of CPU cores to use during evaluation
	 * @return						A double pair which represents the upper and lower bound of coverage
	 */
	protected double[] getPostPredictiveIntervalForPrediction(double[] record, double coverage, int num_cores_evaluate){
		double[][] data = new double[1][record.length];
		data[0] = record;		
		double[][] y_gibbs_samples_sorted_matrix = getGibbsSamplesForPrediction(data, num_cores_evaluate);
		double[] y_gibbs_samples_sorted = y_gibbs_samples_sorted_matrix[0];
		sortInPlace(y_gibbs_samples_sorted);
		double lowerProb = (1 - coverage) / 2;
		double upperProb = 1 - lowerProb;
		double[] conf_interval = {
			quantileType7Sorted(y_gibbs_samples_sorted, lowerProb),
			quantileType7Sorted(y_gibbs_samples_sorted, upperProb)
		};
		return conf_interval;
	}
	
	/**
	 * Using the {@link #getPostPredictiveIntervalForPrediction} function, return a 95\% credible interval 
	 * 
	 * @param record				The record for which to obtain an interval
	 * @param num_cores_evaluate	The number of CPU cores to use during evaluation
	 * @return						A double pair which represents the upper and lower bound of coverage
	 */
	protected double[] get95PctPostPredictiveIntervalForPrediction(double[] record, int num_cores_evaluate){
		return getPostPredictiveIntervalForPrediction(record, 0.95, num_cores_evaluate);
	}	

	/**
	 * Return credible interval bounds for each record.
	 *
	 * @param records				The records for which to obtain intervals
	 * @param coverage				The desired coverage
	 * @param num_cores_evaluate	The number of CPU cores to use during evaluation
	 * @return						A matrix of lower/upper bounds for each record
	 */
	public double[][] getCredibleIntervalsForPrediction(double[][] records, double coverage, int num_cores_evaluate){
		final int n_star = records.length;
		if (n_star == 0) return new double[0][2];

		if (use_gpu && GpuPredictorBridge.GPU_AVAILABLE && n_star >= 1000) {
			try {
				final int num_samples_after_burn_in = numSamplesAfterBurning();
				final bartMachineRegression first_bart = bart_gibbs_chain_threads[0];
				Object forest = GpuPredictorBridge.flatten(
						gibbs_samples_of_bart_trees_after_burn_in,
						num_samples_after_burn_in, num_trees);
				return GpuPredictorBridge.predictCredibleIntervals(
						records, forest,
						bartMachine_b_hyperparams.YminAndYmaxHalfDiff,
						first_bart.y_max - first_bart.y_min,
						first_bart.y_min,
						coverage);
			} catch (Exception e) {
				// GPU path failed — fall through to CPU
			}
		}

		double[][] y_gibbs_samples = getCachedGibbsSamplesForPrediction(records, num_cores_evaluate);
		if (y_gibbs_samples == null){
			y_gibbs_samples = getGibbsSamplesForPrediction(records, num_cores_evaluate);
		}
		double[][] intervals = new double[y_gibbs_samples.length][2];
		double lowerProb = (1 - coverage) / 2;
		double upperProb = 1 - lowerProb;
		//quantileType7 reorders its argument (quickselect), so select from a copy of each row: the matrix may be the cached
		//one shared with later calls. A selected order statistic does not depend on the row's order, so the bounds are the same.
		double[] row = y_gibbs_samples.length > 0 ? new double[y_gibbs_samples[0].length] : null;
		for (int i = 0; i < y_gibbs_samples.length; i++){
			System.arraycopy(y_gibbs_samples[i], 0, row, 0, row.length);
			intervals[i][0] = quantileType7(row, lowerProb);
			intervals[i][1] = quantileType7(row, upperProb);
		}
		return intervals;
	}
	
	/**
	 * Return prediction interval bounds for each record.
	 *
	 * @param records					The records for which to obtain intervals
	 * @param coverage					The desired coverage
	 * @param num_samples_per_data_point	The number of normal draws per record
	 * @param num_cores_evaluate		The number of CPU cores to use during evaluation
	 * @return							A matrix of lower/upper bounds for each record
	 */
	public synchronized double[][] getPredictionIntervalsForPrediction(double[][] records, double coverage, int num_samples_per_data_point, int num_cores_evaluate){
		double[][] y_gibbs_samples = getCachedGibbsSamplesForPrediction(records, num_cores_evaluate);
		if (y_gibbs_samples == null){
			y_gibbs_samples = getGibbsSamplesForPrediction(records, num_cores_evaluate);
		}
		//the sigma^2 draw of each kept sample (column g of y_gibbs_samples), drawn in the same Gibbs iteration as its trees
		double[] sigsqs = getGibbsSamplesSigsqsAfterBurnIn();
		double[][] intervals = new double[y_gibbs_samples.length][2];
		double lowerProb = (1 - coverage) / 2;
		double upperProb = 1 - lowerProb;
		
		if (y_gibbs_samples.length == 0){
			return intervals;
		}
		
		int num_gibbs_samples = y_gibbs_samples[0].length;
		int sigsqs_len = Math.min(num_gibbs_samples, sigsqs.length);
		if (sigsqs_len == 0 || num_samples_per_data_point <= 0){
			for (int i = 0; i < intervals.length; i++){
				intervals[i][0] = Double.NaN;
				intervals[i][1] = Double.NaN;
			}
			return intervals;
		}
		
		double[] samples = new double[num_samples_per_data_point];
		//draw from this model's own generator, not from that of the calling thread or of other models
		Object prev_rng = StatToolbox.swapThreadRng(getModelRng());
		try {
			for (int i = 0; i < y_gibbs_samples.length; i++){
				for (int s = 0; s < num_samples_per_data_point; s++){
					int g = (int)Math.floor(StatToolbox.rand() * sigsqs_len);
					double mu = y_gibbs_samples[i][g];
					double sigsq = sigsqs[g];
					samples[s] = StatToolbox.sample_from_norm_dist(mu, sigsq);
				}
				intervals[i][0] = quantileType7(samples, lowerProb);
				intervals[i][1] = quantileType7(samples, upperProb);
			}
		} finally {
			StatToolbox.swapThreadRng(prev_rng);
		}
		return intervals;
	}
	
	private static double quantileType7Sorted(double[] sorted, double p) {
		int n = sorted.length;
		if (n == 0){
			return Double.NaN;
		}
		if (n == 1){
			return sorted[0];
		}
		if (p <= 0){
			return sorted[0];
		}
		if (p >= 1){
			return sorted[n - 1];
		}
		double h = (n - 1) * p + 1;
		int hf = (int)Math.floor(h);
		double x0 = sorted[hf - 1];
		if (h == hf){
			return x0;
		}
		double x1 = sorted[hf];
		return x0 + (h - hf) * (x1 - x0);
	}
	
	private static double quantileType7(double[] values, double p) {
		int n = values.length;
		if (n == 0){
			return Double.NaN;
		}
		if (n == 1){
			return values[0];
		}
		if (p <= 0){
			return min(values);
		}
		if (p >= 1){
			return max(values);
		}
		double h = (n - 1) * p + 1;
		int hf = (int)Math.floor(h);
		double x0 = select(values, hf - 1);
		if (h == hf){
			return x0;
		}
		double x1 = select(values, hf);
		return x0 + (h - hf) * (x1 - x0);
	}
	
	private static double select(double[] values, int k) {
		int left = 0;
		int right = values.length - 1;
		while (true){
			if (left == right){
				return values[left];
			}
			int pivotIndex = left + ((right - left) >>> 1);
			pivotIndex = partition(values, left, right, pivotIndex);
			if (k == pivotIndex){
				return values[k];
			}
			if (k < pivotIndex){
				right = pivotIndex - 1;
			} else {
				left = pivotIndex + 1;
			}
		}
	}
	
	private static int partition(double[] values, int left, int right, int pivotIndex) {
		double pivotValue = values[pivotIndex];
		swap(values, pivotIndex, right);
		int storeIndex = left;
		for (int i = left; i < right; i++){
			if (values[i] < pivotValue){
				swap(values, storeIndex, i);
				storeIndex++;
			}
		}
		swap(values, right, storeIndex);
		return storeIndex;
	}
	
	private static void swap(double[] values, int i, int j) {
		double tmp = values[i];
		values[i] = values[j];
		values[j] = tmp;
	}
	
	private static double min(double[] values) {
		double min = Double.POSITIVE_INFINITY;
		for (double v : values){
			if (v < min){
				min = v;
			}
		}
		return min;
	}
	
	private static double max(double[] values) {
		double max = Double.NEGATIVE_INFINITY;
		for (double v : values){
			if (v > max){
				max = v;
			}
		}
		return max;
	}
	
	private static void sortInPlace(double[] values) {
		if (values.length >= PARALLEL_SORT_THRESHOLD) {
			Arrays.parallelSort(values);
		} else {
			Arrays.sort(values);
		}
	}
	
	private static double[] getThreadLocalBuffer(int size) {
		double[] buf = EVAL_BUFFER.get();
		if (buf.length < size) {
			buf = new double[size];
			EVAL_BUFFER.set(buf);
		}
		return buf;
	}
	
	private static void addInPlace(double[] target, double[] addend) {
		var species = jdk.incubator.vector.DoubleVector.SPECIES_PREFERRED;
		int i = 0;
		int upperBound = species.loopBound(target.length);
		for (; i < upperBound; i += species.length()) {
			var v_target = jdk.incubator.vector.DoubleVector.fromArray(species, target, i);
			var v_addend = jdk.incubator.vector.DoubleVector.fromArray(species, addend, i);
			v_target.add(v_addend).intoArray(target, i);
		}
		for (; i < target.length; i++){
			target[i] += addend[i];
		}
	}
	
	/**
	 * The record of the error variance draws (untransformed): the first chain's whole record (its starting value, its
	 * burn-in, its share of the post burn-in iterations and one final draw whose trees are not kept), followed by every
	 * other chain's full share of the post burn-in iterations. Its length is therefore
	 * <code>1 + num_gibbs_burn_in + numChains() * (total_iterations_multithreaded - num_gibbs_burn_in)</code>. With
	 * thinning (see {@link #setThin}) every iteration is recorded, also those whose trees are thinned out, so a chain's
	 * share of the post burn-in iterations is <code>getThin() * numKeptSamplesPerChain()</code> long. See
	 * {@link #getGibbsSamplesSigsqsAfterBurnIn} for the draws that go with the kept trees.
	 *
	 * @return	The record of the error variance draws described above
	 */
	public double[] getGibbsSamplesSigsqs(){
		DoubleArrayList sigsqs_to_export = new DoubleArrayList(num_gibbs_total_iterations);
		for (int t = 0; t < numChains(); t++){
			DoubleArrayList sigsqs_to_export_by_thread = new DoubleArrayList(bart_gibbs_chain_threads[t].getGibbsSamplesSigsqs());
			if (t == 0){
				sigsqs_to_export.addAll(sigsqs_to_export_by_thread);
			}
			else {
				sigsqs_to_export.addAll(sigsqs_to_export_by_thread.subList(num_gibbs_burn_in, total_iterations_multithreaded));
			}
		}
		return sigsqs_to_export.toDoubleArray();
	}

	/**
	 * The error variance draws (untransformed) that go with the kept trees, in the order of the post burn-in chain (see
	 * {@link #ConstructBurnedChainForTreesAndOtherInformation}): entry <code>g</code> is the draw of the same Gibbs
	 * iteration of the same chain as the trees of post burn-in sample <code>g</code>, i.e. it was drawn given those trees.
	 * The last chain is cut short like the trees when the number of samples after burn-in is not a multiple of the number
	 * of chains.
	 *
	 * @return	The <code>numSamplesAfterBurning()</code> error variance draws after burn-in
	 */
	public double[] getGibbsSamplesSigsqsAfterBurnIn(){
		int num_samples_after_burn_in = numSamplesAfterBurning();
		int num_samples_per_chain = numKeptSamplesPerChain();
		double[] sigsqs_after_burn_in = new double[num_samples_after_burn_in];
		for (int t = 0; t < numChains(); t++){
			double[] chain_sigsqs = bart_gibbs_chain_threads[t].getGibbsSamplesSigsqs();
			for (int j = 0; j < num_samples_per_chain; j++){
				int g = t * num_samples_per_chain + j;
				if (g >= num_samples_after_burn_in){
					break;
				}
				sigsqs_after_burn_in[g] = chain_sigsqs[keptSampleIteration(j)];
			}
		}
		return sigsqs_after_burn_in;
	}
	
	/**
	 * Returns a record of Metropolis-Hastings acceptances or rejections for all trees during burn-in
	 * 
	 * @return	Yes/No's for acceptances for all Gibbs samples further indexed by tree
	 */
	public boolean[][] getAcceptRejectMHsBurnin(){
		boolean[][] accept_reject_mh_first_thread = bart_gibbs_chain_threads[0].getAcceptRejectMH();
		boolean[][] accept_reject_mh_burn_ins = new boolean[num_gibbs_burn_in][num_trees];
		for (int g = 1; g < num_gibbs_burn_in + 1; g++){
			accept_reject_mh_burn_ins[g - 1] = accept_reject_mh_first_thread[g];
		}
		return accept_reject_mh_burn_ins;
	}
	
	/**
	 * Returns a record of Metropolis-Hastings acceptances or rejections for all trees after burn-in, for every Gibbs
	 * iteration of the chain (with thinning, also those whose trees are thinned out)
	 * 
	 * @param thread_num	Which Gibbs chain's (1, ..., numChains()) acceptance / rejection record should be returned
	 * @return				Yes/No's for acceptances for all Gibbs samples further indexed by tree
	 */
	public boolean[][] getAcceptRejectMHsAfterBurnIn(int thread_num){
		boolean[][] accept_reject_mh_by_core = bart_gibbs_chain_threads[thread_num - 1].getAcceptRejectMH();
		boolean[][] accept_reject_mh_after_burn_ins = new boolean[total_iterations_multithreaded - num_gibbs_burn_in][num_trees];
		for (int g = num_gibbs_burn_in; g < total_iterations_multithreaded; g++){
			accept_reject_mh_after_burn_ins[g - num_gibbs_burn_in] = accept_reject_mh_by_core[g];
		}
		return accept_reject_mh_after_burn_ins;
	}	

	/**
	 * Return the number of times each of the attributes were used during the construction of the sum-of-trees
	 * by Gibbs sample.
	 * 
	 * @param type	Either "splits" or "trees" ("splits" means total number and "trees" means sum of binary values of whether or not it has appeared in the tree)
	 * @return		The counts for all Gibbs samples further indexed by the attribute 1, ..., p
	 */
	public int[][] getCountsForAllAttribute(final String type) {
		final int[][] variable_counts_all_gibbs = new int[num_gibbs_total_iterations - num_gibbs_burn_in][p];		
		
		for (int g = 0; g < num_gibbs_total_iterations - num_gibbs_burn_in; g++){
			final bartMachineTreeNode[] trees = gibbs_samples_of_bart_trees_after_burn_in[g];
			int[] variable_counts_one_gibbs = new int[p];
			for (bartMachineTreeNode tree : trees){	
				if (type.equals("splits")){
					variable_counts_one_gibbs = Tools.add_arrays(variable_counts_one_gibbs, tree.attributeSplitCounts());
				}
				else if (type.equals("trees")){
					variable_counts_one_gibbs = Tools.binary_add_arrays(variable_counts_one_gibbs, tree.attributeSplitCounts());
				}				
				
			}
			variable_counts_all_gibbs[g] = variable_counts_one_gibbs;
		}		
		return variable_counts_all_gibbs;
	}
	
	/**
	 * Return the proportion of times each of the attributes were used (count over total number of splits) 
	 * during the construction of the sum-of-trees by Gibbs sample.
	 * 
	 * @param type	Either "splits" or "trees" ("splits" means total number and "trees" means sum of binary values of whether or not it has appeared in the tree)
	 * @return		The proportion of splits for all Gibbs samples further indexed by the attribute 1, ..., p
	 */
	public double[] getAttributeProps(final String type) {
		int[][] variable_counts_all_gibbs = getCountsForAllAttribute(type);
		double[] attribute_counts = new double[p];
		for (int g = 0; g < num_gibbs_total_iterations - num_gibbs_burn_in; g++){
			attribute_counts = Tools.add_arrays(attribute_counts, variable_counts_all_gibbs[g]);
		}
		Tools.normalize_array(attribute_counts); //will turn it into proportions
		return attribute_counts;
	}
	
	/**
	 * For all Gibbs samples after burn in, calculate the set of interaction counts (consider a split on x_j 
	 * and a daughter node splits on x_k and that would be considered an "interaction")
	 * 
	 * @return	A matrix of size p x p where the row is top split and the column is a bottom split. It is recommended to triangularize the matrix after ignoring the order.
	 */
	public int[][] getInteractionCounts(){
		int[][] interaction_count_matrix = new int[p][p];
		
		for (int g = 0; g < gibbs_samples_of_bart_trees_after_burn_in.length; g++){
			bartMachineTreeNode[] trees = gibbs_samples_of_bart_trees_after_burn_in[g];
			
			for (bartMachineTreeNode tree : trees){
				//get the set of pairs of interactions
				HashSet<UnorderedPair<Integer>> set_of_interaction_pairs = new HashSet<UnorderedPair<Integer>>(p * p);
				//find all interactions
				tree.findInteractions(set_of_interaction_pairs);
				//now tabulate these interactions in our count matrix
				for (UnorderedPair<Integer> pair : set_of_interaction_pairs){
					interaction_count_matrix[pair.getFirst()][pair.getSecond()]++; 
				}
			}	
		}
		
		return interaction_count_matrix;
	}

	/** Flush all unnecessary data from the Gibbs chains to conserve RAM */
	protected void FlushData() {
		for (int t = 0; t < numChains(); t++){
			bart_gibbs_chain_threads[t].FlushData();
		}
	}

	/**
	 * The default BART evaluation of a new observations is done via sample average of the 
	 * posterior predictions. Other functions can be used here such as median, mode, etc. 
	 * Default is to use one CPU core.
	 * 
	 * @param record				The observation to be evaluated / predicted
	 */
	public double Evaluate(double[] record) {	
		return EvaluateViaSampAvg(record, 1);
	}	
	
	/**
	 * The default BART evaluation of a new observations is done via sample average of the 
	 * posterior predictions. Other functions can be used here such as median, mode, etc.
	 * 
	 * @param record				The observation to be evaluated / predicted
	 * @param num_cores_evaluate	The number of CPU cores to use during evaluation
	 */
	public double Evaluate(double[] record, int num_cores_evaluate) {		
		return EvaluateViaSampAvg(record, num_cores_evaluate);
	}	
	
	/**
	 * Evaluates a new observations via sample average of the posterior predictions.
	 * 
	 * @param record				The observation to be evaluated / predicted
	 * @param num_cores_evaluate	The number of CPU cores to use during evaluation
	 */
	public double EvaluateViaSampAvg(double[] record, int num_cores_evaluate) {		
		double[][] data = new double[1][record.length];
		data[0] = record;
		double[][] gibbs_samples = getGibbsSamplesForPrediction(data, num_cores_evaluate);
		return StatToolbox.sample_average(gibbs_samples[0]);
	}
	
	/**
	 * Evaluates a new observations via sample median of the posterior predictions.
	 * 
	 * @param record				The observation to be evaluated / predicted
	 * @param num_cores_evaluate	The number of CPU cores to use during evaluation
	 */
	public double EvaluateViaSampMed(double[] record, int num_cores_evaluate) {	
		double[][] data = new double[1][record.length];
		data[0] = record;
		double[][] gibbs_samples = getGibbsSamplesForPrediction(data, num_cores_evaluate);
		return StatToolbox.sample_median(gibbs_samples[0]);
	}

	@Override
	public double[] Evaluate(double[][] records, int num_cores_evaluate) {
		double[][] gibbs_samples = getGibbsSamplesForPrediction(records, num_cores_evaluate);
		double[] y_hats = new double[records.length];
		for (int i = 0; i < records.length; i++) {
			y_hats[i] = StatToolbox.sample_average(gibbs_samples[i]);
		}
		return y_hats;
	}
	
	/**
	 * After burn in, find the depth (greatest generation of a terminal node) of each tree for each kept Gibbs sample
	 * (with thinning, see {@link #setThin}, only the kept samples have trees)
	 * 
	 * @param thread_num	which Gibbs chain (1, ..., numChains()) to return results for
	 * @return				for each Gibbs chain return a vector of depths for all <code>num_trees</code> chains
	 */
	public int[][] getDepthsForTreesInGibbsSampAfterBurnIn(int thread_num){
		return bart_gibbs_chain_threads[thread_num - 1].getDepthsForTrees(keptSampleIteration(0), total_iterations_multithreaded, getThin());
	}	
	
	/**
	 * After burn in, return the number of total nodes (internal plus terminal) of each tree for each kept Gibbs sample
	 * (with thinning, see {@link #setThin}, only the kept samples have trees)
	 * 
	 * @param thread_num	which Gibbs chain (1, ..., numChains()) to return results for
	 * @return				for each Gibbs chain return a vector of number of nodes for all <code>num_trees</code> chains
	 */
	public int[][] getNumNodesAndLeavesForTreesInGibbsSampAfterBurnIn(int thread_num){
		return bart_gibbs_chain_threads[thread_num - 1].getNumNodesAndLeavesForTrees(keptSampleIteration(0), total_iterations_multithreaded, getThin());
	}
	
	public void setData(ArrayList<double[]> X_y){
		this.X_y = X_y;
	 	n = X_y.size();
	 	p = X_y.get(0).length - 1;
	}
	
	
	public void printTreeIllustations(){
		tree_illust = true;
	}
	
	public void setCovSplitPrior(double[] cov_split_prior){
		this.cov_split_prior = cov_split_prior;
	}
	
	public void intializeInteractionConstraints(int num_constraints) {
		interaction_constraints = new HashMap<Integer, IntOpenHashSet>(num_constraints);
	}
	public void addInteractionConstraint(int constrained_feature, int[] constrained_features) {
		if (interaction_constraints.get(constrained_feature) == null) {
			interaction_constraints.put(constrained_feature, new IntOpenHashSet());
		}
		IntOpenHashSet current_constrained_features = interaction_constraints.get(constrained_feature);
		for (int j : constrained_features) {
			current_constrained_features.add(j);
		}		
	}
	
	public void setNumGibbsBurnIn(int num_gibbs_burn_in){
		this.num_gibbs_burn_in = num_gibbs_burn_in;
	}	

	public void setNumTrees(int num_trees){
		this.num_trees = num_trees;
	}
	
	public void setSampleVarY(double sample_var_y){
		this.sample_var_y = sample_var_y;
	}
	
	/** @return the estimate of the variance of the transformed response that sets the prior on the error variance (null if none was set) */
	public Double getSampleVarY(){
		return sample_var_y;
	}
	
	public void setAlpha(double alpha){
		this.alpha = alpha;
	}
	
	public void setBeta(double beta){
		this.beta = beta;
	}	
	
	public void setK(double hyper_k) {
		this.hyper_k = hyper_k;
	}

	public void setQ(double hyper_q) {
		this.hyper_q = hyper_q;
	}

	public void setNU(double hyper_nu) {
		this.hyper_nu = hyper_nu;
	}	
	
	
	public void setProbGrow(double prob_grow) {
		this.prob_grow = prob_grow;
	}

	public void setProbPrune(double prob_prune) {
		this.prob_prune = prob_prune;
	}
	
	public void setVerbose(boolean verbose){
		this.verbose = verbose;
	}

	/**
	 * Sets the seed. Each Gibbs chain t seeds its own generator with seed + t on the thread that runs it, and the draws 
	 * this model makes afterwards (prediction intervals, permutation and cross-validation builds) come from generators
	 * derived from the seed, so results are reproducible for a given number of chains (see {@link #setNumChains}),
	 * whatever the number of cores.
	 * 
	 * @param seed	The seed
	 */
	public void setSeed(int seed){
		this.seed = seed;
		this.model_rng = null;
	}	
	
	public void setNumCores(int num_cores){
		this.num_cores = num_cores;
	}
	
	/**
	 * Sets the number of Gibbs chains, run on the <code>num_cores</code> threads set by {@link #setNumCores}. Set it after
	 * the number of cores and before {@link #setNumGibbsTotalIterations}. A value of 0 (the default) means one chain per core.
	 * 
	 * @param num_chains	The number of Gibbs chains (0 for one per core)
	 */
	public void setNumChains(int num_chains){
		if (num_chains < 0){
			throw new IllegalArgumentException("num_chains must be at least 1 (or 0 for one chain per core)");
		}
		this.num_chains = num_chains;
		setNumGibbsTotalIterations(num_gibbs_total_iterations);
	}
	
	/**
	 * Start every Gibbs chain from trees drawn from the tree prior, with leaf values drawn from their prior, instead of 
	 * from stumps with leaves at zero (the default). Each chain draws its starting trees from its own generator after
	 * seeding it, so with a seed and a number of chains the model is still the same for any number of cores.
	 * 
	 * @param dispersed_starts	Whether to start the chains from trees drawn from the prior
	 */
	public void setDispersedStarts(boolean dispersed_starts){
		this.dispersed_starts = dispersed_starts;
	}
	
	/**
	 * Draw split values from a uniform grid of <code>num_cuts</code> evenly spaced cuts over each predictor's training 
	 * range instead of from the node's distinct values (see bartMachine_a_base#setNumCuts and 
	 * bartMachineTreeNode#pickRandomSplitValue).
	 * 
	 * @param num_cuts	The number of cuts per predictor, or 0 for the node's distinct values (the default)
	 */
	public void setNumCuts(int num_cuts){
		if (num_cuts < 0){
			throw new IllegalArgumentException("num_cuts must be positive (or 0 for the node's distinct values)");
		}
		this.num_cuts = num_cuts;
	}
	
	/** @return	The number of cuts of the uniform split point grid, 0 if the split values are the nodes' distinct values (see {@link #setNumCuts}) */
	public int getNumCuts(){
		return num_cuts;
	}
	
	/**
	 * Sets the thinning: after burn-in, each Gibbs chain runs <code>thin</code> iterations per kept sample and keeps
	 * only the last of them, so the number of kept samples (and the memory and prediction cost) stay the same while
	 * each chain runs <code>thin</code> times as many iterations after burn-in. The other iterations are sampled like
	 * burn-in iterations and their trees are dropped. With a seed, the kept samples are those of the same iterations
	 * of the chains without thinning. Set it after the number of chains (it recomputes the iterations per chain).
	 * 
	 * @param thin	The thinning (1, the default, keeps every iteration after burn-in)
	 */
	public void setThin(int thin){
		if (thin < 1){
			throw new IllegalArgumentException("thin must be at least 1");
		}
		this.thin = thin;
		setNumGibbsTotalIterations(num_gibbs_total_iterations);
	}
	
	public void setMemCacheForSpeed(boolean mem_cache_for_speed){
		this.mem_cache_for_speed = mem_cache_for_speed;
	}
	
	public void setFlushIndicesToSaveRAM(boolean flush_indices_to_save_ram) {
		this.flush_indices_to_save_ram = flush_indices_to_save_ram;
	}
	
	public void setUseXoshiro(boolean use_xoshiro) {
		this.use_xoshiro = use_xoshiro;
		this.model_rng = null;
	}

	public void setUseGpu(boolean use_gpu) {
		this.use_gpu = use_gpu;
	}
	
	/** Must be implemented, but does nothing */
	public void StopBuilding() {}	
	
	/**
	 * The trees of every sample after burn-in as flat arrays, for bart_machine_export in R (read-only: nothing is
	 * changed). Tree <code>g * num_trees + m</code> is tree <code>m</code> of post burn-in sample <code>g</code> (both
	 * 0-based, samples in the pooled chain order of {@link #ConstructBurnedChainForTreesAndOtherInformation}); its nodes
	 * are at positions <code>tree_start[k], ..., tree_start[k + 1] - 1</code>, written by
	 * {@link bartMachineTreeNode#writeFlat}. All arrays are doubles so that R gets them in one call; the integer
	 * entries are exact.
	 *
	 * @return	Seven arrays: tree_start (length samples x trees + 1, the last entry the number of nodes), then per node
	 * 			split_attribute, split_value, missing_right, left_child, right_child, leaf_value
	 */
	public double[][] getKeptTreesFlat(){
		final int num_samples = numSamplesAfterBurning();
		final int num_trees_all = num_samples * num_trees;
		double[] tree_start = new double[num_trees_all + 1];
		int total = 0;
		for (int g = 0; g < num_samples; g++){
			for (int m = 0; m < num_trees; m++){
				tree_start[g * num_trees + m] = total;
				total += gibbs_samples_of_bart_trees_after_burn_in[g][m].numNodesAndLeaves();
			}
		}
		tree_start[num_trees_all] = total;
		double[] split_attribute = new double[total];
		double[] split_value = new double[total];
		double[] missing_right = new double[total];
		double[] left_child = new double[total];
		double[] right_child = new double[total];
		double[] leaf_value = new double[total];
		for (int g = 0; g < num_samples; g++){
			for (int m = 0; m < num_trees; m++){
				int k = g * num_trees + m;
				int written = gibbs_samples_of_bart_trees_after_burn_in[g][m].writeFlat((int) tree_start[k],
						split_attribute, split_value, missing_right, left_child, right_child, leaf_value);
				if (written != (int) (tree_start[k + 1] - tree_start[k])){
					throw new IllegalStateException("tree " + k + " has " + written + " nodes, expected " + (int) (tree_start[k + 1] - tree_start[k]));
				}
			}
		}
		return new double[][]{tree_start, split_attribute, split_value, missing_right, left_child, right_child, leaf_value};
	}

	/**
	 * The range of the training response that regression trees are scaled to, as the engine holds it (read-only; for
	 * bart_machine_export). Models saved by old releases, which sent the training data to Java as text, can hold values
	 * that differ in the last digits from the response the R object keeps.
	 *
	 * @return	{y_min, y_max}
	 */
	public double[] getResponseRange(){
		bartMachineRegression first_bart = bart_gibbs_chain_threads[0];
		return new double[]{first_bart.getY_min(), first_bart.getY_max()};
	}

	public bartMachineTreeNode[] extractRawNodeInformation(int g){
		bartMachineTreeNode[] all_trees = new bartMachineTreeNode[num_trees];
		for (int m = 0; m < num_trees; m++) {
			all_trees[m] = gibbs_samples_of_bart_trees_after_burn_in[g][m];
		}
		return all_trees;
	}

	// -------------------------------------------------------------------------
	// R→Java migrations: var importance permutations, cov importance, k-fold CV
	// -------------------------------------------------------------------------

	/** Extract original y values from the training data. */
	private double[] extractYOrig() {
		double[] y = new double[n];
		for (int i = 0; i < n; i++) {
			y[i] = X_y.get(i)[p];
		}
		return y;
	}

	/** Fisher-Yates in-place shuffle of a double array. */
	private void shuffleArray(double[] arr) {
		for (int i = arr.length - 1; i > 0; i--) {
			int j = (int)(StatToolbox.rand() * (i + 1));
			double tmp = arr[i]; arr[i] = arr[j]; arr[j] = tmp;
		}
	}

	/** Build a copy of X_y with y replaced by yNew. */
	private ArrayList<double[]> buildPermutedXy(double[] yNew) {
		ArrayList<double[]> data = new ArrayList<>(n);
		for (int i = 0; i < n; i++) {
			double[] orig = X_y.get(i);
			double[] row = Arrays.copyOf(orig, p + 1);
			row[p] = yNew[i];
			data.add(row);
		}
		return data;
	}

	/**
	 * Build a copy of X_y with the columns in colsToPermute independently shuffled.
	 * colsToPermute uses 0-based column indices into the original feature space.
	 */
	private ArrayList<double[]> permuteXColumns(int[] colsToPermute) {
		double[][] colData = new double[colsToPermute.length][n];
		for (int ci = 0; ci < colsToPermute.length; ci++) {
			int j = colsToPermute[ci];
			for (int i = 0; i < n; i++) colData[ci][i] = X_y.get(i)[j];
			shuffleArray(colData[ci]);
		}
		ArrayList<double[]> data = new ArrayList<>(n);
		for (int i = 0; i < n; i++) {
			double[] orig = X_y.get(i);
			double[] row = Arrays.copyOf(orig, p + 1);
			for (int ci = 0; ci < colsToPermute.length; ci++) {
				row[colsToPermute[ci]] = colData[ci][i];
			}
			data.add(row);
		}
		return data;
	}

	/**
	 * Called first by every task of a permutation or cross-validation run, on the pool thread that runs it: gives the 
	 * thread a generator for the task's own draws (the shuffles) and returns the seed for the task's BART build. With a seed,
	 * both are derived from it and the task's index, so the run is reproducible whatever thread runs which task.
	 *
	 * @param task_index	The index of the task in the run
	 * @return				The seed for the task's BART build (null if this model has no seed)
	 */
	private Integer seedPermutationTask(int task_index) {
		if (seed == null){
			StatToolbox.setThreadRng(use_xoshiro, null);
			return null;
		}
		StatToolbox.setThreadRng(use_xoshiro, (long)StatToolbox.deriveSeed(seed, 2L * task_index));
		return StatToolbox.deriveSeed(seed, 2L * task_index + 1);
	}

	/** 
	 * Create, configure, and build a single-core BART model on the given data (with the given seed, if not null). 
	 * Every draw is made directly from the build's own generator, so the variance of a build on fewer records (e.g. a 
	 * cross-validation fold) is drawn with its own degrees of freedom nu + n_fold.
	 * 
	 * @param sampleVarY	The estimate of the variance of the transformed response that sets the prior on the error variance 
	 * 						(see {@link #setSampleVarY}), or null to have the build use the sample variance of its transformed response
	 * The build has this model's interaction constraints and one chain (the builds of the permutation tests).
	 */
	private bartMachineRegressionMultThread buildPermuteBartMachine(
			ArrayList<double[]> data, int numTrees, int numBurnIn, int numTotal, Integer buildSeed, Double sampleVarY) {
		return buildBartMachineOnRecords(data, numTrees, numBurnIn, numTotal, buildSeed, sampleVarY, false);
	}

	/** 
	 * As {@link #buildPermuteBartMachine(ArrayList, int, int, int, Integer, Double)}: the build always gets this model's 
	 * interaction constraints (if any). If <code>asThisModel</code>, it also gets this model's number of Gibbs chains if 
	 * they were set (see {@link #setNumChains}), which then run one after another on the build's single core (a 
	 * cross-validation fold model is built like the model of all the data). Otherwise the build has one chain.
	 */
	private bartMachineRegressionMultThread buildBartMachineOnRecords(
			ArrayList<double[]> data, int numTrees, int numBurnIn, int numTotal, Integer buildSeed, Double sampleVarY,
			boolean asThisModel) {
		bartMachineRegressionMultThread bart = new bartMachineRegressionMultThread();
		bart.setNumCores(1);
		if (asThisModel && num_chains > 0) bart.setNumChains(num_chains); //right after the number of cores
		bart.setNumTrees(numTrees);
		bart.setNumGibbsBurnIn(numBurnIn);
		bart.setNumGibbsTotalIterations(numTotal);
		bart.setThin(getThin());
		bart.setAlpha(alpha);
		bart.setBeta(beta);
		bart.setK(hyper_k);
		bart.setQ(hyper_q);
		bart.setNU(hyper_nu);
		bart.setProbGrow(prob_grow);
		bart.setProbPrune(prob_prune);
		bart.setMemCacheForSpeed(mem_cache_for_speed);
		bart.setFlushIndicesToSaveRAM(flush_indices_to_save_ram);
		bart.setUseXoshiro(use_xoshiro);
		bart.setDispersedStarts(dispersed_starts);
		bart.setNumCuts(num_cuts);
		if (buildSeed != null) bart.setSeed(buildSeed);
		if (cov_split_prior != null) bart.setCovSplitPrior(cov_split_prior);
		if (sampleVarY != null) bart.setSampleVarY(sampleVarY);
		//the chains of the build share this model's (read-only) constraints, as this model's chains do
		if (interaction_constraints != null) bart.interaction_constraints = interaction_constraints;
		bart.setVerbose(false);
		bart.setData(data);
		bart.Build();
		return bart;
	}

	/**
	 * Compute pseudo-R² = 1 – SSE/SST for an already-built BART model against
	 * the true y values passed in.
	 */
	private double computePseudoRsq(bartMachineRegressionMultThread bart, double[] yTrue) {
		int nObs = yTrue.length;
		double[][] records = new double[nObs][p];
		ArrayList<double[]> data = bart.X_y;
		for (int i = 0; i < nObs; i++) {
			System.arraycopy(data.get(i), 0, records[i], 0, p);
		}
		double[] yHat = bart.getPosteriorMeanForPrediction(records, 1);
		double yBar = 0;
		for (double v : yTrue) yBar += v;
		yBar /= nObs;
		double sse = 0, sst = 0;
		for (int i = 0; i < nObs; i++) {
			double res = yTrue[i] - yHat[i];
			sse += res * res;
			double dev = yTrue[i] - yBar;
			sst += dev * dev;
		}
		return sst == 0 ? 0 : 1.0 - sse / sst;
	}

	/**
	 * Run variable-importance permutation test entirely in Java.
	 *
	 * Row 0 of the result is the average inclusion proportions over numRepsForAvg
	 * regular BART builds on the original data.  Rows 1..numPermuteSamples are the
	 * inclusion proportions from BART builds on y-permuted copies of the data.
	 *
	 * @param numRepsForAvg       number of regular builds to average for row 0
	 * @param numPermuteSamples   number of permutation builds (rows 1..)
	 * @param numTreesForPermute  trees per permutation build
	 * @param type                "splits" or "trees"
	 * @param mseForPermuted      whether this model's prior on the error variance is set from the MSE of an OLS fit
	 *                            (s_sq_y = "mse" in R, see {@link #olsResidualVarianceOfTransformedY}): then the prior of 
	 *                            every build on permuted data is set in the same way from that data, as R's build_bart_machine
	 *                            would; otherwise every build uses this model's estimate (the sample variance of the
	 *                            transformed y or a given estimate, neither of which a permutation of y changes)
	 * @param imputeForOls        impute_missingness_with_x_j_bar_for_lm of this model (used only if mseForPermuted)
	 * @return                    (numPermuteSamples+1) × p matrix
	 */
	public double[][] runVarImportancePermutations(
			int numRepsForAvg, int numPermuteSamples,
			int numTreesForPermute, String type, boolean mseForPermuted, boolean imputeForOls) {

		final int burnIn = Math.min(num_gibbs_burn_in, 250);
		final int total  = burnIn + Math.max(100, num_gibbs_total_iterations - num_gibbs_burn_in);
		final int nBuilds = numRepsForAvg + numPermuteSamples;
		final double[][] results = new double[nBuilds][p];
		final double[] yOrig = extractYOrig();

		int poolSize = Runtime.getRuntime().availableProcessors();
		ArrayList<Callable<Void>> tasks = new ArrayList<>(nBuilds);
		for (int b = 0; b < nBuilds; b++) {
			final int bi = b;
			tasks.add(() -> {
				Integer buildSeed = seedPermutationTask(bi);
				ArrayList<double[]> data;
				//the builds on the data of this model use its prior on the error variance
				Double sampleVarY = sample_var_y;
				if (bi < numRepsForAvg) {
					data = new ArrayList<>(X_y);
				} else {
					double[] yPerm = yOrig.clone();
					shuffleArray(yPerm);
					data = buildPermutedXy(yPerm);
					if (mseForPermuted) sampleVarY = olsResidualVarianceOfTransformedY(data, imputeForOls, sample_var_y);
				}
				bartMachineRegressionMultThread bart =
						buildPermuteBartMachine(data, numTreesForPermute, burnIn, total, buildSeed, sampleVarY);
				results[bi] = bart.getAttributeProps(type);
				return null;
			});
		}
		ParallelTasks.invokeAll(Executors.newFixedThreadPool(poolSize), tasks, "variable importance build");

		// Average the first numRepsForAvg rows into row 0 of output
		double[][] out = new double[numPermuteSamples + 1][p];
		for (int b = 0; b < numRepsForAvg; b++) {
			for (int j = 0; j < p; j++) out[0][j] += results[b][j];
		}
		for (int j = 0; j < p; j++) out[0][j] /= numRepsForAvg;
		for (int b = 0; b < numPermuteSamples; b++) {
			out[b + 1] = results[numRepsForAvg + b];
		}
		return out;
	}

	/**
	 * Run covariate-importance permutation test entirely in Java.
	 *
	 * If colsToPermute is empty, permutes y (omnibus test).
	 * Otherwise permutes the specified columns of X.
	 * Returns numSamples pseudo-R² values from BART builds on permuted data.
	 *
	 * @param colsToPermute  0-based column indices to permute; empty = permute y
	 * @param numSamples     number of permutation samples
	 * @param mseForPermuted whether the prior on the error variance of every build is set from the MSE of an OLS fit to 
	 *                       its permuted data (see {@link #runVarImportancePermutations}); otherwise every build uses this model's
	 * @param imputeForOls   impute_missingness_with_x_j_bar_for_lm of this model (used only if mseForPermuted)
	 * @return               length-numSamples array of pseudo-R² values
	 */
	public double[] runCovariateImportancePermutations(int[] colsToPermute, int numSamples, boolean mseForPermuted, boolean imputeForOls) {
		final int burnIn = Math.min(num_gibbs_burn_in, 250);
		final int total  = burnIn + Math.max(100, num_gibbs_total_iterations - num_gibbs_burn_in);
		final double[] yOrig = extractYOrig();
		final double[] rsqs = new double[numSamples];
		final boolean permuteY = (colsToPermute.length == 0);

		int poolSize = Runtime.getRuntime().availableProcessors();
		ArrayList<Callable<Void>> tasks = new ArrayList<>(numSamples);
		for (int s = 0; s < numSamples; s++) {
			final int si = s;
			tasks.add(() -> {
				Integer buildSeed = seedPermutationTask(si);
				ArrayList<double[]> data;
				if (permuteY) {
					double[] yPerm = yOrig.clone();
					shuffleArray(yPerm);
					data = buildPermutedXy(yPerm);
				} else {
					data = permuteXColumns(colsToPermute);
				}
				Double sampleVarY = mseForPermuted ? olsResidualVarianceOfTransformedY(data, imputeForOls, sample_var_y) : sample_var_y;
				bartMachineRegressionMultThread bart =
						buildPermuteBartMachine(data, num_trees, burnIn, total, buildSeed, sampleVarY);
				rsqs[si] = computePseudoRsq(bart, yOrig);
				return null;
			});
		}
		ParallelTasks.invokeAll(Executors.newFixedThreadPool(poolSize), tasks, "covariate importance permutation build");
		return rsqs;
	}

	/**
	 * Run k-fold cross-validation entirely in Java.
	 *
	 * Builds one BART model per fold in parallel, predicts the held-out records,
	 * and assembles the full-length out-of-fold prediction vector. Each fold model has the settings of this model, 
	 * including its interaction constraints and, if set, its number of Gibbs chains (run one after another on the 
	 * fold's thread); with no number of chains set, a fold model has one chain.
	 *
	 * @param foldAssignments  1-based fold label for every training observation (length n)
	 * @param kFolds           number of folds
	 * @param foldSampleVarY   for each fold, the estimate of the variance of the transformed response of its training records
	 *                         that sets the fold model's prior on the error variance (see {@link #setSampleVarY}); computed in R 
	 *                         as build_bart_machine computes it for a model of those records
	 * @return                 out-of-fold posterior mean predictions (length n)
	 */
	public double[] runKFoldCV(int[] foldAssignments, int kFolds, double[] foldSampleVarY) {
		if (foldSampleVarY.length != kFolds) {
			throw new IllegalArgumentException("foldSampleVarY must have one estimate per fold (" + kFolds + "), not " + foldSampleVarY.length);
		}
		final double[] yhatCV = new double[n];

		int poolSize = Math.min(kFolds, Runtime.getRuntime().availableProcessors());
		ArrayList<Callable<Void>> tasks = new ArrayList<>(kFolds);
		for (int fold = 1; fold <= kFolds; fold++) {
			final int foldId = fold;
			tasks.add(() -> {
				Integer buildSeed = seedPermutationTask(foldId - 1);
				ArrayList<double[]> trainData = new ArrayList<>();
				ArrayList<Integer> testIdx = new ArrayList<>();
				for (int i = 0; i < n; i++) {
					if (foldAssignments[i] == foldId) {
						testIdx.add(i);
					} else {
						double[] orig = X_y.get(i);
						trainData.add(Arrays.copyOf(orig, p + 1));
					}
				}
				//the fold model trains on n_fold < n records and draws its variance directly with df = nu + n_fold; it has this 
				//model's interaction constraints and (if set) number of chains
				bartMachineRegressionMultThread bart =
						buildBartMachineOnRecords(trainData, num_trees,
								num_gibbs_burn_in, num_gibbs_total_iterations, buildSeed, foldSampleVarY[foldId - 1], true);
				double[][] testRecords = new double[testIdx.size()][p];
				for (int k = 0; k < testIdx.size(); k++) {
					System.arraycopy(X_y.get(testIdx.get(k)), 0, testRecords[k], 0, p);
				}
				double[] preds = bart.getPosteriorMeanForPrediction(testRecords, 1);
				for (int k = 0; k < testIdx.size(); k++) {
					yhatCV[testIdx.get(k)] = preds[k];
				}
				return null;
			});
		}
		ParallelTasks.invokeAll(Executors.newFixedThreadPool(poolSize), tasks, "cross-validation fold");
		return yhatCV;
	}

	/**
	 * The sample variance of the residuals of the OLS regression (with intercept) of the transformed response 
	 * y_trans = (y - min(y)) / (max(y) - min(y)) - 0.5 on the covariates of the given records, i.e. what R's 
	 * build_bart_machine computes with s_sq_y = "mse" as <code>var(lm(y_trans ~ ., X)$residuals)</code>. As there, records 
	 * with a missing covariate are omitted or, if imputeForOls, missing covariates are replaced by their column's average
	 * (and columns with no values are dropped). Aliased columns are dropped as R's lm does (a column is aliased if its 
	 * norm orthogonal to the columns before it is below 1e-7 of its own norm), so the estimate agrees with R's to rounding. 
	 * If p >= n, the sample variance of y_trans is returned, as in R.
	 *
	 * @param data			The records (covariates then the response)
	 * @param imputeForOls	Impute missing covariates by their column averages instead of omitting the records
	 * @param fallback		Returned if no record is complete (R stops then, but this is only reached for permuted data)
	 * @return				The estimate
	 */
	protected Double olsResidualVarianceOfTransformedY(ArrayList<double[]> data, boolean imputeForOls, Double fallback) {
		int nData = data.size();
		double yMin = Double.POSITIVE_INFINITY, yMax = Double.NEGATIVE_INFINITY;
		for (double[] row : data) {
			yMin = Math.min(yMin, row[p]);
			yMax = Math.max(yMax, row[p]);
		}
		double yRange = yMax - yMin;
		if (p >= nData) {
			double[] yTrans = new double[nData];
			for (int i = 0; i < nData; i++) yTrans[i] = (data.get(i)[p] - yMin) / yRange - 0.5;
			return StatToolbox.sample_variance(yTrans);
		}
		//the covariates of the design and their averages (for imputation)
		ArrayList<Integer> cols = new ArrayList<>(p);
		double[] colMeans = new double[p];
		for (int j = 0; j < p; j++) {
			double sum = 0;
			int nObs = 0;
			for (double[] row : data) {
				if (!Double.isNaN(row[j])) {
					sum += row[j];
					nObs++;
				}
			}
			colMeans[j] = sum / nObs;
			if (!imputeForOls || nObs > 0) cols.add(j);
		}
		ArrayList<double[]> rows = new ArrayList<>(nData);
		for (double[] row : data) {
			boolean complete = true;
			for (int j : cols) {
				if (Double.isNaN(row[j])) {
					complete = false;
					break;
				}
			}
			if (complete || imputeForOls) rows.add(row);
		}
		int m = rows.size();
		if (m == 0) return fallback;
		int q = cols.size() + 1;
		//column-major design with the intercept first, as in R's model matrix, and the transformed response
		double[][] A = new double[q][m];
		double[] yt = new double[m];
		for (int i = 0; i < m; i++) {
			double[] row = rows.get(i);
			A[0][i] = 1;
			for (int c = 1; c < q; c++) {
				double x = row[cols.get(c - 1)];
				A[c][i] = Double.isNaN(x) ? colMeans[cols.get(c - 1)] : x;
			}
			yt[i] = (row[p] - yMin) / yRange - 0.5;
		}
		//Householder QR, skipping the columns that are (numerically) linear combinations of the columns before them
		final double tol = 1e-7;
		int rank = 0;
		for (int c = 0; c < q && rank < m; c++) {
			double[] a = A[c];
			double origNormSq = 0, normSq = 0;
			for (int i = 0; i < m; i++) origNormSq += a[i] * a[i];
			for (int i = rank; i < m; i++) normSq += a[i] * a[i];
			double norm = Math.sqrt(normSq);
			if (norm == 0 || norm < tol * Math.sqrt(origNormSq)) continue;
			//the reflection I - 2 v v' / v'v with v = a[rank..] - alpha e_1 maps a[rank..] to alpha e_1
			double alpha = a[rank] >= 0 ? -norm : norm;
			double[] v = new double[m - rank];
			for (int i = rank; i < m; i++) v[i - rank] = a[i];
			v[0] -= alpha;
			double vNormSq = 0;
			for (double vi : v) vNormSq += vi * vi;
			for (int c2 = c; c2 < q; c2++) householderReflect(A[c2], v, rank, vNormSq);
			householderReflect(yt, v, rank, vNormSq);
			rank++;
		}
		//the residuals are Q (0, ..., 0, (Q'y)[rank..]), so their sum of squares is that of (Q'y)[rank..]; their mean is
		//zero as the design has an intercept
		double sse = 0;
		for (int i = rank; i < m; i++) sse += yt[i] * yt[i];
		return sse / (m - 1);
	}

	/** Applies the Householder reflection I - 2 v v' / v'v (acting on the entries from <code>from</code> on) to x in place. */
	private static void householderReflect(double[] x, double[] v, int from, double vNormSq) {
		double dot = 0;
		for (int i = 0; i < v.length; i++) dot += v[i] * x[from + i];
		double f = 2 * dot / vNormSq;
		for (int i = 0; i < v.length; i++) x[from + i] -= f * v[i];
	}
}
