package bartMachine;

import java.util.ArrayList;
import java.util.Arrays;

/**
 * The training data pre-ranked once per model so that the candidate split values
 * of a node can be enumerated without hashing doubles. Each column is replaced by the
 * rank of each value among the column's sorted unique values and the distinct values
 * found at a node are tracked with a reusable mark array over those ranks.
 *
 * The candidate split values at a node for an attribute are the unique non-missing
 * values of the node's records, in order of first appearance when the node's records
 * are scanned from last to first, with the largest value removed. This is exactly the
 * order the previous hash set and array implementation indexed into when a split
 * value was drawn uniformly at random, so draws are unchanged for a fixed seed.
 *
 * One instance belongs to one BART model (one Gibbs chain) and its scratch space
 * is not safe to share between threads.
 *
 * When <code>mem_cache_for_speed</code> is on, a node keeps a compact {@link NodeSplitStats}
 * holding, for the attributes recently tabulated at it, only the number of distinct candidate values
 * and the position of the largest in candidate order (three ints per slot, at most 16 slots, no value
 * lists, so its size does not grow with the number of attributes). Given
 * them a split value is drawn without tabulating again: the same single uniform draw is made and
 * the drawn candidate is found by a scan that stops at it, or directly by position when all the
 * node's values are distinct and non-missing (the usual case for a continuous attribute).
 *
 * @author Adam Kapelner and Justin Bleich
 */
public class SplitValueRanks {

	/** the rank of each record's value among its column's sorted unique values, or -1 if it can never be a split value */
	private final int[][] ranks_by_col;
	/** the sorted unique values of each column (with -0.0 recorded as 0.0) */
	private final double[][] unique_vals_by_col;
	/** marks the ranks seen at the node being tabulated */
	private final int[] marks;
	/** the mark for the node currently being tabulated */
	private int mark;
	/** the ranks of the last tabulated candidate split values in candidate order */
	private final int[] tabulated_ranks;
	/** true if column j has n distinct non-missing values, so any two records differ */
	private final boolean[] no_ties_by_col;

	public boolean[] noTiesByCol() {
		return no_ties_by_col;
	}

	/**
	 * Ranks the training data
	 *
	 * @param X_y_by_col	The training data by column
	 * @param n				The number of records
	 * @param p				The number of attributes
	 */
	public SplitValueRanks(ArrayList<double[]> X_y_by_col, int n, int p) {
		ranks_by_col = new int[p][];
		unique_vals_by_col = new double[p][];
		java.util.stream.IntStream.range(0, p).parallel().forEach(j -> {
			double[] x_dot_j = X_y_by_col.get(j);
			double[] vals = new double[n];
			int num_vals = 0;
			for (int i = 0; i < n; i++){
				if (isSplitCandidate(x_dot_j[i])){
					vals[num_vals++] = normalize(x_dot_j[i]);
				}
			}
			Arrays.sort(vals, 0, num_vals);
			int num_unique = 0;
			for (int i = 0; i < num_vals; i++){
				if (num_unique == 0 || vals[i] != vals[num_unique - 1]){
					vals[num_unique++] = vals[i];
				}
			}
			double[] unique_vals = Arrays.copyOf(vals, num_unique);
			int[] ranks = new int[n];
			for (int i = 0; i < n; i++){
				ranks[i] = isSplitCandidate(x_dot_j[i]) ? Arrays.binarySearch(unique_vals, normalize(x_dot_j[i])) : -1;
			}
			ranks_by_col[j] = ranks;
			unique_vals_by_col[j] = unique_vals;
		});
		no_ties_by_col = new boolean[p];
		for (int j = 0; j < p; j++){
			no_ties_by_col[j] = unique_vals_by_col[j].length == n;
		}
		int max_unique = 1;
		for (int j = 0; j < p; j++){
			max_unique = Math.max(max_unique, unique_vals_by_col[j].length);
		}
		marks = new int[max_unique];
		tabulated_ranks = new int[max_unique];
	}

	/**
	 * Missing values can never be split values. Neither can the internal bad flag value,
	 * which was always removed from the candidate split values along with the missing values.
	 */
	private static boolean isSplitCandidate(double x) {
		return !Classifier.isMissing(x) && x != bartMachineTreeNode.BAD_FLAG_double;
	}

	/** Records -0.0 as 0.0 as split values always have been */
	private static double normalize(double x) {
		return x == 0.0 ? 0.0 : x;
	}

	/** Begin marking a new node */
	private void nextMark() {
		if (++mark == Integer.MAX_VALUE){
			Arrays.fill(marks, 0);
			mark = 1;
		}
	}

	/**
	 * Count the candidate split values at a node for an attribute
	 *
	 * @param indicies	The indices of the records in the node
	 * @param n_eta		The number of records in the node
	 * @param j			The attribute
	 * @return			The number of candidate split values
	 */
	public int numSplitValues(int[] indicies, int n_eta, int j) {
		return numSplitValues(indicies, n_eta, j, null);
	}

	/**
	 * Count the candidate split values at a node for an attribute using and filling the node's cache
	 *
	 * @param indicies	The indices of the records in the node
	 * @param n_eta		The number of records in the node
	 * @param j			The attribute
	 * @param stats		The node's cache (for these records) or <code>null</code> if none
	 * @return			The number of candidate split values
	 */
	public int numSplitValues(int[] indicies, int n_eta, int j, NodeSplitStats stats) {
		if (stats != null && stats.isKnown(j)){
			return stats.numSplitValues(j);
		}
		int[] ranks = ranks_by_col[j];
		nextMark();
		int num_unique = 0;
		int max_k = -1;
		int max_pos = -1;
		for (int i = n_eta - 1; i >= 0; i--){
			int k = ranks[indicies[i]];
			if (k >= 0 && marks[k] != mark){
				marks[k] = mark;
				if (k > max_k){
					max_k = k;
					max_pos = num_unique;
				}
				num_unique++;
			}
		}
		if (stats != null){
			stats.set(j, num_unique, max_pos);
		}
		return num_unique == 0 ? 0 : num_unique - 1; //the max is never a split value
	}

	/**
	 * Tabulate the candidate split values at a node for an attribute in candidate order.
	 * They can then be read with {@link #tabulatedSplitValue(int, int)} until the next tabulation.
	 *
	 * @param indicies	The indices of the records in the node
	 * @param n_eta		The number of records in the node
	 * @param j			The attribute
	 * @return			The number of candidate split values
	 */
	public int tabulateSplitValues(int[] indicies, int n_eta, int j) {
		return tabulateSplitValues(indicies, n_eta, j, null);
	}

	/**
	 * Tabulate the candidate split values at a node for an attribute in candidate order and record their count 
	 * in the node's cache. They can then be read with {@link #tabulatedSplitValue(int, int)} until the next tabulation.
	 *
	 * @param indicies	The indices of the records in the node
	 * @param n_eta		The number of records in the node
	 * @param j			The attribute
	 * @param stats		The node's cache (for these records) or <code>null</code> if none
	 * @return			The number of candidate split values
	 */
	public int tabulateSplitValues(int[] indicies, int n_eta, int j, NodeSplitStats stats) {
		int[] ranks = ranks_by_col[j];
		nextMark();
		int num_unique = 0;
		int max_k = -1;
		int max_pos = -1;
		for (int i = n_eta - 1; i >= 0; i--){
			int k = ranks[indicies[i]];
			if (k >= 0 && marks[k] != mark){
				marks[k] = mark;
				if (k > max_k){
					max_k = k;
					max_pos = num_unique;
				}
				tabulated_ranks[num_unique++] = k;
			}
		}
		if (stats != null){
			stats.set(j, num_unique, max_pos);
		}
		if (num_unique == 0){
			return 0;
		}
		//the max is never a split value: remove it keeping the others in order
		System.arraycopy(tabulated_ranks, max_pos + 1, tabulated_ranks, max_pos, num_unique - max_pos - 1);
		return num_unique - 1;
	}

	/**
	 * Get one of the last tabulated candidate split values
	 *
	 * @param j			The attribute that was tabulated
	 * @param index		The index of the split value in candidate order
	 * @return			The split value
	 */
	public double tabulatedSplitValue(int j, int index) {
		return unique_vals_by_col[j][tabulated_ranks[index]];
	}

	/**
	 * Get a candidate split value at a node whose count for this attribute is cached, without tabulating. 
	 * This is the value {@link #tabulatedSplitValue(int, int)} returns after tabulating the node: the candidates
	 * are the distinct values in order of first appearance (scanning the records from last to first) with the
	 * largest, at distinct position <code>max_pos</code>, removed, so candidate <code>index</code> is distinct 
	 * value number <code>index</code> if <code>index &lt; max_pos</code> and number <code>index + 1</code> otherwise.
	 *
	 * @param indicies	The indices of the records in the node (the ones the cache was built for)
	 * @param n_eta		The number of records in the node
	 * @param j			The attribute
	 * @param stats		The node's cache holding the count for attribute <code>j</code>
	 * @param index		The index of the split value in candidate order (less than the number of candidates)
	 * @return			The split value
	 */
	public double cachedSplitValue(int[] indicies, int n_eta, int j, NodeSplitStats stats, int index) {
		int max_pos = stats.maxPos(j);
		int target = index < max_pos ? index : index + 1;
		int[] ranks = ranks_by_col[j];
		if (stats.numUnique(j) == n_eta){
			//every record has a distinct, non-missing value so distinct value number d is the d-th record from the end
			return unique_vals_by_col[j][ranks[indicies[n_eta - 1 - target]]];
		}
		nextMark();
		int d = 0;
		for (int i = n_eta - 1; i >= 0; i--){
			int k = ranks[indicies[i]];
			if (k >= 0 && marks[k] != mark){
				if (d == target){
					return unique_vals_by_col[j][k];
				}
				marks[k] = mark;
				d++;
			}
		}
		throw new IllegalStateException("split value cache does not match the node's records");
	}

	/**
	 * The cached candidate split value counts at one node: for an attribute, the number of distinct non-missing
	 * values of the node's records and the position of the largest value in candidate order. It is tied to the
	 * node's record index array. Attribute j is kept in slot j mod the number of slots (a direct-mapped cache with
	 * at most {@link #MAX_SLOTS} slots, so there is one slot per attribute when there are no more attributes than
	 * that); a newer attribute in the same slot evicts the older one, which is then simply tabulated again.
	 */
	public static final class NodeSplitStats {
		/** nodes with fewer records than this are cheaper to tabulate than to cache */
		public static final int MIN_RECORDS = 32;
		/** the maximum number of attributes cached at one node */
		public static final int MAX_SLOTS = 16;
		/** the index array of the node's records the stats were built for */
		private final int[] indicies;
		/** the number of the node's records */
		private final int n_eta;
		/** the number of slots */
		private final int num_slots;
		/** for slot s: entry 3s is one more than the attribute held (0 if empty), entry 3s + 1 one more than its number of distinct values and entry 3s + 2 the position of the largest */
		private final int[] stats;

		public NodeSplitStats(int[] indicies, int n_eta, int p) {
			this.indicies = indicies;
			this.n_eta = n_eta;
			this.num_slots = Math.max(1, Math.min(p, MAX_SLOTS));
			this.stats = new int[3 * num_slots];
		}

		/** The index in <code>stats</code> of the slot for attribute j */
		private int slot(int j) {
			return 3 * (j % num_slots);
		}

		/** Were these stats built for these records? */
		public boolean isFor(int[] indicies, int n_eta) {
			return this.indicies == indicies && this.n_eta == n_eta;
		}

		/** Is the count for attribute j known? */
		public boolean isKnown(int j) {
			return stats[slot(j)] == j + 1;
		}

		/** The number of distinct non-missing values for attribute j (which must be known) */
		public int numUnique(int j) {
			return stats[slot(j) + 1] - 1;
		}

		/** The number of candidate split values for attribute j (the max is never a split value) */
		public int numSplitValues(int j) {
			int num_unique = numUnique(j);
			return num_unique == 0 ? 0 : num_unique - 1;
		}

		/** The position in candidate order of the largest value for attribute j (which must be known) */
		public int maxPos(int j) {
			return stats[slot(j) + 2];
		}

		void set(int j, int num_unique, int max_pos) {
			int s = slot(j);
			stats[s] = j + 1;
			stats[s + 1] = num_unique + 1;
			stats[s + 2] = max_pos;
		}
	}
}
