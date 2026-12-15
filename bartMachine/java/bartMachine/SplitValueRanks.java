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
		int[] ranks = ranks_by_col[j];
		nextMark();
		int num_unique = 0;
		for (int i = n_eta - 1; i >= 0; i--){
			int k = ranks[indicies[i]];
			if (k >= 0 && marks[k] != mark){
				marks[k] = mark;
				num_unique++;
			}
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
}
