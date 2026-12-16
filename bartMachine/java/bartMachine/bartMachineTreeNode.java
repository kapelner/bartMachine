package bartMachine;

import java.io.Serializable;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.HashSet;

import OpenSourceExtensions.UnorderedPair;
import it.unimi.dsi.fastutil.ints.IntArrayList;
import it.unimi.dsi.fastutil.ints.IntOpenHashSet;

/**
 * The class that stores all the information in one node of the BART trees
 * 
 * @author Adam Kapelner and Justin Bleich
 */
@SuppressWarnings("serial")
public class bartMachineTreeNode implements Cloneable, Serializable {

	/**
	 * Fixed to the value Java computed for this class in bartMachine 1.4.4, so models saved with serialize = TRUE
	 * by 1.4.4 or later still load. Never change it: see the note in {@link Classifier}.
	 */
	private static final long serialVersionUID = -1686032111759708787L;

	/** Setting this to true will print out debug information at the node level during Gibbs sampling */
	public static final boolean DEBUG_NODES = false;
	
	/** a flag that represents an invalid double value */
	protected static final double BAD_FLAG_double = -Double.MAX_VALUE;
	/** a flag that represents an invalid integer value */
	protected static final int BAD_FLAG_int = -Integer.MAX_VALUE;
	
	/** a link back to the overall bart model */
	private bartMachine_b_hyperparams bart;	
	/** the parent node of this node */
	public bartMachineTreeNode parent;
	/** the left daughter node */
	public bartMachineTreeNode left;
	/** the right daughter node */
	public bartMachineTreeNode right;
	/** the generation of this node from the top node (root note has generation = 0 by definition) */
	public int depth;
	/** is this node a terminal node? */
	public boolean isLeaf;
	/** the attribute this node makes a decision on */
	public int splitAttributeM = BAD_FLAG_int;
	/** the value this node makes a decision on */
	public double splitValue = BAD_FLAG_double;
	/** send missing data to the right? */ 
	public boolean sendMissingDataRight;
	/** if this is a leaf node, then the result of the prediction for regression, otherwise null */
	public double y_pred = BAD_FLAG_double;
	/** the average of the node responses if applicable (for research purposes only) */
	public double y_avg = BAD_FLAG_double;
	/** the posterior variance in the conditional distribution if applicable (for research purposes only) */
	public double posterior_var = BAD_FLAG_double;
	/** the posterior mean in the conditional distribution if applicable (for research purposes only) */
	public double posterior_mean = BAD_FLAG_double;
	
	/** the number of data points in this node */
	public transient int n_eta;
	/** these are the yhats in the correct order */
	public transient double[] yhats;

	/** the indices in {0, 1, ..., n-1} of the data records in this node */
	protected int[] indicies; //not transient... so indices will be saved upon serialization
	/** 
	 * the y's for ALL n records (shared by reference, never copied, across every node of a tree); the y's in this node are
	 * <code>responses_all[indicies[i]]</code> for i = 0, ..., n_eta - 1. This avoids allocating a per-node copy of
	 * the responses for every node of every tree in every Gibbs sample.
	 */
	protected transient double[] responses_all;
	/** 
	 * A one-element box caching the sum of the responses, y, in this node (NaN if not yet computed). The box is shared by reference
	 * with this node's clones (they have the same <code>responses_all</code>, <code>indicies</code> and <code>n_eta</code>) so a sum 
	 * computed during a Metropolis-Hastings proposal on the proposal tree is reused by the original tree if the proposal is rejected 
	 * and by the leaf value sampling afterwards. Whenever a node's data changes it gets a new box (see {@link #updateWithNewResponsesRecursively}, 
	 * {@link #propagateDataByChangedRule} and {@link #setStumpData}); a box is never reset in place as that would affect the clones.
	 */
	private transient double[] sum_responses_box;
	/** this caches the possible split variables populated only if the <code>mem_cache_for_speed</code> feature is set to on */
	private transient IntArrayList possible_rule_variables;
	/** shared between a node and its proposal-tree clones (same records) so a list computed on a discarded proposal is kept */
	private transient IntArrayList[] prv_box;
	/** this caches the number of possible split values for the attribute <code>n_adj_attr</code> populated only if the <code>mem_cache_for_speed</code> feature is set to on */
	private transient int n_adj = BAD_FLAG_int;
	/** the attribute whose number of possible split values is cached in <code>n_adj</code> */
	private transient int n_adj_attr = BAD_FLAG_int;
	/** 
	 * the counts of the candidate split values of this node's records for recently tabulated attributes (and the position of the 
	 * largest value) populated only if the <code>mem_cache_for_speed</code> feature is set to on. It is shared by
	 * the clones of this node (they have the same records) and dropped whenever the other split caches are.
	 */
	private transient SplitValueRanks.NodeSplitStats split_stats;
	/** this number of possible split variables at this node */
	protected transient int padj = -1;
	/** a tabulation of the counts of attributes being used in split points in this tree */
	private int[] attribute_split_counts;

	public bartMachineTreeNode(){}
	
	
	/**
	 * Creates a new node
	 * 
	 * @param parent		The parent of this node
	 * @param bart		The BART model this node belongs to
	 */
	public bartMachineTreeNode(bartMachineTreeNode parent, bartMachine_b_hyperparams bart){
		this.parent = parent;
		this.yhats = parent.yhats;
		this.bart = bart;
		
		if (parent != null){
			depth = parent.depth + 1;
		}
		isLeaf = true; //default is that it is a leaf
	}
	
	/**
	 * Creates a new node
	 * 
	 * @param parent		The parent of this node
	 */
	public bartMachineTreeNode(bartMachineTreeNode parent){
		this(parent, parent.bart);
	}
	
	/**
	 * Creates a new node
	 * 
	 * @param bart		The BART model this node belongs to
	 */
	public bartMachineTreeNode(bartMachine_b_hyperparams bart) {
		this.bart = bart;
		isLeaf = true;
		depth = 0;
	}

	/**
	 * Creates a cloned copy of the tree beginning at this node by recursing cloning its children.
	 * The clone is shallow to save memory.
	 * 
	 * @return	A cloned copy of this tree
	 */
	public bartMachineTreeNode clone(){
		bartMachineTreeNode copy = new bartMachineTreeNode();
		copy.bart = bart;
		copy.parent = parent;
		copy.isLeaf = isLeaf;
		copy.splitAttributeM = splitAttributeM;
		copy.splitValue = splitValue;
		copy.possible_rule_variables = possible_rule_variables;
		if (possible_rule_variables == null){
			if (prv_box == null) prv_box = new IntArrayList[1];
			copy.prv_box = prv_box;
		}
		copy.sendMissingDataRight = sendMissingDataRight;
		copy.n_adj = n_adj;
		copy.n_adj_attr = n_adj_attr;
		copy.split_stats = split_stats;
		copy.depth = depth;
		copy.responses_all = responses_all;
		copy.indicies = indicies;
		copy.n_eta = n_eta;
		copy.yhats = yhats;
		copy.sum_responses_box = sum_responses_box; //same data, so the sum of the responses can be shared
		
		if (left != null){ //we need to clone the child and mark parent correctly
			copy.left = left.clone();
			copy.left.parent = copy;
		}
		if (right != null){ //we need to clone the child and mark parent correctly
			copy.right = right.clone();
			copy.right.parent = copy;
		}		
		return copy;
	}
	
	/**
	 * The sample average response value at this node
	 * 
	 * @return	The sample average value
	 */
	public double avgResponse(){
		return sumResponsesUncached() / (double)n_eta;
	}
	
	/**
	 * Gathers the y's in this node into a new array (for debugging and illustration purposes only)
	 * 
	 * @return	The y's in this node in the order of <code>indicies</code>
	 */
	public double[] responses(){
		double[] responses = new double[n_eta];
		for (int i = 0; i < n_eta; i++){
			responses[i] = responses_all[indicies[i]];
		}
		return responses;
	}
	
	/**
	 * Search the tree below this current node for terminal nodes that have more than <code>n_rule</code>
	 * data records
	 * 
	 * @param n_rule	The number of data records in in terminal nodes of interest we wish to select
	 * @return			A list of these nodes
	 */
	public ArrayList<bartMachineTreeNode> getTerminalNodesWithDataAboveOrEqualToN(int n_rule){
		ArrayList<bartMachineTreeNode> terminal_nodes_data_above_n = new ArrayList<bartMachineTreeNode>();
		findTerminalNodesDataAboveOrEqualToN(this, terminal_nodes_data_above_n, n_rule);
		return terminal_nodes_data_above_n;
	}
	
	/**
	 * Return all terminal nodes under this node
	 * 
	 * @return	A list of the terminal nodes
	 */
	public ArrayList<bartMachineTreeNode> getTerminalNodes(){
		return getTerminalNodesWithDataAboveOrEqualToN(0);
	}
	
	/**
	 * Search the tree recursively below a node for terminal nodes that have more than <code>n_rule</code>
	 * data records
	 * 
	 * @param node				The node under investigation
	 * @param terminal_nodes	The growing list of nodes that fit this criteria
	 * @param n_rule			The number of data records in in terminal nodes of interest we wish to select
	 */
	private static void findTerminalNodesDataAboveOrEqualToN(bartMachineTreeNode node, ArrayList<bartMachineTreeNode> terminal_nodes, int n_rule) {
		if (node.isLeaf && node.n_eta >= n_rule){
			terminal_nodes.add(node);
		}
		else if (!node.isLeaf){ //as long as we're not in a leaf we should recurse
			if (node.left == null || node.right == null){
				System.err.println("error node no children during findTerminalNodesDataAboveOrEqualToN id: " + node.stringID());
			}			
			findTerminalNodesDataAboveOrEqualToN(node.left, terminal_nodes, n_rule);
			findTerminalNodesDataAboveOrEqualToN(node.right, terminal_nodes, n_rule);
		}
	}
	
	/**
	 * Find a list of prunable and changeable nodes (ie singly internal nodes) 
	 * from this point in the tree and below
	 * 
	 * @return	The list of these nodes
	 */
	public ArrayList<bartMachineTreeNode> getPrunableAndChangeableNodes(){
		ArrayList<bartMachineTreeNode> prunable_and_changeable_nodes = new ArrayList<bartMachineTreeNode>();
		findPrunableAndChangeableNodes(this, prunable_and_changeable_nodes);
		return prunable_and_changeable_nodes;
	}

	/**
	 * Find a list of prunable and changeable nodes (ie singly internal nodes) 
	 * from a node and below using recursion
	 * 
	 * @param node				The node to find singly internal nodes below
	 * @param prunable_nodes	A running list of singly internal nodes
	 */
	private static void findPrunableAndChangeableNodes(bartMachineTreeNode node, ArrayList<bartMachineTreeNode> prunable_nodes) {
		if (node.isLeaf){
			return;
		}
		else if (node.left.isLeaf && node.right.isLeaf){
			prunable_nodes.add(node);
		}
		else {
			findPrunableAndChangeableNodes(node.left, prunable_nodes);
			findPrunableAndChangeableNodes(node.right, prunable_nodes);
		}
	}

	/**
	 * We prune the tree at this node. We cut off its children, mark it as a leaf / terminal node,
	 * and erase its split rule
	 * 
	 * @param node		The node at which to trim the tree at
	 */
	public static void pruneTreeAt(bartMachineTreeNode node) {
		node.left = null;
		node.right = null;
		node.isLeaf = true;
		node.splitAttributeM = BAD_FLAG_int;
		node.splitValue = BAD_FLAG_double;
	}
	
	/**
	 * Find the terminal node at the largest depth from this point in the tree and down
	 * 
	 * @return	The depth of the deepest terminal node
	 */
	public int deepestNode(){
		if (this.isLeaf){
			return 0;
		}
		else {
			int ldn = this.left.deepestNode();
			int rdn = this.right.deepestNode();
			if (ldn > rdn){
				return 1 + ldn;
			}
			else {
				return 1 + rdn;
			}
		}
	}

	/**
	 * Evaluate a record recursively accounting for split rules and the presence of missing data
	 * 
	 * @param record		The record which to evaluate in this tree
	 * @return				The returned prediction from the terminal node that this tree structure maps the record to
	 */
	public double Evaluate(double[] record) {
//		return EvaluateNode(record).y_avg;
		return EvaluateNode(record).y_pred;
	}
	
	public bartMachineTreeNode EvaluateNode(double[] record) {
		bartMachineTreeNode evalNode = this;
		while (true){
			if (evalNode.isLeaf){
				return evalNode;
			}
			//all split rules are less than or equals (this is merely a convention)
			//handle missing data first
			if (Classifier.isMissing(record[evalNode.splitAttributeM])){
				evalNode = evalNode.sendMissingDataRight ? evalNode.right : evalNode.left;
			}			
			else if (record[evalNode.splitAttributeM] <= evalNode.splitValue){
				evalNode = evalNode.left;
			}
			else {
				evalNode = evalNode.right;
			}
		}
	}

	/**
	 * Evaluate a batch of records and add their predictions to the results array.
	 * This version uses in-place partitioning to avoid object allocations.
	 * 
	 * @param records 	the training/test data
	 * @param rowIndices 	the array of row indices (will be partitioned in-place)
	 * @param start 	start index in rowIndices
	 * @param end 		end index in rowIndices (exclusive)
	 * @param results 	the array to accumulate predictions
	 */
	public void evaluateBatch(double[][] records, int[] rowIndices, int start, int end, double[] results) {
		if (start >= end) return;
		
		if (isLeaf) {
			for (int i = start; i < end; i++) {
				results[rowIndices[i]] += y_pred;
			}
			return;
		}
		
		// In-place partition: move all indices that go left to the beginning
		int leftPtr = start;
		int rightPtr = end - 1;
		
		while (leftPtr <= rightPtr) {
			int idx = rowIndices[leftPtr];
			double val = records[idx][splitAttributeM];
			
			boolean goLeft;
			if (Classifier.isMissing(val)) {
				goLeft = !sendMissingDataRight;
			} else {
				goLeft = val <= splitValue;
			}
			
			if (goLeft) {
				leftPtr++;
			} else {
				// Swap with rightPtr
				rowIndices[leftPtr] = rowIndices[rightPtr];
				rowIndices[rightPtr] = idx;
				rightPtr--;
			}
		}
		
		// leftPtr is now the boundary: [start, leftPtr) go left, [leftPtr, end) go right
		left.evaluateBatch(records, rowIndices, start, leftPtr, results);
		right.evaluateBatch(records, rowIndices, leftPtr, end, results);
	}

	/**
	 * Legacy support or convenient entry point for evaluateBatch.
	 */
	public void evaluateBatch(double[][] records, int[] rowIndices, double[] results) {
		evaluateBatch(records, rowIndices, 0, rowIndices.length, results);
	}

	/** Remove all the data in this node and its children recursively to save memory */
	public void flushNodeData() {
		yhats = null;
		if (bart.flush_indices_to_save_ram) {
			indicies = null;	
		}
		responses_all = null;
		clearRulesAndSplitCache();
		
		if (this.left != null)
			this.left.flushNodeData();
		if (this.right != null)
			this.right.flushNodeData();
	}
	
	/** Propagates the records to the appropriate daughter nodes recursively after a change in split rule. */
	public void propagateDataByChangedRule() {		
		if (isLeaf){ //only propagate if we are in a split node and NOT a leaf
			if (DEBUG_NODES){
				printNodeDebugInfo("propagateDataByChangedRule LEAF");
			}
			return;
		}
		partitionDataIntoDaughters();
		materializeDeferredDaughterIndices();
		//recursively propagate to children
		left.propagateDataByChangedRule();
		right.propagateDataByChangedRule();
	}
	
	/**
	 * Propagates the records to the two daughter nodes (which must be leaves) after a change in split rule like
	 * {@link #propagateDataByChangedRule} but the daughters' index arrays are not allocated: the daughters get their
	 * <code>n_eta</code>, responses and sums of responses but their <code>indicies</code> are left <code>null</code> 
	 * and the partitioned indices are kept in the BART model's scratch buffers. This is for a Metropolis-Hastings 
	 * proposal which only needs the daughters' counts and sums to compute the acceptance ratio: if the proposal is accepted, 
	 * {@link #materializeDeferredDaughterIndices} must be called before the scratch buffers are used again (i.e. before the next 
	 * proposal); if it is rejected, the proposal is undone by putting back the original daughters (see
	 * {@link bartMachine_g_mh#metroHastingsPosteriorTreeSpaceIteration}) so nothing needs to be done. The data of this node
	 * is never modified.
	 */
	public void propagateDataToLeafDaughtersDeferred() {
		if (!left.isLeaf || !right.isLeaf){
			propagateDataByChangedRule(); //the general case: allocate right away and recurse
			return;
		}
		partitionDataIntoDaughters();
	}
	
	/**
	 * Splits this node's records among its daughters in one pass. Each daughter's records keep the order they have in this 
	 * node (so each daughter's indices are identical to what they would be by filtering this node's indices), and 
	 * the daughter's responses are gathered in that same order and summed with {@link Tools#sum_array(double[], int)}, 
	 * i.e. the same operations as {@link #sumResponsesUncached} on the daughter. The daughters' indices are left in 
	 * the BART model's partition scratch buffers (see {@link #materializeDeferredDaughterIndices}).
	 */
	private void partitionDataIntoDaughters() {
		// Optimization: Use column-major access for the split attribute
		double[] splitAttributeCol = bart.X_y_by_col.get(splitAttributeM);
		int[] left_indices = bart.getPartitionScratchIndicesLeft();
		int[] right_indices = bart.getPartitionScratchIndicesRight();
		double[] left_responses = bart.getPartitionScratchResponsesLeft();
		double[] right_responses = bart.getPartitionScratchResponsesRight();
		int l = 0;
		int r = 0;
		for (int i = 0; i < n_eta; i++){
			int index = indicies[i];
			if (sendsRecordLeft(splitAttributeCol[index])){
				left_indices[l] = index;
				left_responses[l++] = responses_all[index];
			}
			else {
				right_indices[r] = index;
				right_responses[r++] = responses_all[index];
			}
		}
		//populate the left daughter (the responses vector is shared, the daughter's y's are defined by its indices)
		left.n_eta = l;
		left.responses_all = responses_all;
		left.indicies = null;
		left.sum_responses_box = new double[]{Tools.sum_array(left_responses, l)};
		//populate the right daughter
		right.n_eta = r;
		right.responses_all = responses_all;
		right.indicies = null;
		right.sum_responses_box = new double[]{Tools.sum_array(right_responses, r)};
	}
	
	/**
	 * Gives the daughters of this node their own index arrays copied from the BART model's partition scratch buffers
	 * after {@link #propagateDataToLeafDaughtersDeferred}. This does nothing if the daughters already have them.
	 */
	public void materializeDeferredDaughterIndices() {
		if (left.indicies == null){
			left.indicies = Arrays.copyOf(bart.getPartitionScratchIndicesLeft(), left.n_eta);
		}
		if (right.indicies == null){
			right.indicies = Arrays.copyOf(bart.getPartitionScratchIndicesRight(), right.n_eta);
		}
	}
	
	/**
	 * Does the split rule at this node send a record with this value of the split attribute to the left daughter?
	 * All split rules are less than or equals (this is merely a convention) and missing data is handled first.
	 * 
	 * @param val	The value of the split attribute for the record
	 * @return		True if the record goes left
	 */
	private boolean sendsRecordLeft(double val) {
		if (Classifier.isMissing(val)){
			return !sendMissingDataRight;
		}
		return val <= splitValue;
	}
	
	/**
	 * Update this node and its children with a set of new responses recursively
	 * 
	 * @param new_responses		The new responses
	 */
	public void updateWithNewResponsesRecursively(double[] new_responses) {
		updateWithNewResponsesRecursively(new_responses, false);
	}

	/**
	 * Update this node and its children with a set of new responses recursively and optionally reset the fields that
	 * {@link #clone} does not copy (the sampled leaf values, the cached number of predictors and the cached split counts).
	 * The reset is for a tree that is sampled in place instead of being cloned from the previous Gibbs sample
	 * (see {@link bartMachine_e_gibbs_base#SampleTree}): the tree is then in exactly the state its clone would have.
	 *
	 * @param new_responses		The new responses
	 * @param reset_as_clone	Also reset the fields a clone does not copy?
	 */
	public void updateWithNewResponsesRecursively(double[] new_responses, boolean reset_as_clone) {
		if (reset_as_clone){
			y_pred = BAD_FLAG_double;
			y_avg = BAD_FLAG_double;
			posterior_var = BAD_FLAG_double;
			posterior_mean = BAD_FLAG_double;
			padj = -1;
			attribute_split_counts = null;
		}
		//nuke previous sums and point to the new responses (they are not copied: the y's in this node are
		//new_responses[indicies[i]], gathered only when a sum is needed, so new_responses must not be modified
		//while this tree's node sums can still be computed)
		responses_all = new_responses;
		//a new box (the old one may be shared with clones holding the old responses), created now so the proposal tree cloned from this tree shares it
		sum_responses_box = new double[]{Double.NaN};
		if (DEBUG_NODES){
			System.out.println("new_responses: (size " + new_responses.length + ") [" + Tools.StringJoin(bart.un_transform_y_and_round(new_responses)) + "]");
			printNodeDebugInfo("updateWithNewResponsesRecursively");
		}
		
		if (this.isLeaf){
			return;
		}		
		this.left.updateWithNewResponsesRecursively(new_responses, reset_as_clone);
		this.right.updateWithNewResponsesRecursively(new_responses, reset_as_clone);
	}
	
	/**
	 * How many terminal nodes are below this node?
	 * 
	 * @return	The number of terminal nodes
	 */
	public int numLeaves(){
		if (this.isLeaf){
			return 1;
		}
		else {
			return this.left.numLeaves() + this.right.numLeaves();
		}
	}
	
	/**
	 * Find the total number of nodes (internal and terminal) recursively below this node
	 * 
	 * @return	The number of nodes
	 */
	public int numNodesAndLeaves() {
		if (this.isLeaf){
			return 1;
		}
		else {
			return 1 + this.left.numNodesAndLeaves() + this.right.numNodesAndLeaves();
		}
	}	

	/**
	 * Find the number of singly internal nodes (available for pruning) recursively
	 * from this point in the tree down
	 * 
	 * @return		The number of nodes available for pruning or changing
	 */
	public int numPruneNodesAvailable() {
		if (this.isLeaf){
			return 0;
		}
		if (this.left.isLeaf && this.right.isLeaf){
			return 1;
		}
		return this.left.numPruneNodesAvailable() + this.right.numPruneNodesAvailable();
	}	
	
	/**
	 * Get the prediction for this node transformed back to the original response scale
	 * 
	 * @return	The untransformed prediction
	 */
	public double prediction_untransformed(){
		return y_pred == BAD_FLAG_double ? BAD_FLAG_double : bart.un_transform_y(y_pred);
	}
	
	/**
	 * Find the average repsonse in this node and then transform it back to the original response scale
	 * 
	 * @return	The untransformed average
	 */
	public double avg_response_untransformed(){
		return bart.un_transform_y(avgResponse());
	}

	/**
	 * Find the square of the sum of responses and cache it
	 * 
	 * @return	The squared quantity of the sum of responses
	 */
	public double sumResponsesQuantitySqd() {
		double sum = sumResponses();
		return sum * sum;
	}

	/**
	 * Simply the sum of the repsonses in this node
	 * 
	 * @return	The sum
	 */
	public double sumResponses() {
		if (sum_responses_box == null){
			sum_responses_box = new double[]{Double.NaN};
		}
		double sum = sum_responses_box[0];
		if (Double.isNaN(sum)){
			sum = sumResponsesUncached();
			sum_responses_box[0] = sum;
		}
		return sum;
	}
	
	/**
	 * Computes the sum of the responses in this node without using the cache. The y's are gathered 
	 * (in the order of <code>indicies</code>) into a scratch buffer owned by the BART model and then summed 
	 * with exactly the same summation as {@link Tools#sum_array(double[])} on a node-sized array.
	 * 
	 * @return	The sum
	 */
	private double sumResponsesUncached() {
		double[] scratch = bart.getNodeResponsesScratch();
		for (int i = 0; i < n_eta; i++){
			scratch[i] = responses_all[indicies[i]];
		}
		return Tools.sum_array(scratch, n_eta);
	}
	
	/**
	 * A wrapper to find a list of predictors that are valid for splitting at this node. 
	 * If <code>mem_cache_for_speed</code> is turned on in the construction of the BART model, 
	 * this list gets cached.
	 * 
	 * @return		The list of predictors indexed by the columns in the design matrix
	 */
	protected IntArrayList predictorsThatCouldBeUsedToSplitAtNode() {
		if (bart.mem_cache_for_speed){
			if (possible_rule_variables == null){
				if (prv_box != null && prv_box[0] != null){
					possible_rule_variables = prv_box[0];
				} else {
					possible_rule_variables = tabulatePredictorsThatCouldBeUsedToSplitAtNode();
					if (prv_box != null) prv_box[0] = possible_rule_variables;
				}
			}
			return possible_rule_variables;			
		}
		else {
			return tabulatePredictorsThatCouldBeUsedToSplitAtNode();
		}
	}
	
	/**
	 * Finds a list of predictors that are valid for splitting at this node.
	 * 
	 * @return		The list of predictors indexed by the columns in the design matrix
	 */
	private IntArrayList tabulatePredictorsThatCouldBeUsedToSplitAtNode() {
		boolean[] no_ties = bart.getSplitValueRanks().noTiesByCol();
		boolean two_or_more = indicies.length >= 2;
		//interaction constraints: below a split on a constrained predictor, only it and the predictors it may interact
		//with can be split on. This applies with and without mem_cache_for_speed (it used to be checked only with it,
		//so the constraints were silently ignored when it was off)
		if (parent != null && bart.interaction_constraints != null && bart.interaction_constraints.containsKey(parent.splitAttributeM)) {
			int m = parent.splitAttributeM;
			IntOpenHashSet c = new IntOpenHashSet();
			c.add(m);
			c.addAll(bart.interaction_constraints.get(m));
			IntArrayList out = new IntArrayList();
			for (int j = 0; j < bart.p; j++){
				if (c.contains(j) && canSplit(j, no_ties, two_or_more)){
					out.add(j);
				}
			}
			return out;
		}
		if (bart.mem_cache_for_speed && parent != null){
			//the parent's list is ascending so walking it gives the same list in the same order as the hash set filter did
			IntArrayList par = parent.possible_rule_variables != null ? parent.possible_rule_variables : parent.prv_box[0];
			int[] pe = par.elements();
			int sz = par.size();
			IntArrayList out = null;
			for (int t = 0; t < sz; t++){
				int j = pe[t];
				if (canSplit(j, no_ties, two_or_more)){
					if (out != null) out.add(j);
				} else if (out == null){
					out = new IntArrayList(sz);
					for (int u = 0; u < t; u++) out.add(pe[u]);
				}
			}
			return out == null ? par : out; //nothing dropped: share the parent's (never mutated) list
		}
		IntArrayList out = new IntArrayList();
		for (int j = 0; j < bart.p; j++){
			if (canSplit(j, no_ties, two_or_more)){
				out.add(j);
			}
		}
		return out;
	}

	/** do the node's records have at least two different values of attribute j? (as the scan of consecutive records always decided) */
	private boolean canSplit(int j, boolean[] no_ties, boolean two_or_more) {
		if (no_ties[j]){
			return two_or_more;
		}
		double[] x_dot_j = bart.X_y_by_col.get(j);
		for (int i = 1; i < indicies.length; i++){
			if (x_dot_j[indicies[i - 1]] != x_dot_j[indicies[i]]){
				return true;
			}
		}
		return false;
	}

	/**
	 * Gets the total number of valid split points that can be used for rules at this juncture
	 * for the selected split rule predictor (it will be different for each predictor).
	 * If <code>mem_cache_for_speed</code> is turned on in the construction of the BART model, 
	 * this number gets cached.
	 * 
	 * @return		The number of valid split points  
	 */
	public int nAdj(){
		if (bart.mem_cache_for_speed && n_adj_attr == splitAttributeM){
			return n_adj;
		}
		if (bart.num_cuts > 0){
			//the split values are the cuts of the grid that split the node's records, if any (see pickRandomSplitValue)
			int[] k_range = gridCutRange();
			if (k_range != null){
				return cacheNAdj(k_range[1] - k_range[0] + 1);
			}
		}
		return cacheNAdj(bart.getSplitValueRanks().numSplitValues(indicies, n_eta, splitAttributeM, splitStats()));
	}

	/**
	 * The cuts of the uniform split point grid of the split predictor (see {@link bartMachine_a_base#setNumCuts}) that
	 * split this node's records: the cuts c = lo + k step with min <= c < max, where min and max are the smallest and
	 * largest non-missing values of the predictor among the node's records, so that both daughters get records (the rule
	 * is x <= c, missing values go left or right as the node says).
	 *
	 * @return	{k_lo, k_hi}, the indices of the first and last such cut, or <code>null</code> if no cut of the grid splits the node's records
	 */
	private int[] gridCutRange() {
		double[] x = bart.X_y_by_col.get(splitAttributeM);
		double mn = Double.POSITIVE_INFINITY, mx = Double.NEGATIVE_INFINITY;
		for (int i = 0; i < n_eta; i++){
			double v = x[indicies[i]];
			if (Double.isNaN(v)){
				continue;
			}
			if (v < mn){
				mn = v;
			}
			if (v > mx){
				mx = v;
			}
		}
		if (!(mx > mn)){
			return null;
		}
		double lo = bart.gridLo(splitAttributeM);
		double step = bart.gridStep(splitAttributeM);
		if (step <= 0){
			return null;
		}
		int num_cuts = bart.num_cuts;
		//a first guess from the arithmetic, then corrected with exactly the comparisons the draw and the split use
		int k_lo = (int) Math.max(1, Math.min(num_cuts + 1, Math.ceil((mn - lo) / step) - 1));
		int k_hi = (int) Math.max(0, Math.min(num_cuts, Math.ceil((mx - lo) / step) + 1));
		while (k_lo <= k_hi && gridCut(lo, step, k_lo) < mn){
			k_lo++;
		}
		while (k_hi >= k_lo && gridCut(lo, step, k_hi) >= mx){
			k_hi--;
		}
		return k_hi < k_lo ? null : new int[]{k_lo, k_hi};
	}

	/** the k-th cut of a grid */
	private static double gridCut(double lo, double step, int k) {
		return lo + k * step;
	}
	
	/**
	 * The cache of the per-attribute candidate split value counts of this node's records, or <code>null</code> if
	 * <code>mem_cache_for_speed</code> is off or the node is too small for caching to pay. The cache is valid as long
	 * as the node's records are: whenever a node gets new records (the daughters after a grow or change step) it is
	 * a new node or its split caches are cleared, and the cache also checks the index array it was built for.
	 * 
	 * @return	The cache or <code>null</code>
	 */
	private SplitValueRanks.NodeSplitStats splitStats() {
		if (!bart.mem_cache_for_speed || n_eta < SplitValueRanks.NodeSplitStats.MIN_RECORDS){
			return null;
		}
		if (split_stats == null || !split_stats.isFor(indicies, n_eta)){
			split_stats = new SplitValueRanks.NodeSplitStats(indicies, n_eta, bart.p);
		}
		return split_stats;
	}
	
	/**
	 * Caches the number of valid split points for the selected split rule predictor if 
	 * <code>mem_cache_for_speed</code> is turned on in the construction of the BART model
	 * 
	 * @param n_adj	The number of valid split points
	 * @return		The number of valid split points
	 */
	private int cacheNAdj(int n_adj) {
		if (bart.mem_cache_for_speed){
			this.n_adj = n_adj;
			this.n_adj_attr = splitAttributeM;
		}
		return n_adj;
	}

	/**
	 * Of the valid split values to split at for this split rule at this node, pick one at random.
	 * The valid split values are the unique non-missing values of this node's records for the 
	 * split rule predictor less the maximum, ordered by first appearance scanning the records 
	 * from last to first (see {@link SplitValueRanks}).
	 * <p>
	 * With a uniform split point grid (<code>num_cuts</code> > 0, see {@link bartMachine_a_base#setNumCuts}) the valid
	 * split values are instead the cuts of the grid that split the node's records (see {@link #gridCutRange}), and the
	 * node's distinct values as above if no cut does (e.g. two close values between the same two cuts). Which set
	 * applies depends only on the node's records and the split predictor, and {@link #nAdj} counts the same set, so the
	 * tree prior over the split value is uniform over the set this draws from and its count cancels in the
	 * Metropolis-Hastings ratios of the grow, prune and change steps as with the distinct values (the records of a node
	 * do not change while it has a split rule, so the reverse move sees the same set).
	 *
	 * @return		The randomly selected split value
	 */
	public double pickRandomSplitValue() {
		if (bart.num_cuts > 0){
			int[] k_range = gridCutRange();
			if (k_range != null){
				int num_split_values = cacheNAdj(k_range[1] - k_range[0] + 1);
				int k = k_range[0] + (int) Math.floor(StatToolbox.rand() * num_split_values);
				return gridCut(bart.gridLo(splitAttributeM), bart.gridStep(splitAttributeM), k);
			}
		}
		SplitValueRanks split_value_ranks = bart.getSplitValueRanks();
		SplitValueRanks.NodeSplitStats stats = splitStats();
		//with a cached count the drawn value is found without tabulating (see SplitValueRanks#cachedSplitValue)
		boolean cached = stats != null && stats.isKnown(splitAttributeM);
		int num_split_values = cacheNAdj(cached ? stats.numSplitValues(splitAttributeM) : split_value_ranks.tabulateSplitValues(indicies, n_eta, splitAttributeM, stats));
		if (num_split_values == 0){
			return bartMachineTreeNode.BAD_FLAG_double;
		}
		int rand_index = (int) Math.floor(StatToolbox.rand() * num_split_values);
		return cached ? split_value_ranks.cachedSplitValue(indicies, n_eta, splitAttributeM, stats, rand_index) : split_value_ranks.tabulatedSplitValue(splitAttributeM, rand_index);
	}
	
	/**
	 * Is this node a stump? That is, does it have no parents and no children?
	 * 
	 * @return	True if it's a stump
	 */
	public boolean isStump() {
		return parent == null && left == null && right == null;
	}
	
	/**
	 * Find the string ID of this node
	 * 
	 * @return	The unique ID of this node
	 */
	public String stringID() {
		return toString().split("@")[1];
	}	

	/**
	 * When a new stump gets created, this function sets its data. This allows
	 * the stump to grow a tree within a BART model
	 * 
	 * @param X_y		the training data that will be filtered down the tree structure
	 * @param y_trans	the transformed responses that correspond to the <code>X_y</code> data records
	 * @param p			the number of attributes in the training data
	 */
	public void setStumpData(ArrayList<double[]> X_y, double[] y_trans, int p) {
		//pull out X data, set y's, and indices appropriately
		n_eta = X_y.size();
		
		responses_all = new double[n_eta];
		indicies = new int[n_eta];
		
		
		for (int i = 0; i < n_eta; i++){
			indicies[i] = i;
		}
		for (int i = 0; i < n_eta; i++){
			responses_all[i] = y_trans[i];
		}	

		//initialize the yhats
		yhats = new double[n_eta];
		sum_responses_box = null;
		//initialize sendMissing
		sendMissingDataRight = pickRandomDirectionForMissingData();
		
		if (DEBUG_NODES){
			printNodeDebugInfo("setStumpData");
		}
	}

	/** Given new yhat predictions, update them for this node */
	public void updateYHatsWithPrediction() {		
		//a plain scalar loop: the Vector API scatter (intoArray with an index map) is not intrinsified
		//on AVX2 hardware and falls back to slow, allocating per-lane code
		for (int i = 0; i < indicies.length; i++){
			yhats[indicies[i]] = y_pred;
		}
		if (DEBUG_NODES){
			printNodeDebugInfo("updateYHatsWithPrediction");
		}
	}
	
	/** 
	 * Given new yhat predictions, update them for this node and add the prediction to one or two running sums at this
	 * node's records in the same pass (each entry of a running sum gets the single addition <code>sum[i] + y_pred</code>)
	 * 
	 * @param running_sum	The vector (of length n) to add this node's prediction into at this node's records
	 * @param running_sum_2	Another such vector or <code>null</code> if none
	 */
	public void updateYHatsWithPrediction(double[] running_sum, double[] running_sum_2) {
		final double pred = y_pred;
		if (running_sum_2 == null){
			for (int i = 0; i < indicies.length; i++){
				int index = indicies[i];
				yhats[index] = pred;
				running_sum[index] += pred;
			}
		}
		else {
			for (int i = 0; i < indicies.length; i++){
				int index = indicies[i];
				yhats[index] = pred;
				running_sum[index] += pred;
				running_sum_2[index] += pred;
			}
		}
		if (DEBUG_NODES){
			printNodeDebugInfo("updateYHatsWithPrediction");
		}
	}
	
	/**
	 * A wrapper to find the attributes used
	 * @return
	 */
	public int[] attributeSplitCounts() {
		//if never run, build from scratch
		if (attribute_split_counts == null){
			attribute_split_counts = new int[bart.p];
			attributeSplitCountsInner(attribute_split_counts);
		}
		//otherwise return cached copy
		return attribute_split_counts;
	}
	
	public void attributeSplitCountsInner(int[] counts) {
		if (this.isLeaf){
			return;
		}
		counts[this.splitAttributeM]++;
		left.attributeSplitCountsInner(counts);
		right.attributeSplitCountsInner(counts);
	}	

	/**
	 * A wrapper to find all interactions recursively by checking all splits underneath this node
	 *  
	 * @param set_of_interaction_pairs	A running list of interaction pairs
	 */
	public void findInteractions(HashSet<UnorderedPair<Integer>> set_of_interaction_pairs) {		
		if (this.isLeaf){
			return;
		}
		//add all pairs for which this split at this node interacts
		findSplitAttributesUsedUnderneath(this.splitAttributeM, set_of_interaction_pairs);
		//recurse further to all the children
		this.left.findInteractions(set_of_interaction_pairs);
		this.right.findInteractions(set_of_interaction_pairs);
		
	}

	/**
	 * Finds interactions recursively for one node's attribute by checking all splits underneath this node
	 * 
	 * @param interacted_attribute			The attribute in the top node that is being interacted with split rules in the daughter nodes
	 * @param set_of_interaction_pairs		A running list of interaction pairs
	 */
	private void findSplitAttributesUsedUnderneath(int interacted_attribute, HashSet<UnorderedPair<Integer>> set_of_interaction_pairs) {
		if (this.isLeaf){
			return;
		}
		//add new pair
		if (!this.left.isLeaf){
			set_of_interaction_pairs.add(new UnorderedPair<Integer>(interacted_attribute, this.left.splitAttributeM));
		}
		if (!this.right.isLeaf){
			set_of_interaction_pairs.add(new UnorderedPair<Integer>(interacted_attribute, this.right.splitAttributeM));
		}
		//now recurse
		this.left.findSplitAttributesUsedUnderneath(interacted_attribute, set_of_interaction_pairs);
		this.right.findSplitAttributesUsedUnderneath(interacted_attribute, set_of_interaction_pairs);
	}

	/** When <code>mem_cache_for_speed</code> is set in the BART model, running this function will reset the caches for this node's valid predictors and valid split values */
	public void clearRulesAndSplitCache() {
		possible_rule_variables = null;
		prv_box = null;
		n_adj = BAD_FLAG_int;
		n_adj_attr = BAD_FLAG_int;
		split_stats = null;
	}
	
	/** Reset the caches for valid predictors and valid split values for this node and its children recursively */
	public void clearRulesAndSplitCacheRecursively() {
		clearRulesAndSplitCache();
		if (this.left != null)
			this.left.clearRulesAndSplitCacheRecursively();
		if (this.right != null)
			this.right.clearRulesAndSplitCacheRecursively();
	}
	
	/**
	 * Picks a random direction for missing data to flow down the tree from this node. As of
	 * now, this is a 50-50 coin flip left:right.
	 * 
	 * @return	True / false is returned
	 */
	public static boolean pickRandomDirectionForMissingData() {
		return StatToolbox.rand() < 0.5 ? false : true;
	}
	
	/**
	 * In debugging, print a string that codes this node's location in the entire tree
	 * 	
	 * @param show_parent	Show a character if this node is a stump
	 * @return				The coded string
	 */
	public String stringLocation(boolean show_parent) {
		if (this.parent == null){
			return show_parent ? "P" : "";
		}
		else if (this.parent.left == this){
			return this.parent.stringLocation(false) + "L";
		}
		else if (this.parent.right == this){
			return this.parent.stringLocation(false) + "R";
		}
		else {
			return this.parent.stringLocation(false) + "?";
		}
	}	
	
	public String stringLocation() {
		return stringLocation(true);
	}

	/**
	 * Prints debug information about this node, its parent and its immediate children
	 * 
	 * @param title		A string to print within this message
	 */
	public void printNodeDebugInfo(String title) {		
		System.out.println("\n" + title + " node debug info for " + this.stringLocation(true) + (isLeaf ? " (LEAF) " : " (INTERNAL NODE) ") + " d = " + depth);
		System.out.println("-----------------------------------------");
		System.out.println("n_eta = " + n_eta + " y_pred = " + (y_pred == BAD_FLAG_double ? "BLANK" : bart.un_transform_y_and_round(y_pred)));
		System.out.println("parent = " + parent + " left = " + left + " right = " + right);
		
		if (this.parent != null){
			System.out.println("----- PARENT RULE:   X_" + parent.splitAttributeM + " <= " + parent.splitValue + " & M -> " + (parent.sendMissingDataRight ? "R" : "L") + " ------");
			//get vals of this x currently here
			double[] x_dot_j = bart.X_y_by_col.get(parent.splitAttributeM);
			double[] x_dot_j_node = new double[n_eta];
			for (int i = 0; i < n_eta; i++){
				x_dot_j_node[i] = x_dot_j[indicies[i]];
			}
			Arrays.sort(x_dot_j_node);
			System.out.println("   all X_" + parent.splitAttributeM + " values here: [" + Tools.StringJoin(x_dot_j_node) + "]");
		}
		
		if (!isLeaf){
			System.out.println("----- RULE:   X_" + splitAttributeM + " <= " + splitValue + " & M -> " + (sendMissingDataRight ? "R" : "L") + " ------");
			//get vals of this x currently here
			double[] x_dot_j = bart.X_y_by_col.get(splitAttributeM);
			double[] x_dot_j_node = new double[n_eta];
			for (int i = 0; i < n_eta; i++){
				x_dot_j_node[i] = x_dot_j[indicies[i]];
			}
			Arrays.sort(x_dot_j_node);
			System.out.println("   all X_" + splitAttributeM + " values here: [" + Tools.StringJoin(x_dot_j_node) + "]");
		}	

		
		System.out.println("sum_responses_qty = " + sumResponses() + " sum_responses_qty_sqd = " + sumResponsesQuantitySqd());
		
		if (bart.mem_cache_for_speed){
			System.out.println("possible_rule_variables: [" + Tools.StringJoin(possible_rule_variables, ", ") + "]");
			System.out.println("n_adj: " + (n_adj_attr == BAD_FLAG_int ? "NOT CACHED" : n_adj + " for X_" + n_adj_attr));
		}
		
		double[] responses = responses();
		System.out.println("responses: (size " + responses.length + ") [" + Tools.StringJoin(bart.un_transform_y_and_round(responses)) + "]");
		System.out.println("indicies: (size " + indicies.length + ") [" + Tools.StringJoin(indicies) + "]");
		if (Arrays.equals(yhats, new double[yhats.length])){
			System.out.println("y_hat_vec: (size " + yhats.length + ") [ BLANK ]");
		}
		else {
			System.out.println("y_hat_vec: (size " + yhats.length + ") [" + Tools.StringJoin(bart.un_transform_y_and_round(yhats)) + "]");
		}
		System.out.println("-----------------------------------------\n\n\n");
	}
	
	public bartMachineTreeNode getLeft() {
		return left;
	}
	public bartMachineTreeNode getRight() {
		return right;
	}
	public int getGeneration() {
		return depth;
	}
	public void setGeneration(int generation) {
		this.depth = generation;
	}	
	public boolean isLeaf() {
		return isLeaf;
	}
	public void setLeaf(boolean isLeaf) {
		this.isLeaf = isLeaf;
	}
	public void setLeft(bartMachineTreeNode left) {
		this.left = left;
	}
	public void setRight(bartMachineTreeNode right) {
		this.right = right;
	}
	public int getSplitAttributeM() {
		return splitAttributeM;
	}
	public void setSplitAttributeM(int splitAttributeM) {
		this.splitAttributeM = splitAttributeM;
	}
	public double getSplitValue() {
		return splitValue;
	}
	public void setSplitValue(double splitValue) {
		this.splitValue = splitValue;
	}
	/** @return	Whether a record whose split attribute is missing goes to the right daughter (read-only; for split nodes) */
	public boolean getSendMissingDataRight() {
		return sendMissingDataRight;
	}
	/** @return	The leaf value on the transformed scale of the response, as summed by prediction (read-only; for leaves) */
	public double getLeafValue() {
		return y_pred;
	}

	/**
	 * Writes this tree into flat arrays (read-only: the tree is not changed), in the layout of bart_machine_export (see
	 * inst/export_format.md): nodes in breadth-first order starting at <code>start</code>, the root first, and the two
	 * daughters of a split node next to each other (left, then right). Child positions are counted from the root, so
	 * that each tree stands alone. Leaves have split attribute -1, a split value and missing-data direction of NaN, and
	 * children -1; split nodes have a leaf value of NaN.
	 *
	 * @param start				Where the root goes in the arrays
	 * @param split_attribute	The 0-based index of the split attribute (column of the training model matrix), -1 for leaves
	 * @param split_value		Records with a value at most this go left
	 * @param missing_right		1 if a missing value goes right, 0 if it goes left
	 * @param left_child		Position of the left daughter counted from the root, -1 for leaves
	 * @param right_child		Position of the right daughter counted from the root, -1 for leaves
	 * @param leaf_value		The leaf value (see {@link #getLeafValue})
	 * @return					The number of nodes written (as {@link #numNodesAndLeaves})
	 */
	public int writeFlat(int start, double[] split_attribute, double[] split_value, double[] missing_right,
			double[] left_child, double[] right_child, double[] leaf_value) {
		java.util.ArrayDeque<bartMachineTreeNode> queue = new java.util.ArrayDeque<bartMachineTreeNode>();
		queue.add(this);
		int written = 0;
		int next_free = 1;
		while (!queue.isEmpty()){
			bartMachineTreeNode node = queue.poll();
			int k = start + written;
			if (node.isLeaf()){
				split_attribute[k] = -1;
				split_value[k] = Double.NaN;
				missing_right[k] = Double.NaN;
				left_child[k] = -1;
				right_child[k] = -1;
				leaf_value[k] = node.getLeafValue();
			}
			else {
				split_attribute[k] = node.getSplitAttributeM();
				split_value[k] = node.getSplitValue();
				missing_right[k] = node.getSendMissingDataRight() ? 1 : 0;
				left_child[k] = next_free;
				right_child[k] = next_free + 1;
				next_free += 2;
				leaf_value[k] = Double.NaN;
				queue.add(node.getLeft());
				queue.add(node.getRight());
			}
			written++;
		}
		return written;
	}

}
