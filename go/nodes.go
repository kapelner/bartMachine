package bartmachine

// R's convergence diagnostics, linearity test, early stop of permutation tests, node functions and model matrix (bartMachine 2.3.0)

// #include "bridge.h"
import "C"

import (
	"context"
	"math"
	"unsafe"
)

// ConvergenceOptions are the settings of Model.BartMachineConvergenceDiagnostics; DefaultConvergenceOptions gives R's.
type ConvergenceOptions struct {
	// NumRows evenly spaced rows of the training data at which f(x) is checked (R's num_rows, 50; 0: f(x) is not checked)
	NumRows int
	// Rows (from 0, as Go indexes) at which f(x) is checked instead, if not nil (R's rows, which count from 1)
	Rows []int
	// RhatThreshold: R-hat above it flags a quantity (1.01)
	RhatThreshold float64
	// GewekeFrac1, GewekeFrac2: the Geweke z-score compares the mean of the first GewekeFrac1 (0.1) of each chain with that of its last
	// GewekeFrac2 (0.5)
	GewekeFrac1, GewekeFrac2 float64
	// GewekeZThreshold: |z| above it flags a quantity (1.96)
	GewekeZThreshold float64
	// MaxRowsShown: the most flagged rows that the text lists (R's max_rows_shown of print(), 10)
	MaxRowsShown int
}

// DefaultConvergenceOptions returns R's defaults.
func DefaultConvergenceOptions() *ConvergenceOptions {
	return &ConvergenceOptions{NumRows: 50, RhatThreshold: 1.01, GewekeFrac1: 0.1, GewekeFrac2: 0.5, GewekeZThreshold: 1.96, MaxRowsShown: 10}
}

// ConvergenceDiagnostics are R's bart_machine_convergence_diagnostics(): the numbers and the text that R's print() of them shows.
type ConvergenceDiagnostics struct {
	// Results has one entry per quantity checked (sigma^2, k, the number of leaves, then f(x) at each row): quantity (0 sigma^2, 1 k, 2 number of
	// leaves, 3 f(x), 5 tau^2 of random intercepts), row, rhat, ess_bulk, ess_tail, flag, geweke_z_max, geweke_flag, geweke_z (quantities x chains); and max_rhat, converged,
	// num_chains, draws_per_chain, thin, draws_per_chain_f, chains_f, rows, rhat_threshold, geweke_frac, geweke_z_threshold, dispersed_starts,
	// classification. NaN is R's NA. row, rows (the training rows checked) and chains_f (the chains used for f(x)) count from 0, as Go indexes;
	// row is NaN but for f(x). Of a multiclass model the quantities are the number of leaves of every forest (2) and the probability of every class at
	// the rows (4, all rows of the first class first), and class is the class of each: its number in ClassLabels, from 0 (for the leaves, that of
	// the forest).
	Results Results
	// Text is R's print() of the diagnostics, line for line; like R, it numbers the rows from 1.
	Text string
}

// String returns the text.
func (d *ConvergenceDiagnostics) String() string { return d.Text }

// Converged tells whether every R-hat is at most the threshold; known is false if no R-hat could be computed.
func (d *ConvergenceDiagnostics) Converged() (converged, known bool) {
	c := d.Results.Values("converged")
	if len(c) == 0 || math.IsNaN(c[0]) {
		return false, false
	}
	return c[0] != 0, true
}

// optionalTable is the table of C, or nil for no table.
func (s *session) optionalTable(t *Table) (*C.bart_table, error) {
	if t == nil {
		return nil, nil
	}
	return s.table(t)
}

// diagnose checks the convergence of a model of any kind: call gets the rows (as C counts them), and text its results.
func (s *session) diagnose(training *Table, opts *ConvergenceOptions, numThreads int,
	call func(table *C.bart_table, numRows C.int32_t, rows *C.int32_t, threads C.int32_t, out **C.bart_results) C.bart_status,
	text func(r *C.bart_results, shown C.int32_t, buffer *C.char, size *C.size_t) C.bart_status) (*ConvergenceDiagnostics, error) {
	table, err := s.optionalTable(training)
	if err != nil {
		return nil, err
	}
	numRows, err := int32Of("NumRows", opts.NumRows)
	if err != nil {
		return nil, err
	}
	var rows []int32
	if opts.Rows != nil {
		if numRows, err = int32Of("the number of rows", len(opts.Rows)); err != nil {
			return nil, err
		}
		for _, r := range opts.Rows {
			row, err := int32Of("a row", r+1) // C counts the rows from 1
			if err != nil {
				return nil, err
			}
			rows = append(rows, int32(row))
		}
	}
	shown, err := int32Of("MaxRowsShown", opts.MaxRowsShown)
	if err != nil {
		return nil, err
	}
	threads, err := int32Of("the number of threads", numThreads)
	if err != nil {
		return nil, err
	}
	var r *C.bart_results
	if err := s.check(call(table, numRows, s.integers(rows), threads, &r)); err != nil {
		return nil, err
	}
	d := new(ConvergenceDiagnostics)
	// the text first: takeResults frees the engine's results
	d.Text, err = s.text(func(buffer *C.char, size *C.size_t) C.bart_status { return text(r, shown, buffer, size) })
	d.Results = takeResults(r)
	// C counts the rows and chains from 1, Go from 0 (NaN, the row of a quantity that is not of a row, stays NaN)
	for _, name := range []string{"row", "rows", "chains_f"} {
		if a := d.Results.Get(name); a != nil {
			for i := range a.Values {
				a.Values[i]--
			}
		}
	}
	return d, err
}

// BartMachineConvergenceDiagnostics returns R's bart_machine_convergence_diagnostics(): the rank-normalised split R-hat, the bulk and tail effective sample
// sizes and the Geweke z-score of each chain (Vehtari et al. 2021; Geweke 1992) of sigma^2 (regression), k (if sampled), the number of leaves of the
// sum of trees and f(x) at rows of the training data (for classification on the probit scale), numbers equal to R's. A loaded model, as in R, has
// the kept draws only. training: the training data, as a model does not keep them; needed only to check f(x) (nil with NumRows 0). opts nil: R's
// defaults.
// R-hat above 1.01 is usual for BART: with 4 chains of the default length, the largest one was typically 1.3 to 1.8
// in regressions on real data and 1.15 in binary classification. No value separates good fits from bad ones. Worry if
// the predictions, or their error out of sample, change from seed to seed; then use more chains or draws.
func (m *Model) BartMachineConvergenceDiagnostics(ctx context.Context, training *Table, opts *ConvergenceOptions) (d *ConvergenceDiagnostics, err error) {
	if opts == nil {
		opts = DefaultConvergenceOptions()
	}
	err = m.use(ctx, func(s *session) error {
		d, err = s.diagnose(training, opts, m.numThreads,
			func(table *C.bart_table, numRows C.int32_t, rows *C.int32_t, threads C.int32_t, out **C.bart_results) C.bart_status {
				return C.bart_convergence_diagnostics(m.model, table, numRows, rows, C.double(opts.RhatThreshold), C.double(opts.GewekeFrac1),
					C.double(opts.GewekeFrac2), C.double(opts.GewekeZThreshold), threads, out)
			},
			func(r *C.bart_results, shown C.int32_t, buffer *C.char, size *C.size_t) C.bart_status {
				return C.bart_convergence_text(r, shown, buffer, size)
			})
		return err
	})
	if err != nil {
		return nil, err
	}
	return d, nil
}

// BartMachineConvergenceDiagnostics is Model.BartMachineConvergenceDiagnostics of the whole model: its f(x) has the linear part and the random intercepts, unlike
// that of the Trees, so training needs their columns too. It is the latent mean of an ordinal model, and on the scale of log(y) for a model of log(y), for
// which the result log_response is 1.
// The sigsq of a heteroskedastic model is a constant, so it has no R-hat (not a number), as
// the printed line says; look at that of f(x).
func (m *ExtendedModel) BartMachineConvergenceDiagnostics(ctx context.Context, training *Table, opts *ConvergenceOptions) (d *ConvergenceDiagnostics, err error) {
	if opts == nil {
		opts = DefaultConvergenceOptions()
	}
	err = m.use(ctx, func(s *session) error {
		d, err = s.diagnose(training, opts, m.numThreads,
			func(table *C.bart_table, numRows C.int32_t, rows *C.int32_t, threads C.int32_t, out **C.bart_results) C.bart_status {
				return C.bart_extended_convergence_diagnostics(m.model, table, numRows, rows, C.double(opts.RhatThreshold), C.double(opts.GewekeFrac1),
					C.double(opts.GewekeFrac2), C.double(opts.GewekeZThreshold), threads, out)
			},
			func(r *C.bart_results, shown C.int32_t, buffer *C.char, size *C.size_t) C.bart_status {
				return C.bart_convergence_text(r, shown, buffer, size)
			})
		return err
	})
	if err != nil {
		return nil, err
	}
	return d, nil
}

// BartMachineConvergenceDiagnostics is Model.BartMachineConvergenceDiagnostics of a multiclass model: of the number of leaves of every forest and the probability of every
// class at rows of the training data. It is an error for a model from a file, which has no record of its chains.
func (m *MulticlassModel) BartMachineConvergenceDiagnostics(ctx context.Context, training *Table, opts *ConvergenceOptions) (d *ConvergenceDiagnostics, err error) {
	if opts == nil {
		opts = DefaultConvergenceOptions()
	}
	err = m.use(ctx, func(s *session) error {
		d, err = s.diagnose(training, opts, m.numThreads,
			func(table *C.bart_table, numRows C.int32_t, rows *C.int32_t, threads C.int32_t, out **C.bart_results) C.bart_status {
				return C.bart_multiclass_convergence_diagnostics(m.model, table, numRows, rows, C.double(opts.RhatThreshold), C.double(opts.GewekeFrac1),
					C.double(opts.GewekeFrac2), C.double(opts.GewekeZThreshold), threads, out)
			},
			func(r *C.bart_results, shown C.int32_t, buffer *C.char, size *C.size_t) C.bart_status {
				return C.bart_multiclass_convergence_text(m.model, r, shown, buffer, size)
			})
		return err
	})
	if err != nil {
		return nil, err
	}
	return d, nil
}

func (m *Model) cells(rows int) (int, error) {
	return rows * m.draws() * int(C.bart_num_trees(m.model)), nil
}

// Leaves returns the leaf that each row of x reaches in every tree of every posterior sample, by its position in the tree from 0 (0 is the root;
// the node of ExtractRawNodeData):
// element (i, g, m) at i + rows * (g + NumSamples * m). Two rows share a leaf where their numbers are equal, as R's
// node_prediction_training_data_indices() tells.
func (m *Model) Leaves(ctx context.Context, x *Table) ([]int32, error) {
	var out []int32
	err := m.use(ctx, func(s *session) error {
		table, err := s.table(x)
		if err != nil {
			return err
		}
		n, err := m.cells(x.numRows)
		if err != nil {
			return err
		}
		out = make([]int32, n)
		return s.check(C.bart_leaves(m.model, table, s.integers(out)))
	})
	if err != nil {
		return nil, err
	}
	return out, nil
}

// NodePredictionTrainingDataIndices returns R's node_prediction_training_data_indices(): whether row s of newData (nil: the training data) and training row i reach the
// same leaf of tree t of sample g, element (s, g, t, i) at s + nStar * (g + NumSamples * (t + NumTrees * i)). Leaves tells the same in far less
// memory. training: the data the model was fitted to, which it does not keep.
func (m *Model) NodePredictionTrainingDataIndices(ctx context.Context, training, newData *Table) ([]bool, error) {
	var out []bool
	err := m.use(ctx, func(s *session) error {
		t, err := s.table(training)
		if err != nil {
			return err
		}
		newTable, err := s.optionalTable(newData)
		if err != nil {
			return err
		}
		nStar := training.numRows
		if newData != nil {
			nStar = newData.numRows
		}
		n, err := m.cells(nStar)
		if err != nil {
			return err
		}
		if n != 0 && (n*training.numRows)/n != training.numRows {
			return invalid("the result is too large")
		}
		raw := make([]uint8, n*training.numRows)
		var first *C.uint8_t
		if len(raw) > 0 {
			s.pins.Pin(&raw[0])
			first = (*C.uint8_t)(unsafe.Pointer(&raw[0]))
		}
		if err := s.check(C.bart_same_leaf(m.model, t, newTable, first)); err != nil {
			return err
		}
		out = make([]bool, len(raw))
		for i, v := range raw {
			out[i] = v != 0
		}
		return nil
	})
	if err != nil {
		return nil, err
	}
	return out, nil
}

// GetProjectionWeights returns R's get_projection_weights(): a row per row of newData (nil: the training data) and a column per training row, the average over
// the samples of the sum over the trees of 1 / (NumTrees * the training rows in the leaf) for the training rows in the leaf of the row. training: the data the
// model was fitted to. y: nil, or the response of the training data for R's regression_kludge = TRUE (regression only), which multiplies the weights by the
// slope of the least-squares line of the predictions at newData on the averages of y with these weights.
func (m *Model) GetProjectionWeights(ctx context.Context, training *Table, y []float64, newData *Table) (*Matrix[float64], error) {
	return m.weights(ctx, training, newData, func(s *session, t, newTable *C.bart_table, threads C.int32_t, out *C.double) (C.bart_status, error) {
		if y == nil {
			return C.bart_projection_weights(m.model, t, newTable, threads, out), nil
		}
		if err := sameRows("y", len(y), training); err != nil {
			return 0, err
		}
		return C.bart_scaled_projection_weights(m.model, t, s.numbers(y), newTable, threads, out), nil
	})
}

func (m *Model) weights(ctx context.Context, training, newData *Table,
	fill func(s *session, t, newTable *C.bart_table, threads C.int32_t, out *C.double) (C.bart_status, error)) (*Matrix[float64], error) {
	var out *Matrix[float64]
	err := m.use(ctx, func(s *session) error {
		t, err := s.table(training)
		if err != nil {
			return err
		}
		newTable, err := s.optionalTable(newData)
		if err != nil {
			return err
		}
		nStar := training.numRows
		if newData != nil {
			nStar = newData.numRows
		}
		threads, err := int32Of("the number of threads", m.numThreads)
		if err != nil {
			return err
		}
		out = newMatrix[float64](nStar, training.numRows)
		status, err := fill(s, t, newTable, threads, s.numbers(out.Data))
		if err != nil {
			return err
		}
		return s.check(status)
	})
	if err != nil {
		return nil, err
	}
	return out, nil
}

// ExtractRawNodeData returns R's extract_raw_node_data(model, g + 1) as a table: a row per node of every tree of posterior sample g (from 0, as Go
// counts; R's g from 1), the trees in their order, each root first and the two daughters of a node next to each other. Its columns, of one number per row (NaN: none):
// tree (from 0), node (the position in the tree, 0 for the root), depth (0 at the root: a count, not an index), is_leaf, left (the position of the
// left daughter; the right one is next; NaN for a leaf), split_feature (from 0, as
// FeatureNames), split_value, missing_right, leaf_value (on the scale of the trees), num_records (the training rows in the node), y_avg (with the
// option KeepLeafYAvg), posterior_mean and posterior_variance of a leaf value. training: the data the model was fitted to, for the numbers of
// records and the posterior moments; nil leaves them NaN.
func (m *Model) ExtractRawNodeData(training *Table, g int) (Results, error) {
	var out Results
	err := m.use(context.Background(), func(s *session) error {
		t, err := s.optionalTable(training)
		if err != nil {
			return err
		}
		g, err := int32Of("g", g)
		if err != nil {
			return err
		}
		out, err = s.results(func(r **C.bart_results) C.bart_status { return C.bart_node_table(m.model, t, g, r) })
		return err
	})
	return out, err
}

// DummifyData returns the model matrix that the trees of a model of x would split on, as R's dummify_data() with opts nil: the names of its
// columns and a column for each, the numeric columns, an indicator per level of each factor and, with UseMissingData and MissingIndicators in
// opts, those of missing values. NaN where a value is missing.
func DummifyData(x *Table, opts *Options) (names []string, matrix *Matrix[float64], err error) {
	given := opts != nil
	if !given {
		opts = DefaultOptions()
	}
	err = run(context.Background(), func(s *session) error {
		var p data
		var err error
		if p.table, err = s.table(x); err != nil {
			return err
		}
		if p.options, err = s.options(opts, x, false); err != nil {
			return err
		}
		if names, err = s.namesOfFeatures(&p); err != nil {
			return err
		}
		matrix = newMatrix[float64](x.numRows, len(names))
		o := p.options
		if !given {
			o = nil
		}
		return s.check(C.bart_model_matrix(p.table, o, s.numbers(matrix.Data)))
	})
	if err != nil {
		return nil, nil, err
	}
	return names, matrix, nil
}

// OLSResiduals returns the residuals of the least-squares regression of y on DummifyData of x, which R's linearity_test(X = x, y = y) models;
// NaN for the rows with missing values, which the regression leaves out.
func OLSResiduals(x *Table, y []float64) ([]float64, error) {
	var out []float64
	err := run(context.Background(), func(s *session) error {
		table, err := s.table(x)
		if err != nil {
			return err
		}
		if len(y) != x.numRows {
			return invalid("y has %d rows and the data have %d", len(y), x.numRows)
		}
		out = make([]float64, len(y))
		return s.check(C.bart_ols_residuals(table, s.numbers(y), s.numbers(out)))
	})
	if err != nil {
		return nil, err
	}
	return out, nil
}

// PermutationStopAfter returns the number of permuted models at least as good as the model after which a permutation test with R's stop_alpha
// stops, as its p-value is above stopAlpha whatever the others do: max(1, floor(stopAlpha (numPermutations + 1))); 0 (never) for NaN. stopAlpha
// must be between 0 and 1.
func PermutationStopAfter(stopAlpha float64, numPermutations int) (int, error) {
	var out C.int32_t
	err := run(context.Background(), func(s *session) error {
		n, err := int32Of("numPermutations", numPermutations)
		if err != nil {
			return err
		}
		return s.check(C.bart_permutation_stop_after(C.double(stopAlpha), n, &out))
	})
	return int(out), err
}

// LinearityTest is R's linearity_test(X = x, y = y): a model of the residuals of the least-squares regression of y on x (OLSResiduals), whose fit
// is compared with that of numPermutations models of null draws; it is better than theirs if y is not linear in the data. y is the response, not
// the residuals; no value of x may be missing. stopAlpha: as of CovImportanceTest, 0 for no stop.
//
// The null draws are sign flips, not permutations: each residual keeps its record and its size, divided by sqrt(1 - h_i) (h_i its leverage), and
// gets a random sign, and the residuals of the same regression are taken again. If the noise is independent and symmetric about 0, a random sign
// does not change its distribution whatever its variance, so the test keeps its level under heteroskedastic noise, which permuting did not (the
// wild bootstrap: Wu 1986, Liu 1988, Mammen 1993; a sign-flip test: Hemerik, Goeman & Finos 2020; leverage scaling: Davidson & Flachaire 2008;
// re-projection: Freedman & Lane 1983). It is exact for the noise and approximately so for the residuals, the more so the smaller the leverages;
// strongly skewed noise can still look like non-linearity. In simulations (100 data sets, 19 draws) linear data were rejected at 5% in 5%
// (n = 100) and 3% (n = 500) of data sets, heteroskedastic linear data in 7% and 8%.
func LinearityTest(ctx context.Context, x *Table, y []float64, opts *Options, numPermutations int, stopAlpha float64) (*PermutationTest, error) {
	if opts == nil {
		opts = DefaultOptions()
	}
	if numPermutations < 1 {
		return nil, invalid("there must be at least one permutation")
	}
	if len(y) != x.numRows {
		return nil, invalid("y has %d rows and the data have %d", len(y), x.numRows)
	}
	stopAfter, err := stopAfterOf(stopAlpha, numPermutations)
	if err != nil {
		return nil, err
	}
	test := new(PermutationTest)
	err = problem(ctx, x, Values(y), opts, func(s *session, p *data) error {
		permutations, err := int32Of("numPermutations", numPermutations)
		if err != nil {
			return err
		}
		stop, err := int32Of("stopAfter", stopAfter)
		if err != nil {
			return err
		}
		test.PermutedFits = make([]float64, numPermutations)
		result := make([]float64, 2)
		var done C.int32_t
		err = s.withProgress(opts.Progress, func(progress C.bart_progress, user unsafe.Pointer) C.bart_status {
			return C.bart_linearity_test(p.table, p.y, p.options, permutations, stop, p.numThreads, progress, user, s.numbers(result[:1]),
				s.numbers(test.PermutedFits), &done, s.numbers(result[1:]))
		})
		test.Fit, test.PValue = result[0], result[1]
		test.PermutedFits = test.PermutedFits[:max(0, int(done))]
		return err
	})
	if err != nil {
		return nil, err
	}
	return test, nil
}

// stopAfterOf is PermutationStopAfter with 0, R's NULL, for no stop.
func stopAfterOf(stopAlpha float64, numPermutations int) (int, error) {
	if stopAlpha == 0 {
		return 0, nil
	}
	return PermutationStopAfter(stopAlpha, numPermutations)
}

// CovImportanceTest is R's cov_importance_test(): it tests whether the covariates, columns of x, help to explain the response: their rows are permuted
// together, and the model fitted again, numPermutations times. With no covariates, the test is of all of them, by permuting the response.
//
// stopAlpha is R's stop_alpha, or 0 for no early stop: the test stops as soon as its p-value must be above stopAlpha (the sequential p-value of Besag and
// Clifford 1991), so PermutedFits holds the permutations done and the p-value is (b + 1) / (permutations done + 1).
// This is the test for whether a column matters given the others; a factor is permuted as a whole. The p-value does
// not say how much it matters: for that, compare the error out of sample (KFoldCv) with and without the column.
func CovImportanceTest(ctx context.Context, x *Table, y Response, opts *Options, covariates []string, numPermutations int, stopAlpha float64) (*PermutationTest, error) {
	if opts == nil {
		opts = DefaultOptions()
	}
	if numPermutations < 1 {
		return nil, invalid("there must be at least one permutation")
	}
	stopAfter, err := stopAfterOf(stopAlpha, numPermutations)
	if err != nil {
		return nil, err
	}
	test := new(PermutationTest)
	err = problem(ctx, x, y, opts, func(s *session, p *data) error {
		positions, err := x.positions(covariates)
		if err != nil {
			return err
		}
		permutations, err := int32Of("numPermutations", numPermutations)
		if err != nil {
			return err
		}
		stop, err := int32Of("stopAfter", stopAfter)
		if err != nil {
			return err
		}
		test.PermutedFits = make([]float64, numPermutations)
		result := make([]float64, 2)
		var done C.int32_t
		err = s.withProgress(opts.Progress, func(progress C.bart_progress, user unsafe.Pointer) C.bart_status {
			return C.bart_permutation_test_ex(p.table, p.y, p.options, s.integers(positions), C.int32_t(len(positions)), permutations, stop,
				p.numThreads, progress, user, s.numbers(result[:1]), s.numbers(test.PermutedFits), &done, s.numbers(result[1:]))
		})
		test.Fit, test.PValue = result[0], result[1]
		test.PermutedFits = test.PermutedFits[:max(0, int(done))]
		return err
	})
	if err != nil {
		return nil, err
	}
	return test, nil
}
