package bartmachine

// What is done with many models of an ordinal response, and the partial dependence of one (bartMachine 2.3.0): R's k_fold_cv(), bartMachineCV(),
// cov_importance_test(), investigate_var_importance(), interaction_investigator(), var_selection_by_permute(), var_selection_by_permute_cv() and pd_plot() of an
// ordered factor of three or more levels

// #include "bridge.h"
import "C"

import (
	"bytes"
	"context"
	"math"
	"slices"
	"unsafe"
)

// ordinalData are the arguments that all functions of the engine for an ordinal response share.
type ordinalData struct {
	table                 *C.bart_table
	codes                 *C.int32_t
	names                 **C.char
	options               *C.bart_options
	extended              *C.bart_extended_options
	numLevels, numThreads C.int32_t
}

func ordinalProblem(ctx context.Context, x *Table, labels, levels []string, opts *Options, e *ExtendedOptions, f func(s *session, p *ordinalData) error) error {
	if err := sameRows("the response", len(labels), x); err != nil {
		return err
	}
	codes := make([]int32, len(labels))
	for i, label := range labels {
		k := slices.Index(levels, label)
		if k < 0 {
			return invalid("%q is not one of the levels", label)
		}
		codes[i] = int32(k)
	}
	return run(ctx, func(s *session) error {
		p := &ordinalData{codes: s.integers(codes), names: s.names(levels), numLevels: C.int32_t(len(levels))}
		var err error
		if p.table, err = s.table(x); err != nil {
			return err
		}
		if p.options, err = s.options(opts, x, false); err != nil {
			return err
		}
		if p.extended, err = s.extendedOptions(e, nil, x.numRows); err != nil {
			return err
		}
		if p.numThreads, err = int32Of("NumThreads", opts.NumThreads); err != nil {
			return err
		}
		return f(s, p)
	})
}

// featuresOf returns what the trees split on: linear covariates and the random intercepts are no features.
func (s *session) featuresOf(p *ordinalData) ([]string, error) {
	names, err := s.bytes(func(buffer *C.uchar, size *C.size_t) C.bart_status {
		return C.bart_ordinal_feature_names_of(p.table, p.options, p.extended, (*C.char)(unsafe.Pointer(buffer)), size)
	})
	var out []string
	for _, name := range bytes.Split(names, []byte{0}) { // a zero byte follows each
		if len(name) > 0 {
			out = append(out, string(name))
		}
	}
	return out, err
}

// ---- k_fold_cv() and bartMachineCV()

// An OrdinalCrossValidation is the result of KFoldCvOrdinal. Its errors have a value per point of the grid.
type OrdinalCrossValidation struct {
	// Points are those of the grid.
	Points []GridPoint
	// Levels are those of the response, from the lowest.
	Levels []string
	// Probabilities are, by point, the probability of every level (columns) for every row by a model that has not seen it (R's phat).
	Probabilities []*Matrix[float64]
	// Predicted is the number of the most probable level, from 0: a row per row of the data and a column per point.
	Predicted *Matrix[int32]
	// Folds has the fold of every row, from 0.
	Folds []int32
	// ConfusionMatrices are, by point, the confusion matrix as R prints it: the actual levels in rows, the predicted in columns, and the shares of errors in the
	// last row and column.
	ConfusionMatrices []*Matrix[float64]
	// MisclassificationError is the share of rows whose level is predicted wrongly, rounded to 3 decimals as R does, RankedProbabilityScore the sum over the
	// cutpoints of the Brier scores of P(y <= level), BrierScore the multiclass one, LogLoss the mean negative log likelihood, and OOSError the one of them that
	// the loss function names, which Best compares.
	MisclassificationError, RankedProbabilityScore, BrierScore, LogLoss, OOSError []float64
	// Best is the point with the smallest error, the first of ties; -1 if no error is a number.
	Best int
}

// KFoldCvOrdinal is R's k_fold_cv() of an ordinal response, at every point of a grid, whose Nu and Q must not be set. An empty grid is the model of opts only. labels, levels
// and e are those of BartMachineOrdinal. lossFunction decides the best point: with DefaultLoss, the ranked probability score.
func KFoldCvOrdinal(ctx context.Context, x *Table, labels, levels []string, opts *Options, e *ExtendedOptions, grid []GridPoint, folds Folds,
	lossFunction Loss) (*OrdinalCrossValidation, error) {
	if opts == nil {
		opts = DefaultOptions()
	}
	if len(grid) == 0 {
		grid = []GridPoint{{}}
	}
	n := len(grid)
	k, alpha, numTrees := make([]float64, n), make([]float64, n), make([]int32, n)
	for i, g := range grid {
		if g.Nu != 0 || g.Q != 0 {
			return nil, invalid("a grid for an ordinal response cannot have Nu and Q")
		}
		k[i], alpha[i] = g.K, g.Alpha
		if k[i] == 0 {
			k[i] = opts.K
		}
		if alpha[i] == 0 {
			alpha[i] = opts.Alpha
		}
		trees := g.NumTrees
		if trees == 0 {
			trees = opts.NumTrees
		}
		t, err := int32Of("NumTrees", trees)
		if err != nil {
			return nil, err
		}
		numTrees[i] = int32(t)
	}
	var r Results
	err := ordinalProblem(ctx, x, labels, levels, opts, e, func(s *session, p *ordinalData) error {
		fold, numFolds, err := folds.raw(x.numRows)
		if err != nil {
			return err
		}
		c := &C.bart_grid{num_points: C.int32_t(n), k: s.numbers(k), alpha: s.numbers(alpha), num_trees: s.integers(numTrees)}
		r, err = s.resultsWithProgress(opts.Progress, func(progress C.bart_progress, user unsafe.Pointer, out **C.bart_results) C.bart_status {
			return C.bart_ordinal_k_fold_cv(p.table, p.codes, p.names, p.numLevels, p.options, p.extended, c, s.integers(fold), numFolds,
				lossFunction.or(RankedProbabilityLoss), p.numThreads, progress, user, out)
		})
		return err
	})
	if err != nil {
		return nil, err
	}
	split := func(name string, rows, columns int) (out []*Matrix[float64]) {
		for values := range slices.Chunk(r.Values(name), rows*columns) {
			out = append(out, NamedArray{Dims: []int{rows, columns}, Values: values}.Matrix())
		}
		return out
	}
	of, size := r.Values, len(levels)+1
	out := &OrdinalCrossValidation{Points: grid, Levels: levels, Probabilities: split("phat", len(labels), len(levels)), Predicted: newMatrix[int32](len(labels), n),
		Folds: foldsFrom0(of("folds")), ConfusionMatrices: split("confusion_matrix", size, size), MisclassificationError: of("misclassification_error"),
		RankedProbabilityScore: of("ranked_probability_score"), BrierScore: of("brier_score"), LogLoss: of("log_loss"), OOSError: of("oos_error"), Best: -1}
	for i, level := range of("y_hat") {
		out.Predicted.Data[i] = int32(level)
	}
	if best := of("best")[0]; !math.IsNaN(best) {
		out.Best = int(best)
	}
	return out, nil
}

// An OrdinalCVFit is the result of BartMachineOrdinalCV.
type OrdinalCVFit struct {
	Model *ExtendedModel
	CVResults
}

// BartMachineOrdinalCV is BartMachineCV for an ordinal response: a grid or a Search of NumTreesCVs, KCVs, AlphaCVs and NumCutsCVs, by the ranked probability score
// unless cv.LossFunction says otherwise. There are no NuQCVs, and with CloglogLink, whose prior has no K, KCVs has at most one value.
func BartMachineOrdinalCV(ctx context.Context, x *Table, labels, levels []string, opts *Options, e *ExtendedOptions, cv *CVOptions) (*OrdinalCVFit, error) {
	if opts == nil {
		opts = DefaultOptions()
	}
	if cv == nil {
		cv = DefaultCVOptions()
	}
	var out *OrdinalCVFit
	err := ordinalProblem(ctx, x, labels, levels, opts, e, func(s *session, p *ordinalData) error {
		c, err := s.cvOptions(cv, x.numRows)
		if err != nil {
			return err
		}
		c.loss = cv.LossFunction.or(RankedProbabilityLoss)
		var model *C.bart_extended
		stats, err := s.fitCV(opts, func(stats *C.bart_results, buffer *C.char, size *C.size_t) C.bart_status {
			return C.bart_ordinal_cv_messages(p.options, p.extended, c, stats, buffer, size)
		}, func(progress C.bart_progress, user unsafe.Pointer, stats **C.bart_results) C.bart_status {
			return C.bart_fit_ordinal_cv(p.table, p.codes, p.names, p.numLevels, p.options, p.extended, c, p.numThreads, progress, user, &model, stats)
		}, func(stats Results) func(buffer *C.char, size *C.size_t) C.bart_status {
			o := *p.options
			o.num_trees, o.num_cuts = C.int32_t(stats.Values("num_trees")[0]), 0
			if cuts := stats.Values("num_cuts")[0]; !math.IsNaN(cuts) { // NaN: the values of the data
				o.num_cuts = C.int32_t(cuts)
			}
			return func(buffer *C.char, size *C.size_t) C.bart_status {
				return C.bart_extended_fit_messages(p.table, &o, p.extended, 1, nil, 0, buffer, size)
			}
		})
		if model != nil {
			m := newExtendedModel(model, opts.NumThreads, opts.Verbose)
			if err == nil {
				if m, err = s.illustratedExtended(opts, m); err != nil {
					return err
				}
			}
			out = &OrdinalCVFit{Model: m, CVResults: cvResults(stats)}
		}
		return err
	})
	return out, err
}

// ---- cov_importance_test()

// CovImportanceTestOrdinal is CovImportanceTest for an ordinal response: the fits are in-sample ranked probability scores, small for a good fit. The covariates can also
// be linear covariates and the column of the random intercepts.
func CovImportanceTestOrdinal(ctx context.Context, x *Table, labels, levels []string, opts *Options, e *ExtendedOptions, covariates []string, numPermutations int,
	stopAlpha float64) (*PermutationTest, error) {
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
	err = ordinalProblem(ctx, x, labels, levels, opts, e, func(s *session, p *ordinalData) error {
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
			return C.bart_ordinal_permutation_test(p.table, p.codes, p.names, p.numLevels, p.options, p.extended, s.integers(positions), C.int32_t(len(positions)),
				permutations, stop, p.numThreads, progress, user, s.numbers(result[:1]), s.numbers(test.PermutedFits), &done, s.numbers(result[1:]))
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

// ---- Importance and selection, of the features that the trees split on

// InvestigateVarImportanceOrdinal is InvestigateVarImportance for an ordinal response. Linear covariates and random intercepts are no features.
func InvestigateVarImportanceOrdinal(ctx context.Context, x *Table, labels, levels []string, opts *Options, e *ExtendedOptions, numReplicates, numTrees int,
	countType CountType) (*ReplicateInclusion, error) {
	trees, err := countType.flag()
	if err != nil {
		return nil, err
	}
	out := new(ReplicateInclusion)
	r, err := replicateOrdinal(ctx, x, labels, levels, opts, e, numReplicates, numTrees, &out.Features,
		func(p *ordinalData, models C.int32_t, progress C.bart_progress, user unsafe.Pointer, out **C.bart_results) C.bart_status {
			return C.bart_ordinal_replicate_inclusion(p.table, p.codes, p.names, p.numLevels, p.options, p.extended, models, trees, p.numThreads, progress, user, out)
		})
	if err != nil {
		return nil, err
	}
	out.Shares = r.Get("inclusion").Matrix()
	return out, nil
}

// InteractionInvestigatorOrdinal is InteractionInvestigator for an ordinal response.
func InteractionInvestigatorOrdinal(ctx context.Context, x *Table, labels, levels []string, opts *Options, e *ExtendedOptions, numReplicates, numTrees int) (*ReplicateInteractions, error) {
	out := &ReplicateInteractions{NumReplicates: numReplicates}
	r, err := replicateOrdinal(ctx, x, labels, levels, opts, e, numReplicates, numTrees, &out.Features,
		func(p *ordinalData, models C.int32_t, progress C.bart_progress, user unsafe.Pointer, out **C.bart_results) C.bart_status {
			return C.bart_ordinal_replicate_interactions(p.table, p.codes, p.names, p.numLevels, p.options, p.extended, models, p.numThreads, progress, user, out)
		})
	if err != nil {
		return nil, err
	}
	out.Mean, out.SD = r.Get("mean").Matrix(), r.Get("sd").Matrix()
	return out, nil
}

func replicateOrdinal(ctx context.Context, x *Table, labels, levels []string, opts *Options, e *ExtendedOptions, numReplicates, numTrees int, features *[]string,
	call func(p *ordinalData, models C.int32_t, progress C.bart_progress, user unsafe.Pointer, out **C.bart_results) C.bart_status) (r Results, err error) {
	if opts == nil {
		opts = DefaultOptions()
	}
	if numReplicates < 1 {
		return nil, invalid("there must be at least one model")
	}
	opts = withTrees(opts, numTrees)
	err = ordinalProblem(ctx, x, labels, levels, opts, e, func(s *session, p *ordinalData) error {
		models, err := int32Of("numReplicates", numReplicates)
		if err != nil {
			return err
		}
		if *features, err = s.featuresOf(p); err != nil {
			return err
		}
		r, err = s.resultsWithProgress(opts.Progress, func(progress C.bart_progress, user unsafe.Pointer, out **C.bart_results) C.bart_status {
			return call(p, models, progress, user, out)
		})
		return err
	})
	return r, err
}

// VarSelectionByPermuteOrdinal is VarSelectionByPermute for an ordinal response. The selection is among the features of the trees: linear covariates and random intercepts are
// in every model. As in R the models have one chain per thread, so the result depends on opts.NumThreads.
func VarSelectionByPermuteOrdinal(ctx context.Context, x *Table, labels, levels []string, opts *Options, e *ExtendedOptions, selection Selection) (*SelectedVariables, error) {
	if opts == nil {
		opts = DefaultOptions()
	}
	out := new(SelectedVariables)
	err := ordinalProblem(ctx, x, labels, levels, opts, e, func(s *session, p *ordinalData) error {
		sizes, err := s.selectionSizes(opts, selection.Alpha, selection.NumReplicates, selection.NumPermutations, selection.NumTrees)
		if err != nil {
			return err
		}
		if out.Features, err = s.featuresOf(p); err != nil {
			return err
		}
		r, err := s.resultsWithProgress(opts.Progress, func(progress C.bart_progress, user unsafe.Pointer, out **C.bart_results) C.bart_status {
			return C.bart_ordinal_select_variables(p.table, p.codes, p.names, p.numLevels, p.options, p.extended, sizes[0], sizes[1], sizes[2],
				C.double(selection.Alpha), p.numThreads, progress, user, out)
		})
		if err != nil {
			return err
		}
		out.Inclusion, out.LocalCutoffs, out.GlobalSECutoffs = r.Values("inclusion"), r.Values("local_cutoffs"), r.Values("global_se_cutoffs")
		out.GlobalMaxCutoff = r.Values("global_max_cutoff")[0]
		out.chosen = newMatrix[int32](len(out.Features), 3)
		for i, c := range r.Values("chosen") {
			out.chosen.Data[i] = int32(c)
		}
		for rule, names := range []*[]string{&out.Local, &out.GlobalMax, &out.GlobalSE} {
			for j, c := range out.chosen.Col(rule) {
				if c != 0 {
					*names = append(*names, out.Features[j])
				}
			}
		}
		return nil
	})
	if err != nil {
		return nil, err
	}
	return out, nil
}

// selectionSizes are numbers of a Selection or SelectionCV, the second that of the permutations, of which it warns.
func (s *session) selectionSizes(opts *Options, alpha float64, numbers ...int) ([]C.int32_t, error) {
	sizes := make([]C.int32_t, len(numbers))
	for i, number := range numbers {
		var err error
		if sizes[i], err = int32Of("a number of the selection", number); err != nil {
			return nil, err
		}
	}
	if opts.Verbose {
		return sizes, s.warn(permutationsWarning(sizes[1], alpha))
	}
	return sizes, nil
}

// VarSelectionByPermuteCvOrdinal is VarSelectionByPermuteCv for an ordinal response: the rules are compared by the ranked probability score, summed over the rows of a
// fold (ErrorByMethod). selection.ProbRuleClass is not used.
func VarSelectionByPermuteCvOrdinal(ctx context.Context, x *Table, labels, levels []string, opts *Options, e *ExtendedOptions, selection SelectionCV) (*SelectedVariablesCV, error) {
	if opts == nil {
		opts = DefaultOptions()
	}
	out := new(SelectedVariablesCV)
	err := ordinalProblem(ctx, x, labels, levels, opts, e, func(s *session, p *ordinalData) error {
		fold, numFolds, err := selection.Folds.raw(x.numRows)
		if err != nil {
			return err
		}
		sizes, err := s.selectionSizes(opts, selection.Alpha, selection.NumReplicates, selection.NumPermutations, selection.NumTrees, selection.NumTreesFinal)
		if err != nil {
			return err
		}
		if out.Features, err = s.featuresOf(p); err != nil {
			return err
		}
		r, err := s.resultsWithProgress(opts.Progress, func(progress C.bart_progress, user unsafe.Pointer, out **C.bart_results) C.bart_status {
			return C.bart_ordinal_select_variables_cv(p.table, p.codes, p.names, p.numLevels, p.options, p.extended, s.integers(fold), numFolds, sizes[0], sizes[1],
				sizes[2], C.double(selection.Alpha), sizes[3], p.numThreads, progress, user, out)
		})
		if err != nil {
			return err
		}
		out.take(r)
		return nil
	})
	if err != nil {
		return nil, err
	}
	return out, nil
}

// ---- pd_plot()

// An OrdinalPartialDependence is what ExtendedModel.PdPlot returns.
type OrdinalPartialDependence struct {
	// Values are those that the feature was set to.
	Values []float64
	// Averages has the average probabilities over the rows: dimensions values x draws x levels, the value fastest.
	Averages NamedArray
	// Latent has the average latent mean, whose larger values mean higher levels: a row per value and a column per draw.
	Latent *Matrix[float64]
	// Figure is R's plot of the probabilities, a panel per level, or nil if it was not asked for.
	Figure *Figure
}

// PdPlot is R's pd_plot() of an ordinal model: the averages over the rows of x of the probability of every level and of the latent mean when j has each of values. j is a
// feature of Trees or one of the LinearCovariates. plot also draws the probabilities, with credible intervals of the probability confLevel, as R does.
func (m *ExtendedModel) PdPlot(ctx context.Context, x *Table, j string, values []float64, confLevel float64, plot bool) (*OrdinalPartialDependence, error) {
	if kind := m.Kind(); kind != KindOrdinal && kind != 0 { // 0: the model is closed, which Trees says
		return nil, invalid("PdPlot is for ordinal models here: R has none for the others with additions to the sampler")
	}
	trees, err := m.Trees()
	if err != nil {
		return nil, err
	}
	names := append(trees.FeatureNames(), m.LinearCovariates()...)
	if err := trees.Close(); err != nil {
		return nil, err
	}
	feature := slices.Index(names, j)
	if feature < 0 {
		return nil, invalid("the model has no feature %q", j)
	}
	numValues, err := int32Of("the number of values", len(values))
	if err != nil {
		return nil, err
	}
	r, err := m.results(ctx, x, func(s *session, table *C.bart_table, threads C.int32_t, out **C.bart_results) C.bart_status {
		return C.bart_ordinal_partial_dependence(m.model, table, C.int32_t(feature), s.numbers(values), numValues, threads, out)
	})
	if err != nil {
		return nil, err
	}
	levels := m.Classes()
	pd := &OrdinalPartialDependence{Values: values, Latent: r.Get("latent").Matrix(),
		Averages: NamedArray{Name: "partial_dependence", Dims: []int{len(values), m.NumSamples(), len(levels)}, Values: r.Values("averages")}}
	if plot {
		if pd.Figure, err = plotMulticlassPartialDependence(values, pd.Averages, levels, confLevel, j); err != nil {
			return nil, err
		}
	}
	return pd, nil
}
