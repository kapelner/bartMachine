package bartmachine

// #include "bridge.h"
import "C"

import (
	"bytes"
	"context"
	"math"
	"unsafe"
)

// data are the arguments that functions which build models share, in their form for C.
type data struct {
	table      *C.bart_table
	y          *C.double
	options    *C.bart_options
	numThreads C.int32_t
}

func problem(ctx context.Context, x *Table, y Response, opts *Options, f func(s *session, p *data) error) error {
	if y.err != nil {
		return y.err
	}
	return run(ctx, func(s *session) error {
		var p data
		var err error
		if p.table, err = s.table(x); err != nil {
			return err
		}
		if len(y.y) != x.numRows {
			return invalid("the response has %d rows and the data have %d", len(y.y), x.numRows)
		}
		p.y = s.numbers(y.y)
		if p.options, err = s.options(opts, x, y.classification); err != nil {
			return err
		}
		if p.numThreads, err = int32Of("NumThreads", opts.NumThreads); err != nil {
			return err
		}
		return f(s, &p)
	})
}

// A GridPoint is a model to try in a cross-validation. Fields that are 0 have the value in the Options.
type GridPoint struct {
	K, Q, Nu, Alpha float64
	NumTrees        int
}

// Folds says which rows are left out together in a cross-validation.
type Folds struct {
	// Num folds of random rows, the same for the same seed
	Num int
	// Of is the fold of every row, 0, 1, ..., from 0 as Go indexes, instead of random ones
	Of []int32
}

// CrossValidate returns out-of-fold predictions: a row per row of x and a column per point of the grid. An empty grid is the model of opts only.
func CrossValidate(ctx context.Context, x *Table, y Response, opts *Options, grid []GridPoint, folds Folds) (*Matrix[float64], error) {
	if opts == nil {
		opts = DefaultOptions()
	}
	if len(grid) == 0 {
		grid = []GridPoint{{}}
	}
	if folds.Of != nil && len(folds.Of) != x.numRows {
		return nil, invalid("there must be one fold per row")
	}
	var fold []int32 // C numbers the folds from 1
	if folds.Of != nil {
		fold = make([]int32, len(folds.Of))
		for i, f := range folds.Of {
			if f < 0 || f == math.MaxInt32 {
				return nil, invalid("a fold must be from 0 to the number of folds - 1")
			}
			fold[i] = f + 1
			folds.Num = max(folds.Num, int(fold[i]))
		}
	}
	var out *Matrix[float64]
	err := problem(ctx, x, y, opts, func(s *session, p *data) error {
		numFolds, err := int32Of("the number of folds", folds.Num)
		if err != nil {
			return err
		}
		or := func(value, otherwise float64) float64 {
			if value == 0 {
				return otherwise
			}
			return value
		}
		n := len(grid)
		k, q, nu, alpha, numTrees := make([]float64, n), make([]float64, n), make([]float64, n), make([]float64, n), make([]int32, n)
		for i, g := range grid {
			k[i], q[i], nu[i], alpha[i] = or(g.K, opts.K), or(g.Q, opts.Q), or(g.Nu, opts.Nu), or(g.Alpha, opts.Alpha)
			trees := g.NumTrees
			if trees == 0 {
				trees = opts.NumTrees
			}
			t, err := int32Of("NumTrees", trees)
			if err != nil {
				return err
			}
			numTrees[i] = int32(t)
		}
		c := &C.bart_grid{num_points: C.int32_t(n), k: s.numbers(k), q: s.numbers(q), nu: s.numbers(nu), alpha: s.numbers(alpha), num_trees: s.integers(numTrees)}
		out = newMatrix[float64](x.numRows, n)
		return s.withProgress(opts.Progress, func(progress C.bart_progress, user unsafe.Pointer) C.bart_status {
			return C.bart_cross_validate(p.table, p.y, p.options, c, s.integers(fold), numFolds, p.numThreads, progress, user, s.numbers(out.Data))
		})
	})
	if err != nil {
		return nil, err
	}
	return out, nil
}

// A PermutationTest is the result of PermuteColumns.
type PermutationTest struct {
	// Fit of the model to its training data: the pseudo R^2, or the share of rows misclassified at the probability 1/2
	Fit float64
	// PermutedFits are those of the models of permuted data.
	PermutedFits []float64
	// PValue is (b + 1) / (number of permutations + 1), where b permuted models fit at least as well.
	PValue float64
}

// PermuteColumns tests whether columns of x help to explain the response: their rows are permuted together, and the model fitted again, numPermutations
// times. With no columns, the test is of all of them, by permuting the response.
func PermuteColumns(ctx context.Context, x *Table, y Response, opts *Options, columns []string, numPermutations int) (*PermutationTest, error) {
	if opts == nil {
		opts = DefaultOptions()
	}
	if numPermutations < 1 {
		return nil, invalid("there must be at least one permutation")
	}
	test := new(PermutationTest)
	err := problem(ctx, x, y, opts, func(s *session, p *data) error {
		positions, err := x.positions(columns)
		if err != nil {
			return err
		}
		permutations, err := int32Of("numPermutations", numPermutations)
		if err != nil {
			return err
		}
		test.PermutedFits = make([]float64, numPermutations)
		result := make([]float64, 2)
		err = s.withProgress(opts.Progress, func(progress C.bart_progress, user unsafe.Pointer) C.bart_status {
			return C.bart_permutation_test(p.table, p.y, p.options, s.integers(positions), C.int32_t(len(positions)), permutations, p.numThreads,
				progress, user, s.numbers(result[:1]), s.numbers(test.PermutedFits), s.numbers(result[1:]))
		})
		test.Fit, test.PValue = result[0], result[1]
		return err
	})
	if err != nil {
		return nil, err
	}
	return test, nil
}

// Selection says how SelectVariables works. Start from DefaultSelection.
type Selection struct {
	// NumReplicates models of the data give the average shares of the splits.
	NumReplicates int
	// NumPermutations models of permuted responses give their null distribution. Nothing can be chosen if 1 / (NumPermutations + 1) > Alpha.
	NumPermutations int
	// NumTrees of these models; few trees make the features compete.
	NumTrees int
	// Alpha is the level of the test.
	Alpha float64
}

// DefaultSelection returns the defaults of R's var_selection_by_permute().
func DefaultSelection() Selection {
	return Selection{NumReplicates: 10, NumPermutations: 100, NumTrees: 20, Alpha: 0.05}
}

// SelectedVariables is the result of SelectVariables.
type SelectedVariables struct {
	// Features are the names of the features, and Inclusion their average shares of the splits.
	Features  []string
	Inclusion []float64
	// Local, GlobalMax and GlobalSE are the names of the features chosen by the local rule (the least strict), the global max rule (the strictest) and the global SE
	// rule, in the order of Features.
	Local, GlobalMax, GlobalSE []string
	// LocalCutoffs and GlobalSECutoffs are what the share of each feature must exceed to be chosen by these rules, and GlobalMaxCutoff the one
	// number of the global max rule. They are infinite if nothing can be chosen.
	LocalCutoffs, GlobalSECutoffs []float64
	GlobalMaxCutoff               float64
	chosen                        *Matrix[int32]
}

// SelectVariables finds the features that the trees use more often than in models of permuted responses (Bleich et al. 2014).
//
// The models always have uniform split probabilities, so opts.Sparse is ignored: the sparse prior piles the splits of every model, null ones
// included, onto a few features, which raises the cutoffs until hardly anything is selected.
//
// How much the rules find depends on the data, and not always in the expected direction. In the package's calibration study
// (calibration/inference/var_selection_study.R, 50 data sets per setting) the local rule found all five useful features of Friedman's function with
// 250 and with 500 records, but the global max rule found 95% of them with 250 records and 89% with 500: with more records the weakest useful feature
// fell below the global cutoff more often. With small linear effects the global rules found 30-40% of the useful features and in classification
// 40-65%, where the local rule found 60-90%. The error rates kept to selection.Alpha in every setting. This is a property of the procedures, not of
// their implementation (run with the models of the R package dbarts they found the same): the global rules guard against any false selection, which
// costs power for weak effects, so the local rule is the one to use when weak effects matter.
func SelectVariables(ctx context.Context, x *Table, y Response, opts *Options, selection Selection) (*SelectedVariables, error) {
	if opts == nil {
		opts = DefaultOptions()
	}
	out := new(SelectedVariables)
	err := problem(ctx, x, y, opts, func(s *session, p *data) error {
		var numFeatures C.int32_t
		if err := s.check(C.bart_count_features(p.table, p.options, &numFeatures)); err != nil {
			return err
		}
		var err error
		if out.Features, err = s.namesOfFeatures(p); err != nil {
			return err
		}
		if len(out.Features) != int(numFeatures) {
			return &Error{Message: "the engine counts the features of the data differently"}
		}
		var sizes [3]C.int32_t
		for i, size := range []int{selection.NumReplicates, selection.NumPermutations, selection.NumTrees} {
			if sizes[i], err = int32Of("a number of the Selection", size); err != nil {
				return err
			}
		}
		out.Inclusion, out.LocalCutoffs, out.GlobalSECutoffs = make([]float64, numFeatures), make([]float64, numFeatures), make([]float64, numFeatures)
		chosen, globalMax := newMatrix[int32](int(numFeatures), 3), make([]float64, 1)
		out.chosen = chosen
		err = s.withProgress(opts.Progress, func(progress C.bart_progress, user unsafe.Pointer) C.bart_status {
			return C.bart_select_variables_with_cutoffs(p.table, p.y, p.options, sizes[0], sizes[1], sizes[2], C.double(selection.Alpha), p.numThreads, progress, user,
				s.numbers(out.Inclusion), s.integers(chosen.Data), s.numbers(out.LocalCutoffs), s.numbers(globalMax), s.numbers(out.GlobalSECutoffs))
		})
		out.GlobalMaxCutoff = globalMax[0]
		for rule, names := range []*[]string{&out.Local, &out.GlobalMax, &out.GlobalSE} {
			for j, c := range chosen.Col(rule) {
				if c != 0 {
					*names = append(*names, out.Features[j])
				}
			}
		}
		return err
	})
	if err != nil {
		return nil, err
	}
	return out, nil
}

// namesOfFeatures returns the names of the features that a model of the data would have.
func (s *session) namesOfFeatures(p *data) ([]string, error) {
	var size C.size_t
	if err := s.check(C.bart_feature_names_of(p.table, p.options, nil, &size)); err != nil {
		return nil, err
	}
	names := make([]byte, size+1)
	if err := s.check(C.bart_feature_names_of(p.table, p.options, (*C.char)(unsafe.Pointer(&names[0])), &size)); err != nil {
		return nil, err
	}
	// each name is followed by a zero byte
	var out []string
	for _, name := range bytes.Split(names[:size], []byte{0}) {
		if len(name) > 0 {
			out = append(out, string(name))
		}
	}
	return out, nil
}

// ReplicateInclusion holds the shares of the splits in several models of the same data.
type ReplicateInclusion struct {
	Features []string
	// Shares has a row per model and a column per feature.
	Shares *Matrix[float64]
}

// MeanSD returns the mean and the standard deviation (NaN with one model) of the shares of every feature.
// The means are the engine's column means, as R's investigate_var_importance() computes them.
func (r *ReplicateInclusion) MeanSD() (mean, sd []float64) {
	n := float64(r.Shares.Rows)
	mean, err := Reduce(r.Shares, false, true, false)
	if err != nil {
		mean = make([]float64, r.Shares.Cols)
		for j := range mean {
			mean[j] = math.NaN()
		}
	}
	for j := range r.Shares.Cols {
		squares := 0.0
		for _, v := range r.Shares.Col(j) {
			squares += (v - mean[j]) * (v - mean[j])
		}
		sd = append(sd, math.Sqrt(squares/(n-1)))
	}
	return mean, sd
}

// InclusionOfReplicates returns the share of every feature among the splits (countTrees: among the trees that use it) in numReplicates models of the data,
// as R's investigate_var_importance().
func InclusionOfReplicates(ctx context.Context, x *Table, y Response, opts *Options, numReplicates int, countTrees bool) (*ReplicateInclusion, error) {
	if opts == nil {
		opts = DefaultOptions()
	}
	if numReplicates < 1 {
		return nil, invalid("there must be at least one model")
	}
	out := new(ReplicateInclusion)
	err := problem(ctx, x, y, opts, func(s *session, p *data) error {
		var err error
		if out.Features, err = s.namesOfFeatures(p); err != nil {
			return err
		}
		models, err := int32Of("numReplicates", numReplicates)
		if err != nil {
			return err
		}
		out.Shares = newMatrix[float64](numReplicates, len(out.Features))
		return s.withProgress(opts.Progress, func(progress C.bart_progress, user unsafe.Pointer) C.bart_status {
			return C.bart_replicate_inclusion(p.table, p.y, p.options, models, flag(countTrees), p.numThreads, progress, user, s.numbers(out.Shares.Data))
		})
	})
	if err != nil {
		return nil, err
	}
	return out, nil
}

// ReplicateInteractions says how often pairs of features interact in several models of the same data. Only elements (i, j) with i <= j are counted;
// the others are NaN.
type ReplicateInteractions struct {
	Features      []string
	NumReplicates int
	Mean, SD      *Matrix[float64]
}

// InteractionsOfReplicates counts the interactions of pairs of features over numReplicates models of the data, as R's interaction_investigator().
func InteractionsOfReplicates(ctx context.Context, x *Table, y Response, opts *Options, numReplicates int) (*ReplicateInteractions, error) {
	if opts == nil {
		opts = DefaultOptions()
	}
	if numReplicates < 1 {
		return nil, invalid("there must be at least one model")
	}
	out := &ReplicateInteractions{NumReplicates: numReplicates}
	err := problem(ctx, x, y, opts, func(s *session, p *data) error {
		var err error
		if out.Features, err = s.namesOfFeatures(p); err != nil {
			return err
		}
		models, err := int32Of("numReplicates", numReplicates)
		if err != nil {
			return err
		}
		out.Mean, out.SD = newMatrix[float64](len(out.Features), len(out.Features)), newMatrix[float64](len(out.Features), len(out.Features))
		return s.withProgress(opts.Progress, func(progress C.bart_progress, user unsafe.Pointer) C.bart_status {
			return C.bart_replicate_interactions(p.table, p.y, p.options, models, p.numThreads, progress, user, s.numbers(out.Mean.Data), s.numbers(out.SD.Data))
		})
	})
	if err != nil {
		return nil, err
	}
	return out, nil
}

// RMSEByNumTrees holds the errors of models with several numbers of trees.
type RMSEByNumTrees struct {
	TreeCounts []int
	// InSample: the errors are those of the training data.
	InSample bool
	// RMSE has a row per replicate and a column per number of trees.
	RMSE *Matrix[float64]
}

// RMSEOfNumTrees returns the RMSE of models with each of treeCounts trees (regression): on the training data if holdoutShare is 0, else on that share of the
// rows, held out at random, as R's rmse_by_num_trees().
func RMSEOfNumTrees(ctx context.Context, x *Table, y Response, opts *Options, treeCounts []int, numReplicates int, holdoutShare float64) (*RMSEByNumTrees, error) {
	if opts == nil {
		opts = DefaultOptions()
	}
	if numReplicates < 1 || len(treeCounts) == 0 {
		return nil, invalid("there must be a number of trees and a replicate")
	}
	out := &RMSEByNumTrees{TreeCounts: treeCounts, InSample: holdoutShare == 0}
	err := problem(ctx, x, y, opts, func(s *session, p *data) error {
		sizes := make([]int32, len(treeCounts))
		for i, trees := range treeCounts {
			size, err := int32Of("treeCounts", trees)
			if err != nil {
				return err
			}
			sizes[i] = int32(size)
		}
		replicates, err := int32Of("numReplicates", numReplicates)
		if err != nil {
			return err
		}
		share := holdoutShare
		if out.InSample {
			share = 0.2 // not used
		}
		out.RMSE = newMatrix[float64](numReplicates, len(sizes))
		return s.withProgress(opts.Progress, func(progress C.bart_progress, user unsafe.Pointer) C.bart_status {
			return C.bart_rmse_by_num_trees(p.table, p.y, p.options, s.integers(sizes), C.int32_t(len(sizes)), replicates, flag(out.InSample), C.double(share),
				p.numThreads, progress, user, s.numbers(out.RMSE.Data))
		})
	})
	if err != nil {
		return nil, err
	}
	return out, nil
}
