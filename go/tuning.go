package bartmachine

// Cross-validation as in R: k_fold_cv(), bartMachineCV() and var_selection_by_permute_cv() (bartMachine 2.3.0), and R's messages and warnings

// #include "bridge.h"
// #include <stdlib.h>
import "C"

import (
	"context"
	"fmt"
	"math"
	"os"
	"slices"
	"strings"
	"unsafe"
)

// ---- R's messages and warnings

// say prints a text of the engine, whole lines, to the standard output.
func (s *session) say(write func(buffer *C.char, size *C.size_t) C.bart_status) error {
	text, err := s.text(write)
	if err == nil {
		printText(text)
	}
	return err
}

// printText prints lines of the engine, if there are any.
func printText(text string) {
	if text != "" {
		fmt.Fprintln(os.Stdout, strings.TrimSuffix(text, "\n"))
	}
}

// warn writes a warning of the engine, if there is one, to the standard error.
func (s *session) warn(write func(buffer *C.char, size *C.size_t) C.bart_status) error {
	text, err := s.text(write)
	if err == nil && text != "" {
		_, err = fmt.Fprintln(os.Stderr, text)
	}
	return err
}

// fitMessages is what bartMachine(verbose = TRUE) prints of a model of the data.
func (s *session) fitMessages(p *data, y Response) func(buffer *C.char, size *C.size_t) C.bart_status {
	var target *C.char // nil: "1"
	if y.classification {
		target = C.CString(y.target)
		s.cleanups = append(s.cleanups, func() { C.free(unsafe.Pointer(target)) })
	}
	return func(buffer *C.char, size *C.size_t) C.bart_status {
		return C.bart_fit_messages(p.table, p.options, target, 0, buffer, size)
	}
}

// FitMessages returns what R's bartMachine(verbose = TRUE) prints before the sampler starts, line for line; BartMachine prints it with Options.Verbose.
func FitMessages(x *Table, y Response, opts *Options) (text string, err error) {
	if opts == nil {
		opts = DefaultOptions()
	}
	err = problem(context.Background(), x, y, opts, func(s *session, p *data) error {
		text, err = s.text(s.fitMessages(p, y))
		return err
	})
	return text, err
}

func permutationsWarning(permutations C.int32_t, alpha float64) func(buffer *C.char, size *C.size_t) C.bart_status {
	return func(buffer *C.char, size *C.size_t) C.bart_status {
		return C.bart_permutations_warning(permutations, C.double(alpha), buffer, size)
	}
}

// PermutationsWarning returns R's warning when no variable can be selected with so few permutations at this alpha, or "" if there are enough.
// VarSelectionByPermute and VarSelectionByPermuteCv write it to the standard error with Options.Verbose.
func PermutationsWarning(numPermutations int, alpha float64) (text string, err error) {
	permutations, err := int32Of("numPermutations", numPermutations)
	if err != nil {
		return "", err
	}
	err = run(context.Background(), func(s *session) error {
		text, err = s.text(permutationsWarning(permutations, alpha))
		return err
	})
	return text, err
}

// ---- k_fold_cv()

// A SummarizePosteriorVia is how the posterior draws of a row become the one number that is predicted (R's summarize_posterior_via), for regression: the last argument of
// Model.PredictVia and its relatives. Of a model of the logarithm of the response the draws are those of E(y | x), on the scale of y. For most models the three are close; for a model of
// the logarithm whose noise depends on the predictors use the median, as a few extreme draws can make the mean far too large.
type SummarizePosteriorVia int

const (
	// ViaMean is their mean, R's default.
	ViaMean SummarizePosteriorVia = C.BART_SUMMARIZE_VIA_MEAN
	// ViaMedian is their median: the middle draw, or the mean of the two in the middle.
	ViaMedian SummarizePosteriorVia = C.BART_SUMMARIZE_VIA_MEDIAN
	// ViaMode is their mode: the peak of a kernel density of the draws, which takes some milliseconds per row.
	ViaMode SummarizePosteriorVia = C.BART_SUMMARIZE_VIA_MODE
)

// warnOfUnreliableMeans writes R's warning about means of a model of the logarithm of the response that a few extreme draws rule, if the results r have any.
func (s *session) warnOfUnreliableMeans(r Results, numRows int) error {
	most := 0.0
	for _, count := range r.Values("unreliable_means") {
		most = math.Max(most, count)
	}
	return s.warn(func(buffer *C.char, size *C.size_t) C.bart_status {
		return C.bart_unreliable_means_warning(C.int32_t(most), C.int32_t(numRows), buffer, size)
	})
}

// A Loss is the error that a choice among settings minimizes (R's loss_function).
type Loss int

const (
	// DefaultLoss is that of R: the Brier score of two or more classes, the ranked probability score of an ordinal response, the RMSE of a regression or, where
	// CVOptions.HeteroskedasticCVs has both values, the log density.
	DefaultLoss Loss = -1
	// BrierLoss is the Brier score.
	BrierLoss Loss = C.BART_LOSS_BRIER
	// LogLoss is the log loss.
	LogLoss Loss = C.BART_LOSS_LOG
	// MisclassificationLoss is the share of rows misclassified.
	MisclassificationLoss Loss = C.BART_LOSS_MISCLASSIFICATION
	// RankedProbabilityLoss, for ordinal responses only, is the ranked probability score: the sum over the cutpoints of the Brier scores of P(y <= level).
	RankedProbabilityLoss Loss = C.BART_LOSS_RPS
	// RMSELoss, for regression only, is the root mean squared error.
	RMSELoss Loss = C.BART_LOSS_RMSE
	// LogDensityLoss, for regression only, is minus the mean log predictive density of the held-out responses, on the scale of y. It judges the whole predictive
	// distribution, so also the noise, not only the mean, and can have any sign.
	LogDensityLoss Loss = C.BART_LOSS_LOG_DENSITY
)

// or returns the code of the loss in C, for a kind of response with this default.
func (l Loss) or(otherwise Loss) C.int32_t {
	if l == DefaultLoss {
		l = otherwise
	}
	return C.int32_t(l)
}

// A ConfusionMatrix has the errors of a classification by the actual and the predicted class, as R's k_fold_cv() gives them.
type ConfusionMatrix struct {
	// Classes are the two classes, the one whose probability is predicted first.
	Classes [2]string
	// Values is indexed by the actual, then the predicted class. The last column has the share of errors of each actual class, the last row that of
	// each predicted class, and their common element that of all rows, all rounded to 3 decimals as R does.
	Values [3][3]float64
}

// CVClassificationErrors are the errors of the out-of-fold probabilities of a point of the grid.
type CVClassificationErrors struct {
	ConfusionMatrix ConfusionMatrix
	// MisclassificationError is the share of rows misclassified, rounded to 3 decimals as R does.
	MisclassificationError float64
	BrierScore, LogLoss    float64
}

// A CrossValidation is the result of KFoldCv: R's k_fold_cv() at every point of a grid.
type CrossValidation struct {
	// The matrix of the predictions for every row (of the probability, for classification) by a model that has not seen it: a column per point
	*Matrix[float64]
	// Points are those of the grid.
	Points []GridPoint
	// Folds has the fold of every row, from 0.
	Folds []int32
	// RegressionErrors are the errors of every point of a regression, QuantileErrors those of a regression of a quantile (Options.Quantile), and ClassificationErrors
	// those of a classification; the others are nil.
	RegressionErrors     []RegressionErrors
	QuantileErrors       []QuantileErrors
	ClassificationErrors []CVClassificationErrors
	// LogDensity, with LogDensityLoss, is the mean log predictive density of the responses at every point, on the scale of y (larger is better), and
	// PointwiseLogDensity that of every response: a row per row of the data, a column per point. Without that loss they are nil.
	LogDensity          []float64
	PointwiseLogDensity *Matrix[float64]
	// OOSError is the error of every point that Best compares: the RMSE, the check loss, or what the LossFunction says (minus LogDensity).
	OOSError []float64
	// Best is the point with the smallest error, the first of ties; -1 if no error is a number.
	Best int
}

// raw returns the folds of C, which count from 1 (nil: random ones), and their number.
func (f Folds) raw(rows int) (fold []int32, num C.int32_t, err error) {
	if f.FoldsVec == nil {
		num, err = int32Of("the number of folds", f.KFolds)
		return nil, num, err
	}
	if len(f.FoldsVec) != rows {
		return nil, 0, invalid("there must be one fold per row")
	}
	fold = make([]int32, rows)
	for i, of := range f.FoldsVec {
		if of < 0 || of == math.MaxInt32 {
			return nil, 0, invalid("a fold must be from 0 to the number of folds - 1")
		}
		fold[i] = of + 1
		num = max(num, C.int32_t(fold[i]))
	}
	return fold, num, nil
}

// foldsFrom0 are folds of the engine, from 1, as Go counts.
func foldsFrom0(folds []float64) []int32 {
	out := make([]int32, len(folds))
	for i, f := range folds {
		out[i] = int32(f) - 1
	}
	return out
}

// KFoldCv cross-validates the models of a grid (R's k_fold_cv() at each of its points): the out-of-fold predictions, their errors and the best
// point, which for a classification is that with the smallest Brier score; see KFoldCvWith. An empty grid is the model of opts only.
//
// As in R, the models of the folds of a regression have one chain unless Options.NumChains is set.
func KFoldCv(ctx context.Context, x *Table, y Response, opts *Options, grid []GridPoint, folds Folds) (*CrossValidation, error) {
	return KFoldCvWith(ctx, x, y, opts, grid, folds, DefaultLoss, DefaultCVOptions().ProbRuleClass)
}

// KFoldCvWith is KFoldCv with the error that the best point minimizes, and the probability above which a class is predicted (R's prob_rule_class, 0.5). With
// LogDensityLoss the models of the folds have other seeds than with the others, as in R.
func KFoldCvWith(ctx context.Context, x *Table, y Response, opts *Options, grid []GridPoint, folds Folds, lossFunction Loss, probRuleClass float64) (*CrossValidation, error) {
	return KFoldCvVia(ctx, x, y, opts, nil, grid, folds, lossFunction, probRuleClass, ViaMean)
}

// KFoldCvExtended is KFoldCv for a regression whose noise has a standard deviation that depends on the predictors: Heteroskedastic, NumVarianceTrees and VariancePriorSD of e, whose
// other parts are not cross-validated. Nu and Q have no effect on such models. lossFunction is DefaultLoss, RMSELoss or LogDensityLoss.
func KFoldCvExtended(ctx context.Context, x *Table, y Response, opts *Options, e *ExtendedOptions, grid []GridPoint, folds Folds, lossFunction Loss) (*CrossValidation, error) {
	if e == nil {
		e = DefaultExtendedOptions()
	}
	return KFoldCvVia(ctx, x, y, opts, e, grid, folds, lossFunction, 0.5, ViaMean)
}

// KFoldCvVia is KFoldCv with every argument of R's. e is as for KFoldCvExtended, or nil. summarizePosteriorVia says whether the prediction of a row of a regression is the mean, the median or
// the mode of its posterior draws; the errors are those of these predictions. With Options.Verbose, R's warning is written to the standard error if a few extreme draws rule some
// means of models of the logarithm of the response.
func KFoldCvVia(ctx context.Context, x *Table, y Response, opts *Options, e *ExtendedOptions, grid []GridPoint, folds Folds, lossFunction Loss,
	probRuleClass float64, summarizePosteriorVia SummarizePosteriorVia) (*CrossValidation, error) {
	if e != nil && y.classification {
		return nil, invalid("heteroskedastic needs a numeric response")
	}
	if opts == nil {
		opts = DefaultOptions()
	}
	if len(grid) == 0 {
		grid = []GridPoint{{}}
	}
	var r Results
	err := problem(ctx, x, y, opts, func(s *session, p *data) error {
		fold, numFolds, err := folds.raw(x.numRows)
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
		var extended *C.bart_extended_options
		if e != nil {
			if extended, err = s.extendedOptions(e, y.y, x.numRows); err != nil {
				return err
			}
		}
		r, err = s.resultsWithProgress(opts.Progress, func(progress C.bart_progress, user unsafe.Pointer, out **C.bart_results) C.bart_status {
			return C.bart_k_fold_cv_via(p.table, p.y, p.options, extended, c, s.integers(fold), numFolds, lossFunction.or(BrierLoss), C.double(probRuleClass),
				C.int32_t(summarizePosteriorVia), p.numThreads, progress, user, out)
		})
		if err == nil && opts.Verbose {
			err = s.warnOfUnreliableMeans(r, x.numRows)
		}
		return err
	})
	if err != nil {
		return nil, err
	}
	out := &CrossValidation{Matrix: r.Get("y_hat").Matrix(), Points: grid, Folds: foldsFrom0(r.Values("folds")), OOSError: r.Values("oos_error"), Best: -1}
	if best := r.Values("best")[0]; !math.IsNaN(best) {
		out.Best = int(best)
	}
	if density := r.Values("log_density"); density != nil {
		out.LogDensity, out.PointwiseLogDensity = density, r.Get("pointwise_log_density").Matrix()
	}
	for j := range grid {
		if loss := r.Values("check_loss"); loss != nil {
			out.QuantileErrors = append(out.QuantileErrors, QuantileErrors{CheckLoss: loss[j], PseudoR1: r.Values("PseudoR1")[j], ShareBelow: r.Values("share_below")[j]})
			continue
		}
		if !y.classification {
			out.RegressionErrors = append(out.RegressionErrors, RegressionErrors{
				L1: r.Values("L1_err")[j], L2: r.Values("L2_err")[j], RMSE: r.Values("rmse")[j], PseudoRsq: r.Values("PseudoRsq")[j]})
			continue
		}
		e := CVClassificationErrors{MisclassificationError: r.Values("misclassification_error")[j], BrierScore: r.Values("brier_score")[j], LogLoss: r.Values("log_loss")[j]}
		e.ConfusionMatrix.Classes = [2]string{y.target, y.other}
		for i, v := range r.Values("confusion_matrix")[9*j : 9*j+9] {
			e.ConfusionMatrix.Values[i%3][i/3] = v
		}
		out.ClassificationErrors = append(out.ClassificationErrors, e)
	}
	return out, nil
}

// resultsWithProgress copies the results of a call that reports its progress, and frees those of the engine.
func (s *session) resultsWithProgress(function func(share float64) error,
	call func(progress C.bart_progress, user unsafe.Pointer, out **C.bart_results) C.bart_status) (Results, error) {
	var r *C.bart_results
	err := s.withProgress(function, func(progress C.bart_progress, user unsafe.Pointer) C.bart_status { return call(progress, user, &r) })
	if err != nil {
		return nil, err
	}
	return takeResults(r), nil
}

// ---- bartMachineCV()

// A Search is how BartMachineCV looks for the best setting. All but the grid search between the smallest and the largest of the values given.
type Search int

const (
	// GridSearch tries every combination of the values, R's default.
	GridSearch Search = C.BART_SEARCH_GRID
	// RandomSearch tries settings at random.
	RandomSearch Search = C.BART_SEARCH_RANDOM
	// HalvingSearch tries many settings with short chains, of which the better ones go on with longer ones (successive halving).
	HalvingSearch Search = C.BART_SEARCH_HALVING
	// BayesoptSearch is Bayesian optimization.
	BayesoptSearch Search = C.BART_SEARCH_BAYESOPT
)

// CVOptions are the arguments of R's bartMachineCV() besides those of the model. Start from DefaultCVOptions; nil means the defaults.
type CVOptions struct {
	// NumTreesCVs are the numbers of trees to try; empty: 50 and 200
	NumTreesCVs []int
	// KCVs are the values of K to try; empty: 2, 3, 5 for regression and 0.5, 1, 2 for classification (1, 2, 3.5 for Logit), or only 2 if K is sampled
	KCVs []float64
	// NuQCVs are pairs of Nu and Q to try (regression only); empty: (3, 0.9), (3, 0.99), (10, 0.75)
	NuQCVs [][2]float64
	// AlphaCVs are the values of Alpha to try, and NumCutsCVs those of NumCuts, 0 being the values of the data; empty: that of the Options
	AlphaCVs   []float64
	NumCutsCVs []int
	// SampleKCVs {false, true} compares a K that is drawn with the trees with the fixed values of K, one more setting for each combination of the others, and
	// SparseCVs {true, false} models with and without the sparse prior, twice the grid; empty: that of the Options. Not for multiclass models
	SampleKCVs, SparseCVs []bool
	// HeteroskedasticCVs {false, true} compares regressions with a constant variance of the noise with heteroskedastic ones, by LogDensityLoss unless
	// LossFunction says otherwise; empty: none is heteroskedastic. Nu and Q have no effect on a heteroskedastic model, so only the first pair is tried with it
	HeteroskedasticCVs []bool
	// Heteroskedastic, instead of HeteroskedasticCVs and for a regression: the noise of all models to try has a standard deviation that depends on the
	// predictors, as with ExtendedOptions. NumVarianceTrees is the number of trees of its forest in the heteroskedastic models; 0: 50.
	// VariancePriorSD is the prior of that forest, as in ExtendedOptions, and only for such models; 0: 1.5
	Heteroskedastic  bool
	NumVarianceTrees int
	VariancePriorSD  float64
	// Folds are 5 random ones by default.
	Folds Folds
	// LossFunction is the error that is minimized, and ProbRuleClass the probability above which a class is predicted, for MisclassificationLoss (R's
	// prob_rule_class).
	LossFunction  Loss
	ProbRuleClass float64
	Search        Search
	// SearchBudget is the work of a search, in settings; 0: the size of the grid
	SearchBudget int
	// CVChainShare is the share of the burn-in and the samples that the models of the folds have.
	CVChainShare float64
	// ShareModels lets settings that differ in Nu and Q only share their models where that is accurate.
	ShareModels bool
}

// DefaultCVOptions returns the defaults of the engine, which are R's.
func DefaultCVOptions() *CVOptions {
	var c C.bart_cv_options
	C.bart_cv_options_default(&c, C.sizeof_bart_cv_options)
	return &CVOptions{Folds: Folds{KFolds: int(c.num_folds)}, LossFunction: DefaultLoss, ProbRuleClass: float64(c.prob_rule), Search: Search(c.search),
		SearchBudget: int(c.search_budget), CVChainShare: float64(c.cv_chain_share), ShareModels: c.share_models != 0}
}

// triesHeteroskedastic reports whether some of the models to try are heteroskedastic.
func (cv *CVOptions) triesHeteroskedastic() bool {
	return cv.Heteroskedastic || slices.Contains(cv.HeteroskedasticCVs, true)
}

// noise are the extended options of the heteroskedastic models to try: the number of trees of their variance, and its prior.
func (cv *CVOptions) noise() (*C.bart_extended_options, error) {
	c := new(C.bart_extended_options)
	C.bart_extended_options_default(c, C.sizeof_bart_extended_options)
	var err error
	if cv.NumVarianceTrees != 0 {
		c.num_variance_trees, err = int32Of("NumVarianceTrees", cv.NumVarianceTrees)
	}
	if cv.VariancePriorSD != 0 {
		c.variance_prior_sd = C.double(cv.VariancePriorSD)
	}
	return c, err
}

// noiseOf is noise if the engine's function for regressions with either kind of model is to be called, else nil.
func (cv *CVOptions) noiseOf(y Response) (*C.bart_extended_options, error) {
	if cv.VariancePriorSD != 0 && y.classification {
		return nil, invalid("VariancePriorSD needs a numeric response")
	}
	if (cv.triesHeteroskedastic() || cv.VariancePriorSD != 0) && !y.classification { // the engine refuses the prior without heteroskedastic models
		return cv.noise()
	}
	return nil, nil
}

// onlyExtended reports whether the settings of BartMachineExtendedCV are for BartMachineCV, whose model is an extended one then.
func (cv *CVOptions) onlyExtended(y Response, opts *Options) (bool, error) {
	if cv == nil || !cv.triesHeteroskedastic() || y.classification {
		return false, nil
	}
	if (opts == nil || opts.ResponseTransform != LogTransform) && slices.Contains(cv.HeteroskedasticCVs, false) {
		return false, invalid("the best model may be a plain one: use BartMachineCV")
	}
	return true, nil
}

func (s *session) cvOptions(cv *CVOptions, rows int) (*C.bart_cv_options, error) {
	c := new(C.bart_cv_options)
	C.bart_cv_options_default(c, C.sizeof_bart_cv_options)
	integers := func(name string, values []int) (*C.int32_t, C.int32_t, error) {
		out := make([]int32, len(values))
		for i, v := range values {
			n, err := int32Of(name, v)
			if err != nil {
				return nil, 0, err
			}
			out[i] = int32(n)
		}
		return s.integers(out), C.int32_t(len(out)), nil
	}
	fold, numFolds, err := cv.Folds.raw(rows)
	if err != nil {
		return nil, err
	}
	c.folds, c.num_folds = s.integers(fold), numFolds
	if c.num_trees_cvs, c.num_num_trees_cvs, err = integers("NumTreesCVs", cv.NumTreesCVs); err != nil {
		return nil, err
	}
	if c.num_cuts_cvs, c.num_num_cuts_cvs, err = integers("NumCutsCVs", cv.NumCutsCVs); err != nil {
		return nil, err
	}
	flags := func(values []bool) (*C.int32_t, C.int32_t) {
		out := make([]int32, len(values))
		for i, v := range values {
			if v {
				out[i] = 1
			}
		}
		return s.integers(out), C.int32_t(len(out))
	}
	c.sample_k_cvs, c.num_sample_k_cvs = flags(cv.SampleKCVs)
	c.sparse_cvs, c.num_sparse_cvs = flags(cv.SparseCVs)
	kinds := cv.HeteroskedasticCVs
	if cv.Heteroskedastic {
		if len(kinds) > 0 {
			return nil, invalid("give HeteroskedasticCVs or Heteroskedastic, not both")
		}
		kinds = []bool{true}
	}
	c.heteroskedastic_cvs, c.num_heteroskedastic_cvs = flags(kinds)
	if c.search_budget, err = int32Of("SearchBudget", cv.SearchBudget); err != nil {
		return nil, err
	}
	var nu, q []float64
	for _, pair := range cv.NuQCVs {
		nu, q = append(nu, pair[0]), append(q, pair[1])
	}
	c.nu_cvs, c.q_cvs, c.num_nu_q_cvs = s.numbers(nu), s.numbers(q), C.int32_t(len(nu))
	c.k_cvs, c.num_k_cvs = s.numbers(cv.KCVs), C.int32_t(len(cv.KCVs))
	c.alpha_cvs, c.num_alpha_cvs = s.numbers(cv.AlphaCVs), C.int32_t(len(cv.AlphaCVs))
	c.search, c.loss = C.int32_t(cv.Search), cv.LossFunction.or(BrierLoss)
	c.prob_rule, c.cv_chain_share, c.share_models = C.double(cv.ProbRuleClass), C.double(cv.CVChainShare), flag(cv.ShareModels)
	return c, nil
}

// CVResults say what BartMachineCV and its relatives have tried.
type CVResults struct {
	// CVStats are the settings tried, best first, the first being the model's (R's cv_stats): k, nu, q, num_trees, oos_error, percent_diff (the
	// difference with the lowest error in percent; for LogDensityLoss that of the exponentials), alpha, num_cuts (NaN: the values of the data) and share (of the length of the chains that the
	// error is from), and with two values of SampleKCVs, SparseCVs or HeteroskedasticCVs also sample_k, sparse or
	// heteroskedastic (1 or 0). For a multiclass model: k, num_trees, alpha, brier_score, log_loss, misclassification_error, oos_error, percent_diff.
	CVStats Results
	// Folds has the fold of every row, from 0.
	Folds []int32
	// CVTrials are the trials of a search in their order (R's cv_trials): k, nu, q, alpha, num_trees, share, oos_error, round (from 1), num_cuts;
	// nil for a grid.
	CVTrials Results
}

func cvResults(stats Results) CVResults {
	var out CVResults
	for _, a := range stats {
		if a.Name == "folds" {
			out.Folds = foldsFrom0(a.Values)
		} else if name, trial := strings.CutPrefix(a.Name, "trial_"); trial {
			a.Name = name
			out.CVTrials = append(out.CVTrials, a)
		} else {
			out.CVStats = append(out.CVStats, a)
		}
	}
	return out
}

// A CVFit is the result of BartMachineCV: the model of all rows with the best setting, a model like any other, and what was tried.
type CVFit struct {
	// Model is nil if Extended has the model
	Model *Model
	// Extended is the model if it is heteroskedastic, which only CVOptions with such models to try can give (with these also if it is one of log(y)); else nil
	Extended *ExtendedModel
	CVResults
}

// An ExtendedCVFit is the result of BartMachineExtendedCV.
type ExtendedCVFit struct {
	Model *ExtendedModel
	CVResults
}

// A MulticlassCVFit is the result of BartMachineMulticlassCV.
type MulticlassCVFit struct {
	Model *MulticlassModel
	CVResults
}

// A ClassesCVFit is what the build of BartMachineClassesCVNoWait gives.
type ClassesCVFit struct {
	// Model is a *Model for two classes, a *MulticlassModel for more.
	Model AnyModel
	CVResults
}

// fitCV runs a search: messages gives R's lines of the settings, before they are tried (stats nil) and of the chosen one, and fitMessages those of the model
// that is built with it.
func (s *session) fitCV(opts *Options, messages func(stats *C.bart_results, buffer *C.char, size *C.size_t) C.bart_status,
	fit func(progress C.bart_progress, user unsafe.Pointer, stats **C.bart_results) C.bart_status,
	fitMessages func(stats Results) func(buffer *C.char, size *C.size_t) C.bart_status) (Results, error) {
	say := func(stats *C.bart_results) error {
		if !opts.Verbose {
			return nil
		}
		return s.say(func(buffer *C.char, size *C.size_t) C.bart_status { return messages(stats, buffer, size) })
	}
	if err := say(nil); err != nil {
		return nil, err
	}
	var stats *C.bart_results
	err := s.withProgress(opts.Progress, func(progress C.bart_progress, user unsafe.Pointer) C.bart_status { return fit(progress, user, &stats) })
	if err != nil {
		return nil, err
	}
	err = say(stats)
	r := takeResults(stats)
	if err == nil && opts.Verbose {
		err = s.say(fitMessages(r))
	}
	return r, err
}

// BartMachineCV is R's bartMachineCV(): it tries settings by cross-validation, on a grid or by a Search, and builds the model of all rows with the best one.
// Contexts and Options.Progress work as for BartMachine. If cv has heteroskedastic models to try and one of them is chosen, it is Extended of the result, whose Model is
// then nil.
func BartMachineCV(ctx context.Context, x *Table, y Response, opts *Options, cv *CVOptions) (*CVFit, error) {
	if cv == nil {
		cv = DefaultCVOptions()
	}
	noise, err := cv.noiseOf(y)
	if err != nil {
		return nil, err
	}
	var out *CVFit
	err = tune(ctx, x, y, opts, cv, func(p *data, c *C.bart_cv_options, progress C.bart_progress, user unsafe.Pointer, stats **C.bart_results) (C.bart_status, useModel) {
		var model *C.bart_model
		var extended *C.bart_extended // set instead of model if the chosen one is of this kind
		var status C.bart_status
		if noise != nil {
			status = C.bart_fit_regression_cv(p.table, p.y, p.options, noise, c, p.numThreads, progress, user, &model, &extended, stats)
		} else {
			status = C.bart_fit_cv(p.table, p.y, p.options, c, p.numThreads, progress, user, &model, stats)
		}
		return status, func(s *session, results CVResults, opts *Options, draw bool) error {
			if extended != nil {
				m := newExtendedModel(extended, opts.NumThreads, opts.Verbose)
				if draw {
					var err error
					if m, err = s.illustratedExtended(opts, m); err != nil {
						return err
					}
				}
				out = &CVFit{Extended: m, CVResults: results}
				return nil
			}
			m, err := s.fitted(model, y, opts)
			if err != nil {
				return err
			}
			if draw {
				if err := s.illustrate(opts, model); err != nil {
					m.Close()
					return err
				}
			}
			out = &CVFit{Model: m, CVResults: results}
			return nil
		}
	})
	return out, err
}

// BartMachineExtendedCV is BartMachineCV for a model of log(y), with LogTransform as Options.ResponseTransform, or for models that are all heteroskedastic
// (CVOptions.Heteroskedastic). The errors of the settings are those of log(y), as in R, but LogDensityLoss is of the density of y; the predictions of the model are
// on the scale of y. The other parts of extended models are not cross-validated.
func BartMachineExtendedCV(ctx context.Context, x *Table, y Response, opts *Options, cv *CVOptions) (*ExtendedCVFit, error) {
	either, err := cv.onlyExtended(y, opts)
	if err != nil {
		return nil, err
	}
	if either {
		fit, err := BartMachineCV(ctx, x, y, opts, cv)
		if err != nil {
			return nil, err
		}
		return &ExtendedCVFit{Model: fit.Extended, CVResults: fit.CVResults}, nil
	}
	var out *ExtendedCVFit
	err = tune(ctx, x, y, opts, cv, func(p *data, c *C.bart_cv_options, progress C.bart_progress, user unsafe.Pointer, stats **C.bart_results) (C.bart_status, useModel) {
		var model *C.bart_extended
		status := C.bart_fit_extended_cv(p.table, p.y, p.options, c, p.numThreads, progress, user, &model, stats)
		return status, func(s *session, results CVResults, opts *Options, draw bool) error {
			m := newExtendedModel(model, opts.NumThreads, opts.Verbose)
			if draw {
				var err error
				if m, err = s.illustratedExtended(opts, m); err != nil {
					return err
				}
			}
			out = &ExtendedCVFit{Model: m, CVResults: results}
			return nil
		}
	})
	return out, err
}

// useModel takes the model that a search has built; with draw also as drawings of its trees, if the options ask for them.
type useModel func(s *session, results CVResults, opts *Options, draw bool) error

// tune is BartMachineCV and BartMachineExtendedCV: fit calls the engine and returns what to do with the model that it has built, if its status is good.
func tune(ctx context.Context, x *Table, y Response, opts *Options, cv *CVOptions,
	fit func(p *data, c *C.bart_cv_options, progress C.bart_progress, user unsafe.Pointer, stats **C.bart_results) (C.bart_status, useModel)) error {
	if opts == nil {
		opts = DefaultOptions()
	}
	if cv == nil {
		cv = DefaultCVOptions()
	}
	return problem(ctx, x, y, opts, func(s *session, p *data) error {
		c, err := s.cvOptions(cv, x.numRows)
		if err != nil {
			return err
		}
		var keep useModel
		stats, err := s.fitCV(opts, func(stats *C.bart_results, buffer *C.char, size *C.size_t) C.bart_status {
			return C.bart_cv_messages(p.options, c, stats, buffer, size)
		}, func(progress C.bart_progress, user unsafe.Pointer, stats **C.bart_results) C.bart_status {
			status, use := fit(p, c, progress, user, stats)
			if status == C.BART_OK {
				keep = use
			}
			return status
		}, func(stats Results) func(buffer *C.char, size *C.size_t) C.bart_status {
			best := func(name string) C.double { return C.double(stats.Values(name)[0]) }
			chosen := *p
			o := *p.options
			o.k, o.nu, o.q, o.alpha, o.num_trees, o.num_cuts = best("k"), best("nu"), best("q"), best("alpha"), C.int32_t(best("num_trees")), 0
			if cuts := best("num_cuts"); cuts == cuts { // NaN: the values of the data
				o.num_cuts = C.int32_t(cuts)
			}
			chosen.options = &o
			return s.fitMessages(&chosen, y)
		})
		if keep != nil {
			if failed := keep(s, cvResults(stats), opts, err == nil); failed != nil {
				return failed
			}
		}
		return err
	})
}

// BartMachineMulticlassCV is BartMachineCV for labels of three or more classes: a grid of NumTreesCVs, KCVs and AlphaCVs only.
func BartMachineMulticlassCV(ctx context.Context, x *Table, labels []string, opts *Options, m *MulticlassOptions, cv *CVOptions) (*MulticlassCVFit, error) {
	if opts == nil {
		opts = DefaultOptions()
	}
	if cv == nil {
		cv = DefaultCVOptions()
	}
	if err := opts.noIllustrations("models of three or more classes"); err != nil {
		return nil, err
	}
	var out *MulticlassCVFit
	err := multiclassProblem(ctx, x, labels, opts, m, func(s *session, p *multiclassData) error {
		c, err := s.cvOptions(cv, x.numRows)
		if err != nil {
			return err
		}
		var model *C.bart_multiclass
		stats, err := s.fitCV(opts, func(stats *C.bart_results, buffer *C.char, size *C.size_t) C.bart_status {
			return C.bart_multiclass_cv_messages(p.options, p.multiclass, c, stats, buffer, size)
		}, func(progress C.bart_progress, user unsafe.Pointer, stats **C.bart_results) C.bart_status {
			return C.bart_fit_multiclass_cv(p.table, p.codes, p.names, p.numClasses, p.options, p.multiclass, c, p.numThreads, progress, user, &model, stats)
		}, func(Results) func(buffer *C.char, size *C.size_t) C.bart_status {
			return p.fitMessages
		})
		if model != nil {
			out = &MulticlassCVFit{Model: fittedMulticlass(model, opts), CVResults: cvResults(stats)}
		}
		return err
	})
	return out, err
}

// BartMachineClassesCV is BartMachineCV for class labels, as BartMachineClasses: the model is a classification *Model for two classes, a *MulticlassModel with the default
// MulticlassOptions for more.
func BartMachineClassesCV(ctx context.Context, x *Table, labels []string, opts *Options, cv *CVOptions) (AnyModel, *CVResults, error) {
	classes, _ := classesOf(labels)
	if len(classes) > 2 {
		fit, err := BartMachineMulticlassCV(ctx, x, labels, opts, nil, cv)
		if err != nil {
			return nil, nil, err
		}
		return fit.Model, &fit.CVResults, nil
	}
	fit, err := BartMachineCV(ctx, x, Classes(labels), opts, cv)
	if err != nil {
		return nil, nil, err
	}
	return fit.Model, &fit.CVResults, nil
}

// ---- var_selection_by_permute_cv()

// SelectionCV says how VarSelectionByPermuteCv works. Start from DefaultSelectionCV.
type SelectionCV struct {
	Folds Folds
	// NumReplicates, NumPermutations, NumTrees and Alpha are those of the models that select, as in Selection.
	NumReplicates, NumPermutations, NumTrees int
	Alpha                                    float64
	// NumTreesFinal is the number of trees of the models that predict from the selected features.
	NumTreesFinal int
	// ProbRuleClass, for classification, is the probability above which a class is predicted.
	ProbRuleClass float64
}

// DefaultSelectionCV returns the defaults of R's var_selection_by_permute_cv().
func DefaultSelectionCV() SelectionCV {
	return SelectionCV{Folds: Folds{KFolds: 5}, NumReplicates: 5, NumPermutations: 100, NumTrees: 20, Alpha: 0.05, NumTreesFinal: 50, ProbRuleClass: 0.5}
}

// SelectedVariablesCV is the result of VarSelectionByPermuteCv.
type SelectedVariablesCV struct {
	// BestMethod is the rule whose features predict best out of fold: "local", "global_max" or "global_se".
	BestMethod string
	// ImportantVarsCV are the names of the features that it selects from all rows; there may be none.
	ImportantVarsCV []string
	// ErrorByMethod has a row per fold and a column per rule (local, global max, global SE): the squared errors, or the number of rows misclassified.
	ErrorByMethod *Matrix[float64]
	// Folds has the fold of every row, from 0.
	Folds []int32
	// Features are the names of the features, Inclusion their average shares of the splits, and Local, GlobalMax and GlobalSE the features that each
	// rule chooses, of all rows, as in SelectedVariables.
	Features                   []string
	Inclusion                  []float64
	Local, GlobalMax, GlobalSE []string
}

// VarSelectionByPermuteCv is R's var_selection_by_permute_cv(): which of the three rules of VarSelectionByPermute selects the features that predict best out of
// fold, and what it selects from all rows. The models that select have R's settings: one chain for regression and one per thread for classification
// (whose result therefore depends on Options.NumThreads, as in R), at most 250 iterations of burn-in, at least 100 samples and no sparse prior.
func VarSelectionByPermuteCv(ctx context.Context, x *Table, y Response, opts *Options, selection SelectionCV) (*SelectedVariablesCV, error) {
	if opts == nil {
		opts = DefaultOptions()
	}
	out := new(SelectedVariablesCV)
	err := problem(ctx, x, y, opts, func(s *session, p *data) error {
		fold, numFolds, err := selection.Folds.raw(x.numRows)
		if err != nil {
			return err
		}
		var sizes [4]C.int32_t
		for i, size := range []int{selection.NumReplicates, selection.NumPermutations, selection.NumTrees, selection.NumTreesFinal} {
			if sizes[i], err = int32Of("a number of the SelectionCV", size); err != nil {
				return err
			}
		}
		if opts.Verbose {
			if err := s.warn(permutationsWarning(sizes[1], selection.Alpha)); err != nil {
				return err
			}
		}
		if out.Features, err = s.namesOfFeatures(p); err != nil {
			return err
		}
		r, err := s.resultsWithProgress(opts.Progress, func(progress C.bart_progress, user unsafe.Pointer, out **C.bart_results) C.bart_status {
			return C.bart_select_variables_cv(p.table, p.y, p.options, s.integers(fold), numFolds, sizes[0], sizes[1], sizes[2], C.double(selection.Alpha),
				sizes[3], C.double(selection.ProbRuleClass), p.numThreads, progress, user, out)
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

// take reads the results of the engine; v has the names of the features.
func (v *SelectedVariablesCV) take(r Results) {
	v.BestMethod = []string{"local", "global_max", "global_se"}[int(r.Values("best_method")[0])]
	for _, j := range r.Values("important_vars_cv") {
		v.ImportantVarsCV = append(v.ImportantVarsCV, v.Features[int(j)])
	}
	v.ErrorByMethod, v.Folds, v.Inclusion = r.Get("error_by_method").Matrix(), foldsFrom0(r.Values("folds")), r.Values("inclusion")
	chosen := r.Get("chosen").Matrix()
	for rule, names := range []*[]string{&v.Local, &v.GlobalMax, &v.GlobalSE} {
		for j, c := range chosen.Col(rule) {
			if c != 0 {
				*names = append(*names, v.Features[j])
			}
		}
	}
}
