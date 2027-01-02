package bartmachine

// R's checks of the assumptions about the noise, the list that its summary() returns, and tidy(), glance() and augment() (bartMachine 2.3.0)

// #include <stdlib.h>
// #include "bridge.h"
import "C"

import (
	"cmp"
	"context"
	"math"
	"slices"
	"strconv"
	"strings"
	"unsafe"
)

// ---- The assumptions about the noise

// An AssumptionTest is a test of an assumption about the noise, a row of what R's check_assumption_*() functions return.
type AssumptionTest struct {
	// Test is R's name: breusch_pagan, white, bart (constant variance); ljung_box, durbin_watson, bart_order, groups, bart_groups, morans_i,
	// bart_coordinates (independence); shapiro_wilk, t_test_mean_zero (normality).
	Test string
	// Structure is what a test of independence is along: order, groups or coordinates; "" for the others.
	Structure string
	Statistic float64
	// DF are the degrees of freedom, NaN if the test has none.
	DF float64
	// PValue: a small one is evidence against the assumption.
	PValue float64
	// N is the number of rows used.
	N int
}

// AssumptionChecks are the results of Model.CheckAssumptionHomoskedasticity, Model.CheckAssumptionIndependence and Model.CheckAssumptionErrorNormality.
type AssumptionChecks struct {
	// Tests has a test per row of R's data frame, in R's order.
	Tests []AssumptionTest
	// Residuals are those tested, one per training row.
	Residuals []float64
	// Fitted, of CheckAssumptionHomoskedasticity, are the fitted values of these residuals. nil for the others.
	Fitted []float64
	// Figure is R's plot, unless the option Plot is false: of CheckAssumptionErrorNormality the QQ plot of the residuals, of
	// CheckAssumptionHomoskedasticity the residuals against the fitted values. nil for CheckAssumptionIndependence.
	Figure *Figure
}

// Test returns the test of R's name, such as white, or nil if it was not run.
func (c *AssumptionChecks) Test(name string) *AssumptionTest {
	for i := range c.Tests {
		if c.Tests[i].Test == name {
			return &c.Tests[i]
		}
	}
	return nil
}

func assumptionChecks(r Results) *AssumptionChecks {
	c := &AssumptionChecks{Residuals: r.Values("residuals")}
	if r.Get("fitted") != nil {
		c.Fitted = r.Values("fitted")
	}
	statistic, df, p, n := r.Values("statistic"), r.Values("df"), r.Values("p_value"), r.Values("n")
	for i, test := range r.Values("test") {
		code := C.int32_t(test)
		t := AssumptionTest{Test: C.GoString(C.bart_assumption_test_name(code)), Structure: C.GoString(C.bart_assumption_test_structure(code)),
			Statistic: statistic[i], DF: math.NaN(), PValue: p[i], N: int(n[i])}
		if i < len(df) {
			t.DF = df[i]
		}
		c.Tests = append(c.Tests, t)
	}
	return c
}

// testCodes are the engine's codes of tests by R's names.
func testCodes(tests []string) ([]int32, error) {
	var names []string
	for name := C.bart_assumption_test_name(0); name != nil; name = C.bart_assumption_test_name(C.int32_t(len(names))) {
		names = append(names, C.GoString(name))
	}
	codes := make([]int32, len(tests))
	for i, test := range tests {
		at := slices.Index(names, test)
		if at < 0 {
			return nil, invalid("there is no test %q; the tests are %s", test, strings.Join(names, ", "))
		}
		codes[i] = int32(at)
	}
	return codes, nil
}

func (s *session) seed(seed *int32) *C.int32_t {
	if seed == nil {
		return nil
	}
	return s.integers([]int32{*seed})
}

// HomoskedasticityOptions are the settings of Model.CheckAssumptionHomoskedasticity. Start from DefaultHomoskedasticityOptions; nil means R's defaults.
type HomoskedasticityOptions struct {
	// Tests to run, by R's names: breusch_pagan, white, bart; nil for all three
	Tests []string
	// Residuals to test: "in_sample" (the default; also "") or "out_of_fold", those of a cross-validation with KFolds folds (5), with which the tests reject
	// too often.
	Residuals string
	KFolds    int
	// NumPermutations and NumTrees are those of the test bart: the number of permuted fits (50) and the trees of its models (20).
	NumPermutations, NumTrees int
	// Seed of the folds and of the test bart; nil for a fresh one
	Seed *int32
	// Plot draws the residuals that are tested, in sample or out of fold (true by default, as in R): AssumptionChecks.Figure.
	Plot bool
	// HeteroPlot is what the plot shows them against: "yhats", the fitted values (the default; also ""), or "ys", the response.
	HeteroPlot string
	// Progress as in Options
	Progress func(share float64) error
}

// DefaultHomoskedasticityOptions returns R's defaults.
func DefaultHomoskedasticityOptions() *HomoskedasticityOptions {
	return &HomoskedasticityOptions{Residuals: "in_sample", KFolds: 5, NumPermutations: 50, NumTrees: 20, Plot: true, HeteroPlot: "yhats"}
}

// NormalityOptions are the settings of Model.CheckAssumptionErrorNormality. Start from DefaultNormalityOptions; nil means R's defaults.
type NormalityOptions struct {
	// Plot draws the QQ plot of the residuals (true by default, as in R): AssumptionChecks.Figure.
	Plot bool
}

// DefaultNormalityOptions returns R's defaults.
func DefaultNormalityOptions() *NormalityOptions { return &NormalityOptions{Plot: true} }

// CheckAssumptionHomoskedasticity is R's check_assumption_homoskedasticity(): tests of whether the noise has the same variance everywhere. breusch_pagan sees a
// variance that changes linearly with the predictors, white one that changes with the mean, and bart, a permutation test of a BART model of the squared
// residuals, one that depends on the predictors in any way. If a test rejects, ExtendedOptions.Heteroskedastic may give better intervals. training are the
// data the model was fitted to. Only for a regression that was fitted in this program, not for one from a file.
func (m *Model) CheckAssumptionHomoskedasticity(ctx context.Context, training *Table, opts *HomoskedasticityOptions) (*AssumptionChecks, error) {
	if opts == nil {
		opts = DefaultHomoskedasticityOptions()
	}
	numFolds := 0 // the engine's in-sample residuals
	switch opts.Residuals {
	case "", "in_sample":
	case "out_of_fold":
		if numFolds = opts.KFolds; numFolds < 2 {
			return nil, invalid("KFolds must be at least 2")
		}
	default:
		return nil, invalid("Residuals must be in_sample or out_of_fold, not %q", opts.Residuals)
	}
	if opts.HeteroPlot != "" && opts.HeteroPlot != "yhats" && opts.HeteroPlot != "ys" {
		return nil, invalid("HeteroPlot must be yhats or ys, not %q", opts.HeteroPlot)
	}
	codes, err := testCodes(opts.Tests)
	if err != nil {
		return nil, err
	}
	var checks *AssumptionChecks
	err = m.use(ctx, func(s *session) error {
		table, err := s.table(training)
		if err != nil {
			return err
		}
		v, err := int32sOf([]string{"KFolds", "NumPermutations", "NumTrees", "the number of threads"},
			[]int{numFolds, opts.NumPermutations, opts.NumTrees, m.numThreads})
		if err != nil {
			return err
		}
		r, err := s.resultsWithProgress(opts.Progress, func(progress C.bart_progress, user unsafe.Pointer, out **C.bart_results) C.bart_status {
			return C.bart_check_homoskedasticity(m.model, table, s.integers(codes), C.int32_t(len(codes)), v[0], v[1], v[2], s.seed(opts.Seed), v[3],
				progress, user, out)
		})
		if err == nil {
			checks = assumptionChecks(r)
		}
		return err
	})
	if err != nil || !opts.Plot {
		return checks, err
	}
	x := slices.Clone(checks.Fitted) // of the residuals that were tested, also when they are out-of-fold ones
	againstResponse := opts.HeteroPlot == "ys"
	if againstResponse {
		for i, e := range checks.Residuals {
			x[i] += e
		}
	}
	if checks.Figure, err = PlotCheckAssumptionHomoskedasticity(x, checks.Residuals, !againstResponse); err != nil {
		return nil, err
	}
	return checks, nil
}

func int32sOf(names []string, values []int) ([]C.int32_t, error) {
	out := make([]C.int32_t, len(values))
	for i, v := range values {
		var err error
		if out[i], err = int32Of(names[i], v); err != nil {
			return nil, err
		}
	}
	return out, nil
}

// IndependenceOptions are the settings of Model.CheckAssumptionIndependence: at least one structure along which the training rows could be dependent (Order,
// Groups, Coordinates), and those of the tests. Start from DefaultIndependenceOptions.
type IndependenceOptions struct {
	// Order has a number per training row, such as a time, for the tests ljung_box, durbin_watson and bart_order; ties keep the order of the rows.
	Order []float64
	// Groups has the name of the group of every training row, for the tests groups and bart_groups; the groups are sorted by the bytes of their names.
	Groups []string
	// Coordinates has a row per training row and a column per dimension, for the tests morans_i and bart_coordinates; scale them first if their
	// units differ.
	Coordinates *Matrix[float64]
	// Tests to run, by R's names; nil for every one that the structures given allow
	Tests []string
	// MaxLag is the largest lag of ljung_box; 0 for the smaller of 10 and a fifth of the rows.
	MaxLag int
	// KNeighbors is the number of nearest neighbours of a row in morans_i (8).
	KNeighbors int
	// NumPermutations of durbin_watson, groups and morans_i, which are cheap (199)
	NumPermutations int
	// BARTPermutations are the permuted fits of each BART test (39), and NumTrees the trees of its models (20).
	BARTPermutations, NumTrees int
	// Seed of the permutations and of the BART tests; nil for a fresh one
	Seed *int32
	// Progress as in Options
	Progress func(share float64) error
}

// DefaultIndependenceOptions returns R's defaults, without a structure.
func DefaultIndependenceOptions() *IndependenceOptions {
	return &IndependenceOptions{KNeighbors: 8, NumPermutations: 199, BARTPermutations: 39, NumTrees: 20}
}

// CheckAssumptionIndependence is R's check_assumption_independence(): tests of whether the noise of different rows is independent, along an order of the rows, groups
// of them or their places. If a test rejects: for groups, fit with ExtendedOptions.RandomIntercepts; for an order or places, add them to the predictors.
// Only for a regression that was fitted in this program, not for one from a file.
func (m *Model) CheckAssumptionIndependence(ctx context.Context, opts *IndependenceOptions) (*AssumptionChecks, error) {
	if opts == nil {
		opts = DefaultIndependenceOptions()
	}
	codes, err := testCodes(opts.Tests)
	if err != nil {
		return nil, err
	}
	var groups []int32
	if opts.Groups != nil {
		names := slices.Clone(opts.Groups)
		slices.Sort(names)
		names = slices.Compact(names)
		groups = make([]int32, len(opts.Groups))
		for i, g := range opts.Groups {
			at, _ := slices.BinarySearch(names, g)
			groups[i] = int32(at)
		}
	}
	var coordinates []float64
	dimensions, places := 0, 0
	if c := opts.Coordinates; c != nil {
		coordinates, dimensions, places = c.Data, c.Cols, c.Rows
		if len(c.Data) != c.Rows*c.Cols {
			return nil, invalid("Coordinates must have Rows x Cols numbers")
		}
	}
	var checks *AssumptionChecks
	err = m.use(ctx, func(s *session) error {
		n := int(C.bart_num_rows(m.model)) // 0 for a model from a file, which the engine refuses with its reason
		for _, given := range []struct {
			what   string
			is     bool
			length int
		}{{"Order", opts.Order != nil, len(opts.Order)}, {"Groups", opts.Groups != nil, len(opts.Groups)}, {"Coordinates", opts.Coordinates != nil, places}} {
			if n > 0 && given.is && given.length != n {
				return invalid("%s must have a value per training row, %d, not %d", given.what, n, given.length)
			}
		}
		v, err := int32sOf([]string{"the number of coordinates", "MaxLag", "KNeighbors", "NumPermutations", "BARTPermutations", "NumTrees", "the number of threads"},
			[]int{dimensions, opts.MaxLag, opts.KNeighbors, opts.NumPermutations, opts.BARTPermutations, opts.NumTrees, m.numThreads})
		if err != nil {
			return err
		}
		r, err := s.resultsWithProgress(opts.Progress, func(progress C.bart_progress, user unsafe.Pointer, out **C.bart_results) C.bart_status {
			return C.bart_check_independence(m.model, s.numbers(opts.Order), s.integers(groups), s.numbers(coordinates), v[0], s.integers(codes),
				C.int32_t(len(codes)), v[1], v[2], v[3], v[4], v[5], s.seed(opts.Seed), v[6], progress, user, out)
		})
		if err == nil {
			checks = assumptionChecks(r)
		}
		return err
	})
	return checks, err
}

// CheckAssumptionErrorNormality is R's check_assumption_error_normality(): the Shapiro-Wilk test of the residuals and the t-test of their mean being zero.
// The figure is the QQ plot of the residuals. Only for a regression that was fitted in this program, not for one from a file.
func (m *Model) CheckAssumptionErrorNormality(opts *NormalityOptions) (*AssumptionChecks, error) {
	r, err := m.results(func(out **C.bart_results) C.bart_status { return C.bart_check_error_normality(m.model, out) })
	if err != nil {
		return nil, err
	}
	checks := assumptionChecks(r)
	if opts == nil || opts.Plot {
		if checks.Figure, err = PlotCheckAssumptionErrorNormality(checks.Residuals); err != nil {
			return nil, err
		}
	}
	return checks, nil
}

// CheckAssumptionErrorNormality is Model.CheckAssumptionErrorNormality of a regression whose sampler does more than the trees. Only for one that was fitted in this program.
func (m *ExtendedModel) CheckAssumptionErrorNormality(opts *NormalityOptions) (*AssumptionChecks, error) {
	trees, err := m.Trees()
	if err != nil {
		return nil, err
	}
	defer trees.Close()
	return trees.CheckAssumptionErrorNormality(opts)
}

func (m *Model) results(f func(out **C.bart_results) C.bart_status) (r Results, err error) {
	err = m.use(context.Background(), func(s *session) error {
		r, err = s.results(f)
		return err
	})
	return r, err
}

// ---- summary(), glance() and tidy()

// SummaryValues are the list that R's summary() returns, whose text Summary of the model gives.
type SummaryValues struct {
	// Version of the engine
	Version string
	// PredType is regression, classification, ordinal or multiclass.
	PredType string
	// RhatOf is what rhat is of: f(x), the largest split R-hat at 50 training rows (NaN for a model from a file); "" for ordinal and multiclass models, which have none.
	RhatOf string
	// Classes and MulticlassMethod (R's name) of a multiclass model
	Classes          []string
	MulticlassMethod string
	// Values are the numbers by R's names: n, p, num_trees, num_burn_in, num_samples, num_chains, thin, time_to_build (seconds), use_missing_data, rhat,
	// sampling_error (that of the mean prediction, as a share of the variance of the response; NaN with one chain, a censored response or a model from a file), k
	// (if it was sampled: mean and 95% interval); regression: sig_sq_est, sigsq_mean
	// (of a heteroskedastic model NaN, and then noise_sd_min, noise_sd_median, noise_sd_max:
	// the smallest, median and largest posterior mean of s(x), the standard deviation of the noise, over the training rows), L1_err,
	// L2_err, rmse, PseudoRsq, normality_p_val, zero_mean_p_val (of a quantile
	// instead of these from L1_err on: quantile, prior_k, check_loss, PseudoR1, share_below);
	// classification: confusion_matrix, misclassification_error. NaN is R's NA. What the model does not know, as one from a file its fit to the training
	// data, is not there.
	Values Results
}

func summaryValues(predType string, values Results, err error) (*SummaryValues, error) {
	if err != nil {
		return nil, err
	}
	rhatOf := map[string]string{"regression": "f(x)", "classification": "f(x)"}[predType]
	return &SummaryValues{Version: EngineVersion(), PredType: predType, RhatOf: rhatOf, Values: values}, nil
}

// SummaryValues returns the list that R's summary() returns, unrounded: the numbers behind SummaryWith. probRuleClass, for a classification, is the probability
// above which the target class is predicted (0.5 in R). With test data, one HeldOutData, the list has the held-out errors too.
func (m *Model) SummaryValues(probRuleClass float64, test ...HeldOutData) (*SummaryValues, error) {
	predType := "regression"
	if m.IsClassification() {
		predType = "classification"
	}
	r, err := m.results(func(out **C.bart_results) C.bart_status {
		return C.bart_summary_values(m.model, C.double(probRuleClass), out)
	})
	if err == nil && len(test) > 0 {
		var errors Results
		errors, err = m.heldOutErrors(test, probRuleClass)
		r = append(r, errors...)
	}
	return summaryValues(predType, r, err)
}

// SummaryValues returns the list that R's summary() returns, unrounded. An ordinal model has misclassification_error, but no rhat.
// With test data, one HeldOutData, the list has the held-out errors too.
func (m *ExtendedModel) SummaryValues(test ...HeldOutData) (*SummaryValues, error) {
	predType := "regression"
	if m.Kind() == KindOrdinal {
		predType = "ordinal"
	} else if m.IsClassification() {
		predType = "classification"
	}
	var r Results
	err := m.use(context.Background(), func(s *session) (err error) {
		r, err = s.results(func(out **C.bart_results) C.bart_status { return C.bart_extended_summary_values(m.model, out) })
		return err
	})
	if err == nil && len(test) > 0 {
		var errors Results
		errors, err = heldOutErrors(test, m.Summary, m.heldOut)
		r = append(r, errors...)
	}
	return summaryValues(predType, r, err)
}

// SummaryValues returns the list that R's summary() returns: n, num_trees, num_burn_in, num_samples, time_to_build and, unless the model is from a file,
// confusion_matrix ((K + 1) x (K + 1)). With test data, one HeldOutData, it has the held-out errors too.
func (m *MulticlassModel) SummaryValues(test ...HeldOutData) (*SummaryValues, error) {
	var r Results
	err := m.use(context.Background(), func(s *session) (err error) {
		r, err = s.results(func(out **C.bart_results) C.bart_status { return C.bart_multiclass_summary_values(m.model, out) })
		return err
	})
	if err == nil && len(test) > 0 {
		var errors Results
		errors, err = heldOutErrors(test, m.Summary, m.heldOut)
		r = append(r, errors...)
	}
	v, err := summaryValues("multiclass", r, err)
	if err == nil {
		v.Classes = m.ClassLabels()
		v.MulticlassMethod = map[MulticlassMethod]string{Sequential: "sequential", ProbitIndependent: "probit_independent", Probit: "probit", Logit: "logit"}[m.Method()]
	}
	return v, err
}

// Glance is the size, fit and convergence of a model in one row, R's generics::glance(). NaN stands for what does not apply or is not known, as the fit to
// the training data of a model from a file.
type Glance struct {
	// PredType is regression, classification or ordinal.
	PredType string
	// NObs is the number of training rows; 0 if it is not known, for a model from a file.
	NObs                                           int
	NumPredictors, NumTrees, NumSamples, NumChains int
	// Rhat is the largest split R-hat of f(x) at 50 training rows; NaN for a model from a file.
	Rhat float64
	// Sigma, RMSE and RSquared are of a regression: the square root of the posterior mean of sigma^2 (NaN of a heteroskedastic model), the in-sample error and the
	// pseudo-R^2.
	Sigma, RMSE, RSquared float64
	// Quantile, CheckLoss and PseudoR1 are of a model of a quantile (Options.Quantile), of which the three above are NaN: that quantile and the in-sample errors.
	Quantile, CheckLoss, PseudoR1 float64
	// NoiseSdMin, NoiseSdMedian and NoiseSdMax are of a heteroskedastic model: the smallest, median and largest posterior mean of s(x), the standard deviation of
	// the noise, over the training rows.
	NoiseSdMin, NoiseSdMedian, NoiseSdMax float64
	// MisclassificationError is the in-sample share of errors of a classification or an ordinal model.
	MisclassificationError float64
}

func (v *SummaryValues) glance() *Glance {
	number := func(name string) float64 {
		if x := v.Values.Values(name); len(x) > 0 {
			return x[0]
		}
		return math.NaN()
	}
	g := &Glance{PredType: v.PredType, NumPredictors: int(number("p")), NumTrees: int(number("num_trees")), NumSamples: int(number("num_samples")),
		NumChains: int(number("num_chains")), Rhat: number("rhat"), Sigma: math.NaN(), RMSE: number("rmse"), RSquared: number("PseudoRsq"),
		Quantile: number("quantile"), CheckLoss: number("check_loss"), PseudoR1: number("PseudoR1"),
		NoiseSdMin: number("noise_sd_min"), NoiseSdMedian: number("noise_sd_median"), NoiseSdMax: number("noise_sd_max"), MisclassificationError: number("misclassification_error")}
	if n := number("n"); !math.IsNaN(n) {
		g.NObs = int(n)
	}
	if v.PredType == "regression" && math.IsNaN(g.Quantile) {
		g.Sigma = math.Sqrt(number("sigsq_mean"))
	}
	return g
}

// Glance returns the size, fit and convergence of the model in one row (R's generics::glance()).
func (m *Model) Glance() (*Glance, error) {
	v, err := m.SummaryValues(0.5)
	if err != nil {
		return nil, err
	}
	return v.glance(), nil
}

// Glance returns the size, fit and convergence of the model in one row (R's generics::glance()). Tidy is that of the Trees.
func (m *ExtendedModel) Glance() (*Glance, error) {
	v, err := m.SummaryValues()
	if err != nil {
		return nil, err
	}
	return v.glance(), nil
}

// A FeatureUse is how much the trees of a model use a feature, a row of Model.Tidy.
type FeatureUse struct {
	Term string
	// InclusionProportion is the feature's share of the splits, or of the trees that split on a feature.
	InclusionProportion float64
	// Count of the splits, or the trees, over all draws
	Count int
}

// Tidy returns how much the trees use every feature, the most used first (R's generics::tidy()), by the splits or, with
// CountTrees, by the trees that split on it.
func (m *Model) Tidy(countType CountType) ([]FeatureUse, error) {
	shares, err := m.GetVarPropsOverChain(countType)
	if err != nil {
		return nil, err
	}
	c, err := m.GetVarCountsOverChain(countType)
	if err != nil {
		return nil, err
	}
	rows := make([]FeatureUse, len(shares))
	for j, name := range m.FeatureNames() {
		rows[j] = FeatureUse{Term: name, InclusionProportion: shares[j]}
		for g := range c.Rows {
			rows[j].Count += int(c.At(g, j))
		}
	}
	// ties stay in the order of the features
	slices.SortStableFunc(rows, func(a, b FeatureUse) int { return cmp.Compare(b.InclusionProportion, a.InclusionProportion) })
	return rows, nil
}

// ---- tidy() and augment() of a causal model

// An AverageEffect is an average causal effect, a row of WrapperModel.Tidy and BCFModel.Tidy.
type AverageEffect struct {
	// Term is ATE, ATT or ATC.
	Term string
	// Estimate and StdError are the posterior mean and standard deviation, ConfLow and ConfHigh the ends of the credible interval.
	Estimate, StdError, ConfLow, ConfHigh float64
	// N is the number of units averaged.
	N int
}

func (m *WrapperModel) requireCausal() error {
	if kind := m.Kind(); kind != KindCausal && kind != 0 { // 0: the model is closed, which the next call says
		return invalid("only a causal model has average effects; this one is of kind %s", kind)
	}
	return nil
}

// Tidy returns the average effects ATE, ATT and ATC of a causal model with credible intervals of the probability confLevel (R's tidy()).
func (m *WrapperModel) Tidy(confLevel float64) ([]AverageEffect, error) {
	if err := m.requireCausal(); err != nil {
		return nil, err
	}
	summary, err := m.SummaryValues()
	if err != nil {
		return nil, err
	}
	return averageEffects(summary, confLevel)
}

// Tidy returns the average effects ATE, ATT and ATC with credible intervals of the probability confLevel, as R's tidy() of a causal model with method =
// "bcf". Only for a model that was fitted in this program: a file holds the draws of the ATE only (SummaryValues).
func (m *BCFModel) Tidy(confLevel float64) ([]AverageEffect, error) {
	summary, err := m.SummaryValues()
	if err != nil {
		return nil, err
	}
	return averageEffects(summary, confLevel)
}

func averageEffects(summary Results, confLevel float64) ([]AverageEffect, error) {
	if summary.Get("att_draws") == nil {
		return nil, invalid("Tidy needs a model that was fitted in this program: a file does not hold the draws of its average effects")
	}
	n := summary.Values("num_averaged")
	// a causal forest's ate_draws are over all units; those of the average that leaves flagged units out, as the others do, have their own name
	ate := "ate_draws"
	if summary.Get("averaged_ate_draws") != nil {
		ate = "averaged_ate_draws"
	}
	draws := [][]float64{summary.Values(ate), summary.Values("att_draws"), summary.Values("atc_draws")}
	numDraws := len(draws[0])
	rows, v := make([]float64, 0, 3*numDraws), make([]float64, 12)
	for g := range numDraws {
		rows = append(rows, draws[0][g], draws[1][g], draws[2][g])
	}
	err := run(context.Background(), func(s *session) error {
		return s.check(C.bart_summarize_draws(s.numbers(rows), 3, C.int32_t(numDraws), C.double(confLevel), s.numbers(v)))
	})
	if err != nil {
		return nil, err
	}
	effects := make([]AverageEffect, 3)
	for i, term := range []string{"ATE", "ATT", "ATC"} {
		effects[i] = AverageEffect{Term: term, Estimate: v[i], StdError: v[3+i], ConfLow: v[6+i], ConfHigh: v[9+i], N: int(n[i])}
	}
	return effects, nil
}

// A UnitEffect is what a causal model says of a training row, a row of WrapperModel.Augment and BCFModel.Augment: the columns that R's augment() adds.
type UnitEffect struct {
	Treatment float64
	// Fitted is the mean response under this treatment, Mu0 that without the treatment and Mu1 that with it.
	Fitted, Mu0, Mu1 float64
	// CATE, CATESD, CATELower and CATEUpper are the posterior mean and standard deviation and the credible interval of the unit's effect.
	CATE, CATESD, CATELower, CATEUpper float64
	// Flagged reports whether the overlap rule flags the unit.
	Flagged bool
}

// Augment returns what R's augment() of a causal model adds to the covariates, a row per training row. treatment is that which the model was fitted to, as
// it does not keep it. Only for a model that was fitted in this program, not for one from a file.
func (m *WrapperModel) Augment(treatment []float64) ([]UnitEffect, error) {
	if err := m.requireCausal(); err != nil {
		return nil, err
	}
	fit, err := m.FitResults()
	if err != nil {
		return nil, err
	}
	return unitEffects(fit, treatment)
}

// Augment returns what R's augment() of a causal model with method = "bcf" adds to the covariates, as WrapperModel.Augment.
func (m *BCFModel) Augment(treatment []float64) ([]UnitEffect, error) {
	fit, err := m.FitResults()
	if err != nil {
		return nil, err
	}
	return unitEffects(fit, treatment)
}

func unitEffects(fit Results, treatment []float64) ([]UnitEffect, error) {
	mu0, mu1 := fit.Values("mu_0"), fit.Values("mu_1")
	if len(mu0) == 0 {
		return nil, invalid("Augment needs a model that was fitted in this program: one from a file does not know its training rows")
	}
	if len(treatment) != len(mu0) {
		return nil, invalid("the treatment has %d values, the training data %d rows", len(treatment), len(mu0))
	}
	cate, sd, lower, upper := fit.Values("cate_mean"), fit.Values("cate_sd"), fit.Values("cate_lower"), fit.Values("cate_upper")
	flagged := fit.Values("flagged")
	rows := make([]UnitEffect, len(mu0))
	for i := range rows {
		rows[i] = UnitEffect{Treatment: treatment[i], Fitted: mu0[i], Mu0: mu0[i], Mu1: mu1[i], CATE: cate[i], CATESD: sd[i], CATELower: lower[i],
			CATEUpper: upper[i], Flagged: flagged[i] != 0}
		if treatment[i] == 1 {
			rows[i].Fitted = mu1[i]
		}
	}
	return rows, nil
}

// BartMachineBuildInfo returns how the engine was built (what R's bart_machine_build_info() gives of it): version, compiler, openmp (true or false), kernels (the
// vectorized version of the inner loops in use on this processor) and fast_math (always false).
func BartMachineBuildInfo() (map[string]string, error) {
	info := map[string]string{}
	err := run(context.Background(), func(s *session) error {
		text, err := s.text(func(buffer *C.char, size *C.size_t) C.bart_status { return C.bart_build_info(buffer, size) })
		for _, line := range strings.Split(strings.TrimSpace(text), "\n") {
			if name, value, ok := strings.Cut(line, "="); ok {
				info[name] = value
			}
		}
		return err
	})
	return info, err
}

// SetBartMachineGpu chooses whether predictions, posterior draws and credible intervals are computed on a GPU, for all models of the process (R's
// set_bart_machine_gpu()): "auto" for the best one there is, "nvidia", "amd", "intel", "apple", or "off", with which a process starts. It needs the GPU library, whose
// path is the environment variable BARTMACHINE_GPU_LIBRARY. The CPU does the work whenever a GPU cannot: BartMachineGpuStatus says why.
func SetBartMachineGpu(gpu string) error {
	return run(context.Background(), func(s *session) error {
		choice := C.CString(gpu)
		s.cleanups = append(s.cleanups, func() { C.free(unsafe.Pointer(choice)) })
		return s.check(C.bart_set_gpu(choice))
	})
}

// BartMachineGpuStatus returns the GPU that predicted last, or CPU and why; before the first prediction, what would be used (R's bart_machine_gpu_status()).
func BartMachineGpuStatus() (string, error) {
	var status string
	err := run(context.Background(), func(s *session) (err error) {
		status, err = s.text(func(buffer *C.char, size *C.size_t) C.bart_status { return C.bart_gpu_status(buffer, size) })
		return err
	})
	return status, err
}

// A GpuDevice is a GPU that predictions can use.
type GpuDevice struct {
	Name string
	// Vendor is nvidia, amd, intel, apple or other.
	Vendor string
	// Backend is the interface that it is used through, such as cuda.
	Backend string
	// Precision is double or single.
	Precision string
	// Integrated: it is part of the processor, which "auto" leaves out.
	Integrated bool
	// Memory in bytes.
	Memory int64
}

// BartMachineGpuDevices returns the GPUs of this computer, best first (R's bart_machine_gpu_devices()); none without the GPU library.
func BartMachineGpuDevices() ([]GpuDevice, error) {
	var devices []GpuDevice
	err := run(context.Background(), func(s *session) error {
		text, err := s.text(func(buffer *C.char, size *C.size_t) C.bart_status { return C.bart_gpu_devices(buffer, size) })
		for _, line := range strings.Split(text, "\n") {
			if v := strings.Split(line, "\t"); len(v) == 6 {
				memory, _ := strconv.ParseInt(v[5], 10, 64)
				devices = append(devices, GpuDevice{v[0], v[1], v[2], v[3], v[4] == "true", memory})
			}
		}
		return err
	})
	return devices, err
}
