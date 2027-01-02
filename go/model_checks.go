package bartmachine

// R's checks of fitted models (bartMachine 2.4.0): check_calibration() and its relatives. The engine makes every number, text and figure.

// #include <stdlib.h>
// #include "bridge.h"
import "C"

import (
	"context"
	"math"
	"runtime"
	"slices"
	"strings"
	"unsafe"
)

// ---- The options

// CalibrationOptions are the settings of CheckCalibration. Start from DefaultCalibrationOptions.
type CalibrationOptions struct {
	// NewData are data that the model was not fitted to, with NewY (numbers) or NewLabels (of a classification, ordinal or multiclass model). nil: each fold
	// of the training data is predicted by a model of the others.
	NewData   *Table
	NewY      []float64
	NewLabels []string
	// NewExposure (count models): the exposure of every row of NewData, or one for all; nil: 1
	NewExposure []float64
	// NewYUpper (models with censored responses): the upper ends of NewY, infinite for a right-censored one; nil: all are observed
	NewYUpper []float64
	// KFolds is the number of folds (5); math.Inf(1) for leave-one-out.
	KFolds float64
	// FoldsVec, in the place of random folds: the fold of every training row, any numbers, equal for the rows of a fold
	FoldsVec []int32
	// NumBins is the number of bins of the histogram, or of the probabilities (10).
	NumBins int
	// NumGroups is the number of groups by the size of the prediction, for the coverage in each (4); not of classes.
	NumGroups int
	// CoverageLevel is the level of the prediction intervals whose coverage is given by group (0.9).
	CoverageLevel float64
	// ConfLevel of the intervals (0.95)
	ConfLevel float64
	// Seed of what is random; nil for a fresh one
	Seed *int32
	// Plot says whether to draw R's figure, a member of the result (true, as in R).
	Plot bool
	// Progress, if not nil, is told the share done, from 0 to 1; an error of its stops the call, which returns it. It takes the place of R's verbose.
	Progress func(share float64) error
}

// DefaultCalibrationOptions returns R's defaults.
func DefaultCalibrationOptions() *CalibrationOptions {
	return &CalibrationOptions{KFolds: 5, NumBins: 10, NumGroups: 4, CoverageLevel: 0.9, ConfLevel: 0.95, Plot: true}
}

// LogPredictiveDensityOptions are the settings of LogPredictiveDensity. Start from DefaultLogPredictiveDensityOptions. The fields are those of
// CalibrationOptions.
type LogPredictiveDensityOptions struct {
	NewData                *Table
	NewY                   []float64
	NewLabels              []string
	NewExposure, NewYUpper []float64
	KFolds                 float64
	FoldsVec               []int32
	Seed                   *int32
	Progress               func(share float64) error
}

// DefaultLogPredictiveDensityOptions returns R's defaults.
func DefaultLogPredictiveDensityOptions() *LogPredictiveDensityOptions {
	return &LogPredictiveDensityOptions{KFolds: 5}
}

// A Statistic of the responses for CheckPosteriorPredictive: one of R's, or a function of yours.
type Statistic struct {
	// Statistic is R's name: mean, variance, skewness, min, max or share_zeros. It is ignored if there is a Function.
	Statistic string
	// Function is called with the responses, and with every simulated set of them. It must not keep or change them, nor return NaN.
	Function func(y []float64) float64
	// Name in the results; "" for R's choice
	Name string
}

// PosteriorPredictiveOptions are the settings of CheckPosteriorPredictive. Start from DefaultPosteriorPredictiveOptions.
type PosteriorPredictiveOptions struct {
	// Statistics to compute of the responses and of every simulated set; nil for R's choice
	Statistics []Statistic
	// Predictions is in_sample (the default) or out_of_fold: the sets are then simulated by the models of a cross-validation.
	Predictions string
	// KFolds, FoldsVec, Seed, ConfLevel, Plot and Progress are as those of CalibrationOptions.
	KFolds   float64
	FoldsVec []int32
	// NumDraws is the number of simulated sets (1000).
	NumDraws  int
	ConfLevel float64
	Seed      *int32
	Plot      bool
	Progress  func(share float64) error
}

// DefaultPosteriorPredictiveOptions returns R's defaults.
func DefaultPosteriorPredictiveOptions() *PosteriorPredictiveOptions {
	return &PosteriorPredictiveOptions{Predictions: "in_sample", KFolds: 5, NumDraws: 1000, ConfLevel: 0.95, Plot: true}
}

// SurvivalPredictionsOptions are the settings of CheckSurvivalPredictions. Start from DefaultSurvivalPredictionsOptions.
type SurvivalPredictionsOptions struct {
	// NewData are data that the model was not fitted to, with NewTime (of the event or the censoring) and NewEvent (1, or 0 for a censored one). nil: each
	// fold of the training data is predicted by a model of the others.
	NewData  *Table
	NewTime  []float64
	NewEvent []int32
	// Times at which to compare, increasing; nil: chosen from the data
	Times []float64
	// NumGroups is the number of groups of the predicted risk (3).
	NumGroups int
	// LogScale: a regression with censored responses is of the logarithm of the time (true).
	LogScale bool
	// KFolds, FoldsVec, ConfLevel, Seed, Plot and Progress are as those of CalibrationOptions.
	KFolds    float64
	FoldsVec  []int32
	ConfLevel float64
	Seed      *int32
	Plot      bool
	Progress  func(share float64) error
}

// DefaultSurvivalPredictionsOptions returns R's defaults.
func DefaultSurvivalPredictionsOptions() *SurvivalPredictionsOptions {
	return &SurvivalPredictionsOptions{NumGroups: 3, LogScale: true, KFolds: 5, ConfLevel: 0.95, Plot: true}
}

// CausalAssumptionsOptions are the settings of CheckCausalAssumptions. Start from DefaultCausalAssumptionsOptions.
type CausalAssumptionsOptions struct {
	// Estimand is ATE (the default), ATT or ATC: whose average effect.
	Estimand string
	// Propensity is "" (the default: scores predicted by cross-validation, or those that the model was given) or model (those of its own propensity forest).
	Propensity string
	// PropensityScores, if not nil, are the scores to check, one per training row, above 0 and below 1.
	PropensityScores []float64
	// ConfLevel of the intervals; NaN (the default) for that of the model
	ConfLevel float64
	// KFolds, FoldsVec, Seed, Plot and Progress are as those of CalibrationOptions.
	KFolds   float64
	FoldsVec []int32
	Seed     *int32
	Plot     bool
	Progress func(share float64) error
}

// DefaultCausalAssumptionsOptions returns R's defaults.
func DefaultCausalAssumptionsOptions() *CausalAssumptionsOptions {
	return &CausalAssumptionsOptions{Estimand: "ATE", ConfLevel: math.NaN(), KFolds: 5, Plot: true}
}

// SystematicErrorRegionsOptions are the settings of CheckSystematicErrorRegions. Start from DefaultSystematicErrorRegionsOptions.
type SystematicErrorRegionsOptions struct {
	// NewData, NewY, NewLabels and NewExposure are as those of CalibrationOptions.
	NewData     *Table
	NewY        []float64
	NewLabels   []string
	NewExposure []float64
	// SearchIn has other columns to search in than those of the model, a row per record.
	SearchIn *Table
	// MaxDepth of the tree of regions (2)
	MaxDepth int
	// MinSize is the fewest records of a region; 0 (the default) for the larger of 10 and 5% of the records.
	MinSize int
	// NumSignFlips is the number of random sign flips of the errors for the p-values (199).
	NumSignFlips int
	// KFolds, FoldsVec, ConfLevel, Seed, Plot and Progress are as those of CalibrationOptions.
	KFolds    float64
	FoldsVec  []int32
	ConfLevel float64
	Seed      *int32
	Plot      bool
	Progress  func(share float64) error
}

// DefaultSystematicErrorRegionsOptions returns R's defaults.
func DefaultSystematicErrorRegionsOptions() *SystematicErrorRegionsOptions {
	return &SystematicErrorRegionsOptions{MaxDepth: 2, NumSignFlips: 199, KFolds: 5, ConfLevel: 0.95, Plot: true}
}

// ExtrapolationOptions are the settings of CheckExtrapolation.
type ExtrapolationOptions struct {
	// Plot says whether to draw R's figure, a member of the result (true, as in R).
	Plot bool
}

// DefaultExtrapolationOptions returns R's default.
func DefaultExtrapolationOptions() *ExtrapolationOptions { return &ExtrapolationOptions{Plot: true} }

// ---- The results

// checkResults are the results of the engine, which the texts and the figures are made of. The garbage collector frees them.
type checkResults struct {
	results *C.bart_results
}

func newCheckResults(r *C.bart_results) *checkResults {
	c := &checkResults{results: r}
	runtime.AddCleanup(c, func(r *C.bart_results) { C.bart_results_free(r) }, r)
	return c
}

// Text returns what R prints of the results, with so many significant digits; 0 for R's default.
func (c *checkResults) Text(digits int) (text string, err error) {
	defer runtime.KeepAlive(c)
	d, err := int32Of("digits", digits)
	if err != nil {
		return "", err
	}
	err = run(context.Background(), func(s *session) error {
		text, err = s.text(func(buffer *C.char, size *C.size_t) C.bart_status {
			return C.bart_check_text(c.results, d, buffer, size)
		})
		return err
	})
	return text, err
}

// String returns what R prints of the results.
func (c *checkResults) String() string {
	text, err := c.Text(0)
	if err != nil {
		return err.Error()
	}
	return strings.TrimRight(text, "\n")
}

func (c *checkResults) figure(which int) (*Figure, error) {
	defer runtime.KeepAlive(c)
	return newFigure(func(s *session, out **C.bart_figure) error {
		return s.check(C.bart_plot_check(c.results, C.int32_t(which), out))
	})
}

func (c *checkResults) place(name string) (i C.int32_t, found bool) {
	for i := range C.bart_results_count(c.results) {
		if C.GoString(C.bart_results_name(c.results, i)) == name {
			return i, true
		}
	}
	return 0, false
}

// numbers copies the numbers of this name; nil if there are none.
func (c *checkResults) numbers(name string) []float64 {
	i, found := c.place(name)
	if !found {
		return nil
	}
	n := int(C.bart_results_length(c.results, i))
	if n == 0 {
		return nil
	}
	return slices.Clone(unsafe.Slice((*float64)(unsafe.Pointer(C.bart_results_values(c.results, i))), n))
}

func (c *checkResults) integers(name string) []int {
	var out []int
	for _, v := range c.numbers(name) {
		out = append(out, int(v))
	}
	return out
}

func (c *checkResults) texts(name string) []string {
	i, found := c.place(name)
	if !found {
		return nil
	}
	var out []string
	for j := range C.bart_results_num_texts(c.results, i) {
		out = append(out, C.GoString(C.bart_results_text(c.results, i, j)))
	}
	return out
}

func (c *checkResults) title() string { return strings.Join(c.texts("title"), "\n") }

// matrix copies a matrix; nil if there is none.
func (c *checkResults) matrix(name string) *Matrix[float64] {
	i, found := c.place(name)
	if !found {
		return nil
	}
	return &Matrix[float64]{Rows: int(C.bart_results_dim(c.results, i, 0)), Cols: int(C.bart_results_dim(c.results, i, 1)), Data: c.numbers(name)}
}

// CalibrationTests are the tests of a calibration, a row per test and, of classes, level.
type CalibrationTests struct {
	// Level is the class of the test; nil without classes.
	Level []string
	// Test is location, spread and, without classes, skewness, omnibus and coverage (by the size of the prediction).
	Test      []string
	Statistic []float64
	// DF are the degrees of freedom, NaN where the test has none.
	DF []float64
	// PValue: a small one speaks against the calibration.
	PValue []float64
	N      []int
}

// CalibrationBins are the predicted probabilities in bins, with the share observed and its interval.
type CalibrationBins struct {
	Level                             []string
	Predicted, Observed, Lower, Upper []float64
	N                                 []int
}

// CalibrationHistogram is that of CalibrationCheck.Pit, with the interval of a bar of a calibrated model.
type CalibrationHistogram struct {
	From, To, Density, Lower, Upper []float64
}

// CalibrationCoverage is the share of the responses in the central prediction intervals of the levels 0.01 to 0.99.
type CalibrationCoverage struct {
	Level, Coverage, Lower, Upper []float64
}

// CoverageByPrediction is the share of the responses in the prediction intervals of one level, by the size of the held-out prediction, which is from From to To: a row per group.
type CoverageByPrediction struct {
	From, To               []float64
	N                      []int
	Coverage, Lower, Upper []float64
}

// CalibrationCheck is what CheckCalibration finds. Printed, it is what R prints, as all results of these checks.
type CalibrationCheck struct {
	*checkResults
	Table CalibrationTests
	// Of classes: Bins, CalibrationError (the mean distance of predicted and observed shares, per level in Table) and PHat, the predicted probabilities,
	// records x Levels. nil for others.
	Bins             *CalibrationBins
	CalibrationError []float64
	PHat             *Matrix[float64]
	Levels           []string
	// Without classes: Pit, the probability integral transform of every response, uniform for a calibrated model, with its Histogram, and the Coverage, also that of the
	// intervals of the option CoverageLevel by the size of the prediction. nil for classes.
	Pit                  []float64
	Histogram            *CalibrationHistogram
	Coverage             *CalibrationCoverage
	CoverageByPrediction *CoverageByPrediction
	// Folds has the fold of every training row, from 1 as in R; nil with new data.
	Folds []int
	// Figure is R's plot, unless the option Plot is false.
	Figure *Figure
}

// LogDensityTable is a table of one row.
type LogDensityTable struct {
	// LogDensity is the sum over the records, SE its standard error.
	LogDensity, SE, Mean []float64
	N                    []int
}

// LogPredictiveDensity compares models of the same data: a larger one is better.
type LogPredictiveDensity struct {
	*checkResults
	Table LogDensityTable
	// Pointwise is the log density of every record.
	Pointwise []float64
	// Folds has the fold of every training row, from 1 as in R; nil with new data.
	Folds []int
}

// PosteriorPredictiveTable has a row per statistic: that of the responses, and the mean and the interval of those of the simulated sets.
type PosteriorPredictiveTable struct {
	Statistic                            []string
	Observed, Mean, Lower, Upper, PValue []float64
	NumDraws                             []int
}

// PosteriorPredictiveCheck is what CheckPosteriorPredictive finds.
type PosteriorPredictiveCheck struct {
	*checkResults
	Table PosteriorPredictiveTable
	// Replicated are the statistics of the simulated sets, sets x statistics.
	Replicated *Matrix[float64]
	// Figure is R's plot, unless the option Plot is false.
	Figure *Figure
}

// SurvivalSummary has measures of the predictions as a whole.
type SurvivalSummary struct {
	Measure                []string
	Estimate, Lower, Upper []float64
}

// RiskGroups are the observed and the expected events by predicted risk.
type RiskGroups struct {
	Group                                 []string
	N                                     []int
	Observed, Expected, Statistic, PValue []float64
}

// SurvivalBrier is the Brier score by time, beside that of the Kaplan-Meier curve.
type SurvivalBrier struct {
	Time, Brier, BrierKm, ScaledBrier []float64
}

// SurvivalCurves are the predicted and the observed (Kaplan-Meier) survival of every risk group by time.
type SurvivalCurves struct {
	Group                                   []string
	Time, Predicted, Observed, Lower, Upper []float64
	AtRisk                                  []int
}

// SurvivalPredictionsCheck is what CheckSurvivalPredictions finds.
type SurvivalPredictionsCheck struct {
	*checkResults
	Title      string
	Summary    SurvivalSummary
	RiskGroups RiskGroups
	Brier      SurvivalBrier
	Curves     SurvivalCurves
	// Survival is the predicted survival, subjects x times of Brier.
	Survival *Matrix[float64]
	// Folds has the fold of every training row, from 1 as in R; nil with new data.
	Folds []int
	// Figures are R's plots, unless the option Plot is false.
	Figures *SurvivalPredictionsFigures
}

// SurvivalPredictionsFigures are the Brier score by time, and the predicted and the observed survival of the risk groups.
type SurvivalPredictionsFigures struct{ Brier, RiskGroups *Figure }

// CausalOverlap describes the propensity scores of the arms.
type CausalOverlap struct {
	Arm                          []string
	N                            []int
	EffectiveN, Min, Median, Max []float64
	Outside, Flagged             []int
}

// CausalBalance is the balance of the covariates between the arms, before and after weighting.
type CausalBalance struct {
	Covariate                                                                                      []string
	MeanTreated, MeanControl, Difference, WeightedDifference, VarianceRatio, WeightedVarianceRatio []float64
}

// CausalSensitivity says how strong an unobserved confounder would have to be to change the conclusion.
type CausalSensitivity struct {
	Estimand                                                                               []string
	Estimate, Lower, Upper, BiasEstimate, BiasInterval, StrengthEstimate, StrengthInterval []float64
}

// CausalBenchmarks have the bias that leaving out an observed covariate as strong as each would give.
type CausalBenchmarks struct {
	Covariate                []string
	Difference, Effect, Bias []float64
}

// CausalAssumptionsCheck is what CheckCausalAssumptions finds.
type CausalAssumptionsCheck struct {
	*checkResults
	Title       string
	Overlap     CausalOverlap
	Balance     CausalBalance
	Sensitivity CausalSensitivity
	Benchmarks  CausalBenchmarks
	// Propensity and Weights are those of every unit.
	Propensity, Weights []float64
	// Figures are R's plots, unless the option Plot is false.
	Figures *CausalAssumptionsFigures
}

// CausalAssumptionsFigures are R's three plots of a CausalAssumptionsCheck.
type CausalAssumptionsFigures struct{ Overlap, Balance, Sensitivity *Figure }

// ErrorRegionsTable has the regions, and the errors in them.
type ErrorRegionsTable struct {
	Region                                                 []string
	N                                                      []int
	MeanError, Lower, Upper, Statistic, PValue, ShareOfMSE []float64
}

// SystematicErrorRegions are regions of the data where the model errs in one direction.
type SystematicErrorRegions struct {
	*checkResults
	Table ErrorRegionsTable
	// Errors are those of every record.
	Errors []float64
	// RegionOfRecord is the row of Table, from 1 as in R, that every record is in.
	RegionOfRecord []int
	// Folds has the fold of every training row, from 1 as in R; nil with new data.
	Folds []int
	// Figure is R's plot, unless the option Plot is false.
	Figure *Figure
}

// ExtrapolationTable has a row per new row.
type ExtrapolationTable struct {
	Dissimilarity []float64
	// Flagged says whether Dissimilarity is above the threshold; nil if that is not known.
	Flagged []*bool
	// Nearest is the most similar training row, from 0 (R counts from 1, and so does the text).
	Nearest []int
	// Outside has the columns whose values are outside of those of the training data, with ", " between them.
	Outside []string
}

// ExtrapolationCheck is what CheckExtrapolation finds: new rows that are unlike the training data.
type ExtrapolationCheck struct {
	*checkResults
	Table ExtrapolationTable
	// Threshold is the dissimilarity above which a row is flagged.
	Threshold float64
	// Training is the dissimilarity of every training row.
	Training []float64
	// Weights say how much each of the Features counts.
	Features []string
	Weights  []float64
	// Figure is R's plot, unless the option Plot is false.
	Figure *Figure
}

// ---- The figures of results that one has already

// PlotCheckCalibration draws the histogram and the coverage of a calibration, or the predicted against the observed shares of classes.
func PlotCheckCalibration(check *CalibrationCheck) (*Figure, error) { return check.figure(0) }

// PlotCheckPosteriorPredictive draws the statistics of the simulated sets with those of the responses.
func PlotCheckPosteriorPredictive(check *PosteriorPredictiveCheck) (*Figure, error) {
	return check.figure(0)
}

// PlotCheckSystematicErrorRegions draws the mean error of every region with its interval.
func PlotCheckSystematicErrorRegions(check *SystematicErrorRegions) (*Figure, error) {
	return check.figure(0)
}

// PlotCheckExtrapolation draws the dissimilarity of the training rows and of the new ones.
func PlotCheckExtrapolation(check *ExtrapolationCheck) (*Figure, error) { return check.figure(0) }

// PlotCheckSurvivalPredictions draws the Brier score by time and the curves of the risk groups.
func PlotCheckSurvivalPredictions(check *SurvivalPredictionsCheck) (*SurvivalPredictionsFigures, error) {
	f := &SurvivalPredictionsFigures{}
	return f, check.draw(&f.Brier, &f.RiskGroups)
}

// PlotCheckCausalAssumptions draws the overlap, the balance and the sensitivity of a causal model.
func PlotCheckCausalAssumptions(check *CausalAssumptionsCheck) (*CausalAssumptionsFigures, error) {
	f := &CausalAssumptionsFigures{}
	return f, check.draw(&f.Overlap, &f.Balance, &f.Sensitivity)
}

func (c *checkResults) draw(figures ...**Figure) (err error) {
	for which, figure := range figures {
		if *figure, err = c.figure(which); err != nil {
			return err
		}
	}
	return nil
}

// ---- The calls

// A checkedModel is a model of any kind that a check can be asked of.
type checkedModel interface {
	use(ctx context.Context, f func(s *session) error) error
	// checked returns what the model is for the engine, where it is, and its threads. It is called while the model is open.
	checked() (kind C.int32_t, model unsafe.Pointer, threads int)
	// checkedClasses are the names of the classes in the order of their codes from 0; nil if there are none.
	checkedClasses() []string
}

func (m *Model) checked() (C.int32_t, unsafe.Pointer, int) {
	return C.BART_OF_MODEL, unsafe.Pointer(m.model), m.numThreads
}
func (m *Model) checkedClasses() []string {
	if other, target, known := m.Classes(); known {
		return []string{other, target}
	}
	return nil
}
func (m *ExtendedModel) checked() (C.int32_t, unsafe.Pointer, int) {
	return C.BART_OF_EXTENDED, unsafe.Pointer(m.model), m.numThreads
}
func (m *ExtendedModel) checkedClasses() []string { return m.Classes() }
func (m *MulticlassModel) checked() (C.int32_t, unsafe.Pointer, int) {
	return C.BART_OF_MULTICLASS, unsafe.Pointer(m.model), m.numThreads
}
func (m *MulticlassModel) checkedClasses() []string { return m.ClassLabels() }
func (m *WrapperModel) checked() (C.int32_t, unsafe.Pointer, int) {
	return C.BART_OF_WRAPPER, unsafe.Pointer(m.model), m.numThreads
}
func (m *WrapperModel) checkedClasses() []string { return nil }
func (m *BCFModel) checked() (C.int32_t, unsafe.Pointer, int) {
	return C.BART_OF_BCF, unsafe.Pointer(m.model), m.numThreads
}
func (m *BCFModel) checkedClasses() []string { return nil }

// newResponses are the responses of new data as the engine takes them: the places of the labels among the classes, or numbers.
func newResponses(m checkedModel, y []float64, labels []string) ([]float64, error) {
	classes := m.checkedClasses()
	if labels == nil {
		if y != nil && len(classes) > 0 {
			return nil, invalid("the model has classes: give NewLabels and not NewY")
		}
		return y, nil // a classification without the names of its classes (a file of version 1 or 2) takes 1 and 0
	}
	if y != nil {
		return nil, invalid("give NewY or NewLabels, not both")
	}
	if len(classes) == 0 {
		return nil, invalid("the model has no names of classes: give NewY and not NewLabels")
	}
	codes := make([]float64, len(labels))
	var unknown []string
	for i, label := range labels {
		k := slices.Index(classes, label)
		if k < 0 && !slices.Contains(unknown, label) {
			unknown = append(unknown, label)
		}
		codes[i] = float64(k)
	}
	if len(unknown) > 0 {
		return nil, invalid("new_y has levels the model was not trained on: %s.", strings.Join(unknown, ", "))
	}
	return codes, nil
}

// optionalNames are the texts of C, NULL for "".
func (s *session) optionalNames(names []string) **C.char {
	first := s.names(names)
	for i, name := range names {
		if name == "" {
			unsafe.Slice(first, len(names))[i] = nil // the session frees the empty text
		}
	}
	return first
}

// A checkCall is what the checks have in common.
type checkCall struct {
	function func(kind C.int32_t, model unsafe.Pointer, training *C.bart_table, o *C.bart_check_options, threads C.int32_t, progress C.bart_progress, user unsafe.Pointer, out **C.bart_results) C.bart_status
	training *Table
	kFolds   float64
	foldsVec []int32
	seed     *int32
	progress func(share float64) error
	// set gives the engine the arguments that only this check has.
	set func(s *session, o *C.bart_check_options) error
}

// lengthOf is the length of an array, as C takes it.
func lengthOf(n int) C.int32_t { return C.int32_t(min(n, math.MaxInt32)) }

func checkModel(ctx context.Context, m checkedModel, call *checkCall) (*checkResults, error) {
	var out *checkResults
	err := m.use(ctx, func(s *session) error {
		kind, model, numThreads := m.checked()
		threads, err := int32Of("the number of threads", numThreads)
		if err != nil {
			return err
		}
		training, err := s.optionalTable(call.training)
		if err != nil {
			return err
		}
		var o C.bart_check_options
		C.bart_check_options_default(&o, C.sizeof_bart_check_options)
		o.k_folds = C.double(call.kFolds)
		o.folds_vec, o.num_folds_vec = s.integers(call.foldsVec), lengthOf(len(call.foldsVec))
		if call.seed != nil {
			o.has_seed, o.seed = 1, C.int32_t(*call.seed)
		}
		if err := call.set(s, &o); err != nil {
			return err
		}
		var r *C.bart_results
		err = s.withProgress(call.progress, func(progress C.bart_progress, user unsafe.Pointer) C.bart_status {
			return call.function(kind, model, training, &o, threads, progress, user, &r)
		})
		if err != nil {
			return err
		}
		out = newCheckResults(r)
		return nil
	})
	return out, err
}

func (s *session) newData(o *C.bart_check_options, data *Table, y, exposure, upper []float64) (err error) {
	if o.new_data, err = s.optionalTable(data); err != nil {
		return err
	}
	o.new_y, o.num_new_y = s.numbers(y), lengthOf(len(y))
	o.new_exposure, o.num_new_exposure = s.numbers(exposure), lengthOf(len(exposure))
	o.new_y_upper, o.num_new_y_upper = s.numbers(upper), lengthOf(len(upper))
	return nil
}

func checkCalibration(ctx context.Context, m checkedModel, training *Table, opts *CalibrationOptions) (*CalibrationCheck, error) {
	if opts == nil {
		opts = DefaultCalibrationOptions()
	}
	y, err := newResponses(m, opts.NewY, opts.NewLabels)
	if err != nil {
		return nil, err
	}
	v, err := int32sOf([]string{"NumBins", "NumGroups"}, []int{opts.NumBins, opts.NumGroups})
	if err != nil {
		return nil, err
	}
	r, err := checkModel(ctx, m, &checkCall{training: training, kFolds: opts.KFolds, foldsVec: opts.FoldsVec, seed: opts.Seed, progress: opts.Progress,
		set: func(s *session, o *C.bart_check_options) error {
			o.num_bins, o.num_groups, o.coverage_level, o.conf_level = v[0], v[1], C.double(opts.CoverageLevel), C.double(opts.ConfLevel)
			return s.newData(o, opts.NewData, y, opts.NewExposure, opts.NewYUpper)
		},
		function: func(kind C.int32_t, model unsafe.Pointer, training *C.bart_table, o *C.bart_check_options, threads C.int32_t, progress C.bart_progress, user unsafe.Pointer, out **C.bart_results) C.bart_status {
			return C.bart_check_calibration(kind, model, training, o, threads, progress, user, out)
		}})
	if err != nil {
		return nil, err
	}
	c := &CalibrationCheck{checkResults: r, CalibrationError: r.numbers("calibration_error"), PHat: r.matrix("p_hat"), Levels: r.texts("levels"), Pit: r.numbers("pit"),
		Folds: r.integers("folds"),
		Table: CalibrationTests{Level: r.texts("table.level"), Test: r.texts("table.test"), Statistic: r.numbers("table.statistic"), DF: r.numbers("table.df"),
			PValue: r.numbers("table.p_value"), N: r.integers("table.n")}}
	if c.Pit != nil {
		c.Histogram = &CalibrationHistogram{From: r.numbers("histogram.from"), To: r.numbers("histogram.to"), Density: r.numbers("histogram.density"),
			Lower: r.numbers("histogram.lower"), Upper: r.numbers("histogram.upper")}
		c.Coverage = &CalibrationCoverage{Level: r.numbers("coverage.level"), Coverage: r.numbers("coverage.coverage"), Lower: r.numbers("coverage.lower"),
			Upper: r.numbers("coverage.upper")}
		c.CoverageByPrediction = &CoverageByPrediction{From: r.numbers("coverage_by_prediction.from"), To: r.numbers("coverage_by_prediction.to"), N: r.integers("coverage_by_prediction.n"),
			Coverage: r.numbers("coverage_by_prediction.coverage"), Lower: r.numbers("coverage_by_prediction.lower"), Upper: r.numbers("coverage_by_prediction.upper")}
	} else {
		c.Bins = &CalibrationBins{Level: r.texts("bins.level"), Predicted: r.numbers("bins.predicted"), Observed: r.numbers("bins.observed"),
			Lower: r.numbers("bins.lower"), Upper: r.numbers("bins.upper"), N: r.integers("bins.n")}
	}
	if opts.Plot {
		if c.Figure, err = PlotCheckCalibration(c); err != nil {
			return nil, err
		}
	}
	return c, nil
}

func logPredictiveDensity(ctx context.Context, m checkedModel, training *Table, opts *LogPredictiveDensityOptions) (*LogPredictiveDensity, error) {
	if opts == nil {
		opts = DefaultLogPredictiveDensityOptions()
	}
	y, err := newResponses(m, opts.NewY, opts.NewLabels)
	if err != nil {
		return nil, err
	}
	r, err := checkModel(ctx, m, &checkCall{training: training, kFolds: opts.KFolds, foldsVec: opts.FoldsVec, seed: opts.Seed, progress: opts.Progress,
		set: func(s *session, o *C.bart_check_options) error {
			return s.newData(o, opts.NewData, y, opts.NewExposure, opts.NewYUpper)
		},
		function: func(kind C.int32_t, model unsafe.Pointer, training *C.bart_table, o *C.bart_check_options, threads C.int32_t, progress C.bart_progress, user unsafe.Pointer, out **C.bart_results) C.bart_status {
			return C.bart_log_predictive_density(kind, model, training, o, threads, progress, user, out)
		}})
	if err != nil {
		return nil, err
	}
	return &LogPredictiveDensity{checkResults: r, Pointwise: r.numbers("pointwise"), Folds: r.integers("folds"),
		Table: LogDensityTable{LogDensity: r.numbers("table.log_density"), SE: r.numbers("table.se"), Mean: r.numbers("table.mean"), N: r.integers("table.n")}}, nil
}

func checkPosteriorPredictive(ctx context.Context, m checkedModel, training *Table, opts *PosteriorPredictiveOptions) (*PosteriorPredictiveCheck, error) {
	if opts == nil {
		opts = DefaultPosteriorPredictiveOptions()
	}
	if p := opts.Predictions; p != "" && p != "in_sample" && p != "out_of_fold" {
		return nil, invalid("Predictions must be in_sample or out_of_fold, not %q", p)
	}
	draws, err := int32Of("NumDraws", opts.NumDraws)
	if err != nil {
		return nil, err
	}
	statistics, names := make([]string, len(opts.Statistics)), make([]string, len(opts.Statistics))
	var functions []func(y []float64) float64
	for i, statistic := range opts.Statistics {
		names[i] = statistic.Name
		if statistic.Function != nil {
			functions = append(functions, statistic.Function)
		} else if statistics[i] = statistic.Statistic; statistic.Statistic == "" {
			return nil, invalid("a Statistic needs the name of a statistic or a Function")
		}
	}
	r, err := checkModel(ctx, m, &checkCall{training: training, kFolds: opts.KFolds, foldsVec: opts.FoldsVec, seed: opts.Seed, progress: opts.Progress,
		set: func(s *session, o *C.bart_check_options) error {
			o.num_draws, o.conf_level, o.out_of_fold = draws, C.double(opts.ConfLevel), flag(opts.Predictions == "out_of_fold")
			if len(statistics) > 0 {
				o.statistics, o.statistic_names, o.num_statistics = s.optionalNames(statistics), s.optionalNames(names), lengthOf(len(statistics))
			}
			return nil
		},
		function: func(kind C.int32_t, model unsafe.Pointer, training *C.bart_table, o *C.bart_check_options, threads C.int32_t, progress C.bart_progress, user unsafe.Pointer, out **C.bart_results) C.bart_status {
			return C.bart_check_posterior_predictive(kind, model, training, o, threads, progress, user, out)
		}})
	if err == nil && len(functions) > 0 {
		r, err = r.withFunctions(functions)
	}
	if err != nil {
		return nil, err
	}
	c := &PosteriorPredictiveCheck{checkResults: r, Replicated: r.matrix("replicated"),
		Table: PosteriorPredictiveTable{Statistic: r.texts("table.statistic"), Observed: r.numbers("table.observed"), Mean: r.numbers("table.mean"),
			Lower: r.numbers("table.lower"), Upper: r.numbers("table.upper"), PValue: r.numbers("table.p_value"), NumDraws: r.integers("table.num_draws")}}
	if opts.Plot {
		if c.Figure, err = PlotCheckPosteriorPredictive(c); err != nil {
			return nil, err
		}
	}
	return c, nil
}

// withFunctions finishes results of the posterior predictive check: the engine simulated the sets, and takes the values of the functions.
func (c *checkResults) withFunctions(functions []func(y []float64) float64) (finished *checkResults, err error) {
	defer runtime.KeepAlive(c)
	y, sets := c.numbers("y"), c.matrix("replicates")
	var observed, replicated []float64
	for _, f := range functions {
		observed = append(observed, f(y))
		for j := range sets.Cols {
			replicated = append(replicated, f(sets.Col(j)))
		}
	}
	err = run(context.Background(), func(s *session) error {
		var r *C.bart_results
		if err := s.check(C.bart_finish_posterior_predictive(c.results, s.numbers(observed), s.numbers(replicated), lengthOf(len(functions)), &r)); err != nil {
			return err
		}
		finished = newCheckResults(r)
		return nil
	})
	return finished, err
}

func checkSurvivalPredictions(ctx context.Context, m checkedModel, training *Table, opts *SurvivalPredictionsOptions) (*SurvivalPredictionsCheck, error) {
	if opts == nil {
		opts = DefaultSurvivalPredictionsOptions()
	}
	groups, err := int32Of("NumGroups", opts.NumGroups)
	if err != nil {
		return nil, err
	}
	r, err := checkModel(ctx, m, &checkCall{training: training, kFolds: opts.KFolds, foldsVec: opts.FoldsVec, seed: opts.Seed, progress: opts.Progress,
		set: func(s *session, o *C.bart_check_options) (err error) {
			o.new_time, o.num_new_time = s.numbers(opts.NewTime), lengthOf(len(opts.NewTime))
			o.new_event, o.num_new_event = s.integers(opts.NewEvent), lengthOf(len(opts.NewEvent))
			o.times, o.num_times = s.numbers(opts.Times), lengthOf(len(opts.Times))
			o.num_groups, o.log_scale, o.conf_level = groups, flag(opts.LogScale), C.double(opts.ConfLevel)
			o.new_data, err = s.optionalTable(opts.NewData)
			return err
		},
		function: func(kind C.int32_t, model unsafe.Pointer, training *C.bart_table, o *C.bart_check_options, threads C.int32_t, progress C.bart_progress, user unsafe.Pointer, out **C.bart_results) C.bart_status {
			return C.bart_check_survival_predictions(kind, model, training, o, threads, progress, user, out)
		}})
	if err != nil {
		return nil, err
	}
	c := &SurvivalPredictionsCheck{checkResults: r, Title: r.title(), Survival: r.matrix("survival"), Folds: r.integers("folds"),
		Summary: SurvivalSummary{Measure: r.texts("summary.measure"), Estimate: r.numbers("summary.estimate"), Lower: r.numbers("summary.lower"), Upper: r.numbers("summary.upper")},
		RiskGroups: RiskGroups{Group: r.texts("risk_groups.group"), N: r.integers("risk_groups.n"), Observed: r.numbers("risk_groups.observed"),
			Expected: r.numbers("risk_groups.expected"), Statistic: r.numbers("risk_groups.statistic"), PValue: r.numbers("risk_groups.p_value")},
		Brier: SurvivalBrier{Time: r.numbers("brier.time"), Brier: r.numbers("brier.brier"), BrierKm: r.numbers("brier.brier_km"), ScaledBrier: r.numbers("brier.scaled_brier")},
		Curves: SurvivalCurves{Group: r.texts("curves.group"), Time: r.numbers("curves.time"), Predicted: r.numbers("curves.predicted"), Observed: r.numbers("curves.observed"),
			Lower: r.numbers("curves.lower"), Upper: r.numbers("curves.upper"), AtRisk: r.integers("curves.at_risk")}}
	if opts.Plot {
		if c.Figures, err = PlotCheckSurvivalPredictions(c); err != nil {
			return nil, err
		}
	}
	return c, nil
}

func checkCausalAssumptions(ctx context.Context, m checkedModel, training *Table, opts *CausalAssumptionsOptions) (*CausalAssumptionsCheck, error) {
	if opts == nil {
		opts = DefaultCausalAssumptionsOptions()
	}
	estimand := slices.Index([]string{"ATE", "ATT", "ATC"}, opts.Estimand)
	if opts.Estimand == "" {
		estimand = 0
	}
	if estimand < 0 {
		return nil, invalid("Estimand must be ATE, ATT or ATC, not %q", opts.Estimand)
	}
	if opts.Propensity != "" && opts.Propensity != "model" {
		return nil, invalid("Propensity must be \"\" or model, not %q; scores go into PropensityScores", opts.Propensity)
	}
	if opts.PropensityScores != nil && (opts.Propensity != "" || len(opts.PropensityScores) == 0) {
		return nil, invalid("give a score for every training row in PropensityScores, or the Propensity model, not both")
	}
	r, err := checkModel(ctx, m, &checkCall{training: training, kFolds: opts.KFolds, foldsVec: opts.FoldsVec, seed: opts.Seed, progress: opts.Progress,
		set: func(s *session, o *C.bart_check_options) error {
			o.estimand, o.model_propensity, o.conf_level = C.int32_t(estimand), flag(opts.Propensity == "model"), C.double(opts.ConfLevel)
			o.propensity, o.num_propensity = s.numbers(opts.PropensityScores), lengthOf(len(opts.PropensityScores))
			return nil
		},
		function: func(kind C.int32_t, model unsafe.Pointer, training *C.bart_table, o *C.bart_check_options, threads C.int32_t, progress C.bart_progress, user unsafe.Pointer, out **C.bart_results) C.bart_status {
			return C.bart_check_causal_assumptions(kind, model, training, o, threads, progress, user, out)
		}})
	if err != nil {
		return nil, err
	}
	c := &CausalAssumptionsCheck{checkResults: r, Title: r.title(), Propensity: r.numbers("propensity"), Weights: r.numbers("weights"),
		Overlap: CausalOverlap{Arm: r.texts("overlap.arm"), N: r.integers("overlap.n"), EffectiveN: r.numbers("overlap.effective_n"), Min: r.numbers("overlap.min"),
			Median: r.numbers("overlap.median"), Max: r.numbers("overlap.max"), Outside: r.integers("overlap.outside"), Flagged: r.integers("overlap.flagged")},
		Balance: CausalBalance{Covariate: r.texts("balance.covariate"), MeanTreated: r.numbers("balance.mean_treated"), MeanControl: r.numbers("balance.mean_control"),
			Difference: r.numbers("balance.difference"), WeightedDifference: r.numbers("balance.weighted_difference"), VarianceRatio: r.numbers("balance.variance_ratio"),
			WeightedVarianceRatio: r.numbers("balance.weighted_variance_ratio")},
		Sensitivity: CausalSensitivity{Estimand: r.texts("sensitivity.estimand"), Estimate: r.numbers("sensitivity.estimate"), Lower: r.numbers("sensitivity.lower"),
			Upper: r.numbers("sensitivity.upper"), BiasEstimate: r.numbers("sensitivity.bias_estimate"), BiasInterval: r.numbers("sensitivity.bias_interval"),
			StrengthEstimate: r.numbers("sensitivity.strength_estimate"), StrengthInterval: r.numbers("sensitivity.strength_interval")},
		Benchmarks: CausalBenchmarks{Covariate: r.texts("benchmarks.covariate"), Difference: r.numbers("benchmarks.difference"), Effect: r.numbers("benchmarks.effect"),
			Bias: r.numbers("benchmarks.bias")}}
	if opts.Plot {
		if c.Figures, err = PlotCheckCausalAssumptions(c); err != nil {
			return nil, err
		}
	}
	return c, nil
}

func checkSystematicErrorRegions(ctx context.Context, m checkedModel, training *Table, opts *SystematicErrorRegionsOptions) (*SystematicErrorRegions, error) {
	if opts == nil {
		opts = DefaultSystematicErrorRegionsOptions()
	}
	y, err := newResponses(m, opts.NewY, opts.NewLabels)
	if err != nil {
		return nil, err
	}
	v, err := int32sOf([]string{"MaxDepth", "MinSize", "NumSignFlips"}, []int{opts.MaxDepth, opts.MinSize, opts.NumSignFlips})
	if err != nil {
		return nil, err
	}
	r, err := checkModel(ctx, m, &checkCall{training: training, kFolds: opts.KFolds, foldsVec: opts.FoldsVec, seed: opts.Seed, progress: opts.Progress,
		set: func(s *session, o *C.bart_check_options) (err error) {
			o.max_depth, o.min_size, o.num_sign_flips, o.conf_level = v[0], v[1], v[2], C.double(opts.ConfLevel)
			if o.search_in, err = s.optionalTable(opts.SearchIn); err != nil {
				return err
			}
			return s.newData(o, opts.NewData, y, opts.NewExposure, nil)
		},
		function: func(kind C.int32_t, model unsafe.Pointer, training *C.bart_table, o *C.bart_check_options, threads C.int32_t, progress C.bart_progress, user unsafe.Pointer, out **C.bart_results) C.bart_status {
			return C.bart_check_systematic_error_regions(kind, model, training, o, threads, progress, user, out)
		}})
	if err != nil {
		return nil, err
	}
	c := &SystematicErrorRegions{checkResults: r, Errors: r.numbers("errors"), RegionOfRecord: r.integers("region_of_record"), Folds: r.integers("folds"),
		Table: ErrorRegionsTable{Region: r.texts("table.region"), N: r.integers("table.n"), MeanError: r.numbers("table.mean_error"), Lower: r.numbers("table.lower"),
			Upper: r.numbers("table.upper"), Statistic: r.numbers("table.statistic"), PValue: r.numbers("table.p_value"), ShareOfMSE: r.numbers("table.share_of_mse")}}
	if opts.Plot {
		if c.Figure, err = PlotCheckSystematicErrorRegions(c); err != nil {
			return nil, err
		}
	}
	return c, nil
}

func checkExtrapolation(ctx context.Context, m checkedModel, training, newData *Table, opts *ExtrapolationOptions) (*ExtrapolationCheck, error) {
	if newData == nil {
		return nil, errNil
	}
	r, err := checkModel(ctx, m, &checkCall{training: training, kFolds: 5,
		set: func(s *session, o *C.bart_check_options) (err error) {
			o.new_data, err = s.table(newData)
			return err
		},
		function: func(kind C.int32_t, model unsafe.Pointer, training *C.bart_table, o *C.bart_check_options, threads C.int32_t, _ C.bart_progress, _ unsafe.Pointer, out **C.bart_results) C.bart_status {
			return C.bart_check_extrapolation(kind, model, training, o, threads, out)
		}})
	if err != nil {
		return nil, err
	}
	c := &ExtrapolationCheck{checkResults: r, Threshold: r.numbers("threshold")[0], Training: r.numbers("training"), Features: r.texts("features"), Weights: r.numbers("weights"),
		Table: ExtrapolationTable{Dissimilarity: r.numbers("table.dissimilarity"), Nearest: r.integers("table.nearest"), Outside: r.texts("table.outside")}}
	for i := range c.Table.Nearest {
		c.Table.Nearest[i]--
	}
	for _, v := range r.numbers("table.flagged") {
		var flagged *bool
		if !math.IsNaN(v) {
			is := v != 0
			flagged = &is
		}
		c.Table.Flagged = append(c.Table.Flagged, flagged)
	}
	if opts == nil || opts.Plot {
		if c.Figure, err = PlotCheckExtrapolation(c); err != nil {
			return nil, err
		}
	}
	return c, nil
}

// ---- The methods

// CheckCalibration is R's check_calibration(): whether the predicted distributions (or the probabilities of classes) are those of the responses, by
// tests, a histogram or bins, and the coverage of prediction intervals. training are the data the model was fitted to, which are predicted by cross-validation; it may be nil
// where the options have new data, and a model from a file needs these. nil options are R's defaults. Not for quantile, survival and causal models.
// The tests but coverage are averages over the records: prediction intervals that are too wide for small
// predictions and too narrow for large ones can pass them. coverage and the table CoverageByPrediction look at
// groups of records by the size of the held-out prediction (4, NumGroups): whether the 90% intervals
// (CoverageLevel) contain 90% of the responses in each. If they do not, fit a heteroskedastic model, whose
// intervals follow the noise.
func (m *Model) CheckCalibration(ctx context.Context, training *Table, opts *CalibrationOptions) (*CalibrationCheck, error) {
	return checkCalibration(ctx, m, training, opts)
}

// LogPredictiveDensity is R's log_predictive_density(): the logarithm of the predicted density (or probability) of every response, and its sum. The arguments
// are as those of CheckCalibration.
func (m *Model) LogPredictiveDensity(ctx context.Context, training *Table, opts *LogPredictiveDensityOptions) (*LogPredictiveDensity, error) {
	return logPredictiveDensity(ctx, m, training, opts)
}

// CheckPosteriorPredictive is R's check_posterior_predictive(): whether statistics of the responses are like those of responses that the model
// simulates. training are the data the model was fitted to; a model from a file does not have what this needs. Not for classes and censored responses, nor for quantile,
// survival and causal models.
func (m *Model) CheckPosteriorPredictive(ctx context.Context, training *Table, opts *PosteriorPredictiveOptions) (*PosteriorPredictiveCheck, error) {
	return checkPosteriorPredictive(ctx, m, training, opts)
}

// CheckSystematicErrorRegions is R's check_systematic_error_regions(): a tree finds the regions of the data where the model errs most in one
// direction, with p-values. training is as that of CheckCalibration. Not for ordinal, multiclass, quantile, survival and causal models.
func (m *Model) CheckSystematicErrorRegions(ctx context.Context, training *Table, opts *SystematicErrorRegionsOptions) (*SystematicErrorRegions, error) {
	return checkSystematicErrorRegions(ctx, m, training, opts)
}

// CheckExtrapolation is R's check_extrapolation(): which rows of newData are unlike the data the model was fitted to (training), in the features that it
// uses. Only for a model that was fitted in this program.
func (m *Model) CheckExtrapolation(ctx context.Context, training, newData *Table, opts *ExtrapolationOptions) (*ExtrapolationCheck, error) {
	return checkExtrapolation(ctx, m, training, newData, opts)
}

// CheckCalibration is R's check_calibration(): whether the predicted distributions (or the probabilities of classes) are those of the responses, by
// tests, a histogram or bins, and the coverage of prediction intervals. training are the data the model was fitted to, which are predicted by cross-validation; it may be nil
// where the options have new data, and a model from a file needs these. nil options are R's defaults. Not for quantile, survival and causal models.
func (m *ExtendedModel) CheckCalibration(ctx context.Context, training *Table, opts *CalibrationOptions) (*CalibrationCheck, error) {
	return checkCalibration(ctx, m, training, opts)
}

// LogPredictiveDensity is R's log_predictive_density(): the logarithm of the predicted density (or probability) of every response, and its sum. The arguments
// are as those of CheckCalibration.
func (m *ExtendedModel) LogPredictiveDensity(ctx context.Context, training *Table, opts *LogPredictiveDensityOptions) (*LogPredictiveDensity, error) {
	return logPredictiveDensity(ctx, m, training, opts)
}

// CheckPosteriorPredictive is R's check_posterior_predictive(): whether statistics of the responses are like those of responses that the model
// simulates. training are the data the model was fitted to; a model from a file does not have what this needs. Not for classes and censored responses, nor for quantile,
// survival and causal models.
func (m *ExtendedModel) CheckPosteriorPredictive(ctx context.Context, training *Table, opts *PosteriorPredictiveOptions) (*PosteriorPredictiveCheck, error) {
	return checkPosteriorPredictive(ctx, m, training, opts)
}

// CheckSystematicErrorRegions is R's check_systematic_error_regions(): a tree finds the regions of the data where the model errs most in one
// direction, with p-values. training is as that of CheckCalibration. Not for ordinal, multiclass, quantile, survival and causal models.
func (m *ExtendedModel) CheckSystematicErrorRegions(ctx context.Context, training *Table, opts *SystematicErrorRegionsOptions) (*SystematicErrorRegions, error) {
	return checkSystematicErrorRegions(ctx, m, training, opts)
}

// CheckSurvivalPredictions is R's check_survival_predictions(): the Brier score, observed and expected events, and the Kaplan-Meier curves of groups
// of the predicted risk. For models of BartMachineSurvival and regressions of times with right-censored ones (ExtendedOptions.Censored). training are the data the model was
// fitted to; it may be nil where the options have new data.
func (m *ExtendedModel) CheckSurvivalPredictions(ctx context.Context, training *Table, opts *SurvivalPredictionsOptions) (*SurvivalPredictionsCheck, error) {
	return checkSurvivalPredictions(ctx, m, training, opts)
}

// CheckExtrapolation is R's check_extrapolation(): which rows of newData are unlike the data the model was fitted to (training), in the features that it
// uses. Only for a model that was fitted in this program.
func (m *ExtendedModel) CheckExtrapolation(ctx context.Context, training, newData *Table, opts *ExtrapolationOptions) (*ExtrapolationCheck, error) {
	return checkExtrapolation(ctx, m, training, newData, opts)
}

// CheckCalibration is R's check_calibration(): whether the predicted distributions (or the probabilities of classes) are those of the responses, by
// tests, a histogram or bins, and the coverage of prediction intervals. training are the data the model was fitted to, which are predicted by cross-validation; it may be nil
// where the options have new data, and a model from a file needs these. nil options are R's defaults. Not for quantile, survival and causal models.
func (m *MulticlassModel) CheckCalibration(ctx context.Context, training *Table, opts *CalibrationOptions) (*CalibrationCheck, error) {
	return checkCalibration(ctx, m, training, opts)
}

// LogPredictiveDensity is R's log_predictive_density(): the logarithm of the predicted density (or probability) of every response, and its sum. The arguments
// are as those of CheckCalibration.
func (m *MulticlassModel) LogPredictiveDensity(ctx context.Context, training *Table, opts *LogPredictiveDensityOptions) (*LogPredictiveDensity, error) {
	return logPredictiveDensity(ctx, m, training, opts)
}

// CheckExtrapolation is R's check_extrapolation(): which rows of newData are unlike the data the model was fitted to (training), in the features that it
// uses. Only for a model that was fitted in this program.
func (m *MulticlassModel) CheckExtrapolation(ctx context.Context, training, newData *Table, opts *ExtrapolationOptions) (*ExtrapolationCheck, error) {
	return checkExtrapolation(ctx, m, training, newData, opts)
}

// CheckCalibration is R's check_calibration(): whether the predicted distributions (or the probabilities of classes) are those of the responses, by
// tests, a histogram or bins, and the coverage of prediction intervals. training are the data the model was fitted to, which are predicted by cross-validation; it may be nil
// where the options have new data, and a model from a file needs these. nil options are R's defaults. Not for quantile, survival and causal models.
func (m *WrapperModel) CheckCalibration(ctx context.Context, training *Table, opts *CalibrationOptions) (*CalibrationCheck, error) {
	return checkCalibration(ctx, m, training, opts)
}

// LogPredictiveDensity is R's log_predictive_density(): the logarithm of the predicted density (or probability) of every response, and its sum. The arguments
// are as those of CheckCalibration.
func (m *WrapperModel) LogPredictiveDensity(ctx context.Context, training *Table, opts *LogPredictiveDensityOptions) (*LogPredictiveDensity, error) {
	return logPredictiveDensity(ctx, m, training, opts)
}

// CheckPosteriorPredictive is R's check_posterior_predictive(): whether statistics of the responses are like those of responses that the model
// simulates. training are the data the model was fitted to; a model from a file does not have what this needs. Not for classes and censored responses, nor for quantile,
// survival and causal models.
func (m *WrapperModel) CheckPosteriorPredictive(ctx context.Context, training *Table, opts *PosteriorPredictiveOptions) (*PosteriorPredictiveCheck, error) {
	return checkPosteriorPredictive(ctx, m, training, opts)
}

// CheckSystematicErrorRegions is R's check_systematic_error_regions(): a tree finds the regions of the data where the model errs most in one
// direction, with p-values. training is as that of CheckCalibration. Not for ordinal, multiclass, quantile, survival and causal models.
func (m *WrapperModel) CheckSystematicErrorRegions(ctx context.Context, training *Table, opts *SystematicErrorRegionsOptions) (*SystematicErrorRegions, error) {
	return checkSystematicErrorRegions(ctx, m, training, opts)
}

// CheckSurvivalPredictions is R's check_survival_predictions(): the Brier score, observed and expected events, and the Kaplan-Meier curves of groups
// of the predicted risk. For models of BartMachineSurvival and regressions of times with right-censored ones (ExtendedOptions.Censored). training are the data the model was
// fitted to; it may be nil where the options have new data.
func (m *WrapperModel) CheckSurvivalPredictions(ctx context.Context, training *Table, opts *SurvivalPredictionsOptions) (*SurvivalPredictionsCheck, error) {
	return checkSurvivalPredictions(ctx, m, training, opts)
}

// CheckCausalAssumptions is R's check_causal_assumptions(): the overlap of the arms, the balance of the covariates, and how strong an unobserved confounder
// would have to be. training are the covariates the model was fitted to. Only for causal models that were fitted in this program.
func (m *WrapperModel) CheckCausalAssumptions(ctx context.Context, training *Table, opts *CausalAssumptionsOptions) (*CausalAssumptionsCheck, error) {
	return checkCausalAssumptions(ctx, m, training, opts)
}

// CheckCausalAssumptions is R's check_causal_assumptions(): the overlap of the arms, the balance of the covariates, and how strong an unobserved confounder
// would have to be. training are the covariates the model was fitted to. Only for causal models that were fitted in this program.
func (m *BCFModel) CheckCausalAssumptions(ctx context.Context, training *Table, opts *CausalAssumptionsOptions) (*CausalAssumptionsCheck, error) {
	return checkCausalAssumptions(ctx, m, training, opts)
}
