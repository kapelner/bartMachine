package bartmachine

// The models whose sampler does more than the trees (R's bartMachine() with linear_covariates, random_intercepts, censored or y_upper, heteroskedastic,
// nonparametric_errors or an ordered factor), and Bayesian causal forests (R's bart_machine_bcf()), of bartMachine 2.3.0

// #include "bridge.h"
// #include <stdlib.h>
import "C"

import (
	"context"
	"math"
	"os"
	"runtime"
	"slices"
	"sync"
	"unsafe"
)

const (
	KindLinearPart       Kind = C.BART_KIND_LINEAR_PART
	KindRandomIntercepts Kind = C.BART_KIND_RANDOM_INTERCEPTS
	KindOrdinal          Kind = C.BART_KIND_ORDINAL
	KindHeteroskedastic  Kind = C.BART_KIND_HETEROSKEDASTIC
	KindBCF              Kind = C.BART_KIND_BCF
	KindCensored         Kind = C.BART_KIND_CENSORED
	// KindLogResponse is a model of log(y) (Options.ResponseTransform), with any of the parts or none.
	KindLogResponse Kind = C.BART_KIND_LOG_RESPONSE
	// KindQuantile is a model of a quantile (Options.Quantile), with a linear part, random intercepts, both or none.
	KindQuantile Kind = C.BART_KIND_QUANTILE
	// KindNonparametricErrors is a regression with Options.NonparametricErrors, with linear covariates or without.
	KindNonparametricErrors Kind = C.BART_KIND_NONPARAMETRIC_ERRORS
)

// An OrdinalLink is the link of an ordinal response.
type OrdinalLink int

const (
	// ProbitLink is the cumulative probit model, R's default.
	ProbitLink OrdinalLink = 0
	// CloglogLink is the cumulative complementary log-log model, which takes neither a linear part nor random intercepts.
	CloglogLink OrdinalLink = 1
)

// ExtendedOptions are the parts of an ExtendedModel besides its trees, whose settings are the Options. The parts can be combined, but censoring and
// heteroskedastic noise need a regression. Start from DefaultExtendedOptions; nil means the defaults, which have none of the parts.
type ExtendedOptions struct {
	// LinearCovariates are names of columns of numbers that enter linearly; the trees do not split on them.
	LinearCovariates []string
	// RandomIntercepts is the name of a factor whose levels are groups with an intercept each, or ""; the trees do not split on it either.
	RandomIntercepts string
	// Censored, for a regression, says whether the response of the row is right censored, so that it is above the one given.
	Censored []bool
	// YUpper, for a regression and instead of Censored: the response of the row lies between the one given and this (equal: it was observed; +Inf:
	// right censored).
	YUpper []float64
	// Heteroskedastic, for a regression: the standard deviation of the noise depends on the predictors, by a forest of its own of NumVarianceTrees trees.
	Heteroskedastic  bool
	NumVarianceTrees int
	// VariancePriorSD, for heteroskedastic models only, is how much the standard deviation s(x) of the noise may vary a priori: the prior standard deviation of
	// log s^2(x), from 0.01 to 10 (1.5). With a probability of about 95% s(x) is a priori within a factor of exp(VariancePriorSD) of the prior estimate of sigma:
	// 4.5 for 1.5, 2.1 for 0.75. 0 is 1.5 too.
	VariancePriorSD float64
	// OrdinalLink of BartMachineOrdinal
	OrdinalLink OrdinalLink
	// ProbRuleClass, for a classification, is the probability above which a class is predicted, in the summary (R's prob_rule_class).
	ProbRuleClass float64
}

// DefaultExtendedOptions returns the defaults of the engine.
func DefaultExtendedOptions() *ExtendedOptions {
	var c C.bart_extended_options
	C.bart_extended_options_default(&c, C.sizeof_bart_extended_options)
	return &ExtendedOptions{Heteroskedastic: c.heteroskedastic != 0, NumVarianceTrees: int(c.num_variance_trees), OrdinalLink: OrdinalLink(c.ordinal_link),
		ProbRuleClass: float64(c.prob_rule), VariancePriorSD: float64(c.variance_prior_sd)}
}

// extendedOptions: y is the response of a regression or classification, or nil.
func (s *session) extendedOptions(e *ExtendedOptions, y []float64, rows int) (*C.bart_extended_options, error) {
	c := new(C.bart_extended_options)
	C.bart_extended_options_default(c, C.sizeof_bart_extended_options)
	if e == nil {
		return c, nil
	}
	if len(e.LinearCovariates) > 0 {
		c.linear_covariates, c.num_linear_covariates = s.names(e.LinearCovariates), C.int32_t(len(e.LinearCovariates))
	}
	if e.RandomIntercepts != "" {
		name := C.CString(e.RandomIntercepts)
		s.cleanups = append(s.cleanups, func() { C.free(unsafe.Pointer(name)) })
		c.random_intercepts = name
	}
	upper := e.YUpper
	if e.Censored != nil {
		if upper != nil {
			return nil, invalid("give Censored or YUpper, not both")
		}
		if len(e.Censored) != rows {
			return nil, invalid("Censored must have a value per row of the data")
		}
		upper = slices.Clone(y)
		for i := range upper {
			if e.Censored[i] {
				upper[i] = math.Inf(1)
			}
		}
	}
	if e.Censored != nil || e.YUpper != nil {
		if y == nil {
			return nil, invalid("an ordinal response cannot be censored")
		}
		if len(upper) != rows {
			return nil, invalid("YUpper must have a value per row of the data")
		}
		c.y_upper = s.numbers(upper)
	}
	c.heteroskedastic, c.ordinal_link, c.prob_rule = flag(e.Heteroskedastic), C.int32_t(e.OrdinalLink), C.double(e.ProbRuleClass)
	if e.VariancePriorSD != 0 {
		c.variance_prior_sd = C.double(e.VariancePriorSD)
	}
	var err error
	c.num_variance_trees, err = int32Of("NumVarianceTrees", e.NumVarianceTrees)
	return c, err
}

// sayExtended prints what bartMachine(verbose = TRUE) prints of these models.
func (s *session) sayExtended(table *C.bart_table, options *C.bart_options, c *C.bart_extended_options, ordinal bool, y Response) error {
	var target *C.char // nil: "1"
	if y.classification {
		target = C.CString(y.target)
		defer C.free(unsafe.Pointer(target))
	}
	return s.say(func(buffer *C.char, size *C.size_t) C.bart_status {
		return C.bart_extended_fit_messages(table, options, c, flag(ordinal), target, 0, buffer, size)
	})
}

// BartMachineExtended builds a regression, or a classification of two classes, whose sampler does more than the trees: with at least one of the parts of e, or with
// LogTransform as Options.ResponseTransform, which combines with all of them but censoring, or Options.Quantile, which combines with LinearCovariates and RandomIntercepts,
// or Options.NonparametricErrors, which combines with LinearCovariates only. The
// weights and interaction constraints of opts are on all columns of x, and the constraints must not name one that the trees do not split on. Contexts and
// Options.Progress work as for BartMachine, and so does Options.Verbose.
func BartMachineExtended(ctx context.Context, x *Table, y Response, opts *Options, e *ExtendedOptions) (*ExtendedModel, error) {
	if opts == nil {
		opts = DefaultOptions()
	}
	var m *ExtendedModel
	err := problem(ctx, x, y, opts, func(s *session, p *data) error {
		c, err := s.extendedOptions(e, y.y, x.numRows)
		if err != nil {
			return err
		}
		if opts.Verbose {
			if err := s.sayExtended(p.table, p.options, c, false, y); err != nil {
				return err
			}
		}
		var labels **C.char
		if y.classification {
			labels = s.names([]string{y.target, y.other}) // that coded 1 first
		}
		var model *C.bart_extended
		err = s.withProgress(opts.Progress, func(progress C.bart_progress, user unsafe.Pointer) C.bart_status {
			return C.bart_fit_extended(p.table, p.y, labels, p.options, c, p.numThreads, progress, user, &model)
		})
		if err == nil {
			m, err = s.illustratedExtended(opts, newExtendedModel(model, opts.NumThreads, opts.Verbose))
		}
		return err
	})
	return m, err
}

// illustratedExtended draws the trees of f(x) of a new model, if the options ask for it.
func (s *session) illustratedExtended(opts *Options, m *ExtendedModel) (*ExtendedModel, error) {
	if !opts.PrintTreeIllustrations {
		return m, nil
	}
	var trees *C.bart_model
	err := s.check(C.bart_extended_trees(m.model, &trees))
	if err == nil {
		err = s.illustrate(opts, trees)
		C.bart_free(trees)
	}
	if err != nil {
		m.Close()
		return nil, err
	}
	return m, nil
}

// BartMachineOrdinal builds a model of an ordinal response (R's bartMachine() with an ordered factor of three or more levels): a cumulative probit or cloglog
// model. levels are from the lowest to the highest, and each must occur in labels. The rest is as for BartMachineExtended.
func BartMachineOrdinal(ctx context.Context, x *Table, labels, levels []string, opts *Options, e *ExtendedOptions) (*ExtendedModel, error) {
	if opts == nil {
		opts = DefaultOptions()
	}
	var m *ExtendedModel
	err := ordinalProblem(ctx, x, labels, levels, opts, e, func(s *session, p *ordinalData) error {
		if opts.Verbose {
			if err := s.sayExtended(p.table, p.options, p.extended, true, Response{}); err != nil {
				return err
			}
		}
		var model *C.bart_extended
		err := s.withProgress(opts.Progress, func(progress C.bart_progress, user unsafe.Pointer) C.bart_status {
			return C.bart_fit_ordinal(p.table, p.codes, p.names, p.numLevels, p.options, p.extended, p.numThreads, progress, user, &model)
		})
		if err == nil {
			m, err = s.illustratedExtended(opts, newExtendedModel(model, opts.NumThreads, opts.Verbose))
		}
		return err
	})
	return m, err
}

// An ExtendedModel is a model whose sampler does more than the trees, made by BartMachineExtended or BartMachineOrdinal. The file holds the labels of the classes or levels,
// so a loaded model has them. Several goroutines can use it at once; Close or the garbage collector frees it.
type ExtendedModel struct {
	mu         sync.RWMutex
	model      *C.bart_extended
	cleanup    runtime.Cleanup
	numThreads int
	verbose    bool
}

func (m *ExtendedModel) set(model *C.bart_extended, numThreads int, verbose bool) {
	m.model, m.numThreads, m.verbose = model, numThreads, verbose
	m.cleanup = runtime.AddCleanup(m, func(model *C.bart_extended) { C.bart_extended_free(model) }, model)
}

func newExtendedModel(model *C.bart_extended, numThreads int, verbose bool) *ExtendedModel {
	m := new(ExtendedModel)
	m.set(model, numThreads, verbose)
	return m
}

// Close frees the model, after the calls that use it have returned. Later calls return ErrClosed. Closing twice is fine.
func (m *ExtendedModel) Close() error {
	m.mu.Lock()
	defer m.mu.Unlock()
	if m.model != nil {
		m.cleanup.Stop()
		C.bart_extended_free(m.model)
		m.model = nil
	}
	return nil
}

func (m *ExtendedModel) use(ctx context.Context, f func(s *session) error) error {
	m.mu.RLock()
	defer m.mu.RUnlock()
	if m.model == nil {
		return ErrClosed
	}
	return run(ctx, f)
}

func (m *ExtendedModel) number(f func() C.int32_t) (n int) {
	m.mu.RLock()
	defer m.mu.RUnlock()
	if m.model != nil {
		n = int(f())
	}
	return n
}

// names returns texts of the model; count and name are called while it is open.
func (m *ExtendedModel) names(count func() C.int32_t, name func(i C.int32_t) *C.char) (names []string) {
	m.mu.RLock()
	defer m.mu.RUnlock()
	if m.model != nil {
		for i := range count() {
			names = append(names, C.GoString(name(i)))
		}
	}
	return names
}

// BartMachineSave writes the model (version 3 of the model file), which R's bart_machine_load() reads too.
func (m *ExtendedModel) BartMachineSave(path string) error {
	data, err := m.MarshalBinary()
	if err != nil {
		return err
	}
	return os.WriteFile(path, data, 0o644)
}

// MarshalBinary returns what BartMachineSave writes to a file.
func (m *ExtendedModel) MarshalBinary() (data []byte, err error) {
	err = m.use(context.Background(), func(s *session) error {
		data, err = s.bytes(func(buffer *C.uchar, size *C.size_t) C.bart_status {
			return C.bart_extended_serialize(m.model, buffer, size)
		})
		return err
	})
	return data, err
}

// UnmarshalBinary replaces the model by the one in data, the bytes of a file of such a model; BartMachineLoad reads a file of any kind.
func (m *ExtendedModel) UnmarshalBinary(data []byte) error {
	var model *C.bart_extended
	err := run(context.Background(), func(s *session) error {
		return s.check(C.bart_extended_deserialize(bytesPointer(data), C.size_t(len(data)), &model))
	})
	if err != nil {
		return err
	}
	if err := m.Close(); err != nil {
		return err
	}
	m.mu.Lock()
	defer m.mu.Unlock()
	m.set(model, runtime.GOMAXPROCS(0), false)
	return nil
}

// Kind returns the first that applies of KindQuantile, KindLogResponse, KindOrdinal, KindNonparametricErrors, KindHeteroskedastic, KindRandomIntercepts, KindLinearPart and KindCensored, or 0 if the model is closed.
func (m *ExtendedModel) Kind() Kind {
	return Kind(m.number(func() C.int32_t { return C.bart_extended_kind(m.model) }))
}

// IsClassification reports whether the response has two classes.
func (m *ExtendedModel) IsClassification() bool {
	return m.number(func() C.int32_t { return C.bart_extended_is_classification(m.model) }) != 0
}

// IsCensored reports whether responses were censored.
func (m *ExtendedModel) IsCensored() bool {
	return m.number(func() C.int32_t { return C.bart_extended_is_censored(m.model) }) != 0
}

// IsHeteroskedastic reports whether the noise has a forest of its own.
func (m *ExtendedModel) IsHeteroskedastic() bool {
	return m.number(func() C.int32_t { return C.bart_extended_is_heteroskedastic(m.model) }) != 0
}

// IsLogResponse reports whether it is a model of log(y) (LogTransform). The mean, its credible interval and draws, and the prediction interval of Predict are
// then on the scale of y; the standard deviation of the noise, the linear part, Trees, the summary, FitResults and the check of normality are on that of log(y).
func (m *ExtendedModel) IsLogResponse() bool {
	return m.number(func() C.int32_t { return C.bart_extended_is_log_response(m.model) }) != 0
}

// Quantile returns the probability of the quantile of the response that the model is of (Options.Quantile), or NaN. The mean, its credible interval and draws of Predict are
// then of that quantile, and the sigma^2 of Trees is the variance of the working (asymmetric Laplace) errors, not that of the noise. There is no prediction interval: for an
// interval that contains a new response with probability 0.9, build two models, with the quantiles 0.05 and 0.95, and take the predictions of both.
func (m *ExtendedModel) Quantile() float64 {
	m.mu.RLock()
	defer m.mu.RUnlock()
	return float64(C.bart_extended_quantile(m.model)) // NaN for NULL
}

// HasNonparametricErrors reports whether the errors are a Dirichlet-process mixture of normals (Options.NonparametricErrors). The mean of Predict is then E(y | x), in
// every draw f(x) plus the mean of the errors; the prediction intervals are quantiles of the mixture; and the variance of the errors is where sigma^2 is for normal errors.
func (m *ExtendedModel) HasNonparametricErrors() bool {
	return m.number(func() C.int32_t { return C.bart_extended_has_nonparametric_errors(m.model) }) != 0
}

// NumSamples returns the number of posterior draws.
func (m *ExtendedModel) NumSamples() int {
	return m.number(func() C.int32_t { return C.bart_extended_num_samples(m.model) })
}

// Classes returns the levels of an ordinal model, from the lowest, or the two classes of a classification, of which the second is the one whose probability
// is predicted; nil for a regression.
func (m *ExtendedModel) Classes() []string {
	labels := m.names(func() C.int32_t { return C.bart_extended_num_labels(m.model) }, func(i C.int32_t) *C.char { return C.bart_extended_label(m.model, i) })
	if m.IsClassification() {
		slices.Reverse(labels) // C has the one coded 1 first
	}
	return labels
}

// LinearCovariates returns the columns that enter linearly.
func (m *ExtendedModel) LinearCovariates() []string {
	return m.names(func() C.int32_t { return C.bart_extended_num_linear_covariates(m.model) },
		func(i C.int32_t) *C.char { return C.bart_extended_linear_covariate(m.model, i) })
}

// RandomIntercepts returns the column whose levels, the Groups, have intercepts of their own, or "".
func (m *ExtendedModel) RandomIntercepts() string {
	m.mu.RLock()
	defer m.mu.RUnlock()
	if m.model == nil {
		return ""
	}
	return C.GoString(C.bart_extended_random_intercepts(m.model)) // "" for NULL
}

// Groups returns the levels of the column RandomIntercepts.
func (m *ExtendedModel) Groups() []string {
	return m.names(func() C.int32_t { return C.bart_extended_num_groups(m.model) }, func(i C.int32_t) *C.char { return C.bart_extended_group(m.model, i) })
}

// Trees returns the trees as a model of their own, for what is asked about trees: columns and features, split counts and shares, the shapes of the trees, the
// draws of sigma^2, the record of the sampler. Its predictions leave the other parts of the model out; Predict is that of the whole model.
func (m *ExtendedModel) Trees() (*Model, error) {
	classes := m.Classes()
	classification := m.IsClassification()
	var trees *Model
	err := m.use(context.Background(), func(s *session) error {
		var model *C.bart_model
		if err := s.check(C.bart_extended_trees(m.model, &model)); err != nil {
			return err
		}
		trees = newModel(model, m.numThreads)
		if classification {
			if err := s.giveClasses(trees, classes[0], classes[1]); err != nil {
				trees.Close()
				trees = nil
				return err
			}
		}
		return nil
	})
	return trees, err
}

// SetNumThreads sets the number of threads of predictions; the results do not depend on it.
func (m *ExtendedModel) SetNumThreads(n int) {
	m.mu.Lock()
	defer m.mu.Unlock()
	m.numThreads = n
}

// SetVerbose sets whether predictions warn on the standard error, as R does, of features of new data that the training data did not have, which are
// ignored (NewDataWarning): at first as Options.Verbose, false for a model from a file.
func (m *ExtendedModel) SetVerbose(verbose bool) {
	m.mu.Lock()
	defer m.mu.Unlock()
	m.verbose = verbose
}

func (m *ExtendedModel) newDataWarning(table *C.bart_table) func(buffer *C.char, size *C.size_t) C.bart_status {
	return func(buffer *C.char, size *C.size_t) C.bart_status {
		return C.bart_extended_new_data_warning(m.model, table, buffer, size)
	}
}

// NewDataWarning returns R's warning about features of new data that the training data did not have, which predictions ignore; "" if there are none.
func (m *ExtendedModel) NewDataWarning(x *Table) (text string, err error) {
	err = m.use(context.Background(), func(s *session) error {
		table, err := s.table(x)
		if err != nil {
			return err
		}
		text, err = s.text(m.newDataWarning(table))
		return err
	})
	return text, err
}

func (m *ExtendedModel) results(ctx context.Context, x *Table, f func(s *session, table *C.bart_table, threads C.int32_t, out **C.bart_results) C.bart_status) (Results, error) {
	var r Results
	err := m.use(ctx, func(s *session) error {
		threads, err := int32Of("the number of threads", m.numThreads)
		if err != nil {
			return err
		}
		var table *C.bart_table
		if x != nil {
			if table, err = s.table(x); err != nil {
				return err
			}
			if m.verbose {
				if err := s.warn(m.newDataWarning(table)); err != nil {
					return err
				}
			}
		}
		r, err = s.results(func(out **C.bart_results) C.bart_status { return f(s, table, threads, out) })
		return err
	})
	return r, err
}

// Predict returns the predictions at the rows of x, which needs every column of the training data. A group that the training data did not have has the
// intercept 0, and the variance of the intercepts as further noise. The results: mean (the response, the probability of the second class, or the latent mean
// of an ordinal model), lower, upper (its credible interval); regression: y_hat (the prediction, here the mean) and, of a model of the logarithm of the response, unreliable_means (one
// number: of how many rows a few extreme draws rule the mean, which can then be far too large, see PredictVia), prediction_lower, prediction_upper (the interval of a new response), sd_mean
// (the posterior mean of the standard deviation of the noise), but not of a Quantile; ordinal: class_probs (rows x levels), class (the number of the most probable level, from
// 0). With keepDraws also draws (rows x draws), sd_draws (regression) and class_draws (ordinal, rows x (draws * levels), level after level).
func (m *ExtendedModel) Predict(ctx context.Context, x *Table, confLevel float64, keepDraws bool) (Results, error) {
	return m.PredictVia(ctx, x, confLevel, keepDraws, ViaMean)
}

// PredictVia is Predict where the prediction y_hat of a regression is the mean, the median or the mode of the posterior draws (R's summarize_posterior_via). For a model of the logarithm of
// the response whose noise depends on the predictors take the median: the posterior mean of such a model does not exist, and a few extreme draws can make the average far too large.
// unreliable_means says at how many rows they do (only with the mean), and a model that is verbose (SetVerbose) writes R's warning to the standard error. Classification and ordinal
// models take only the mean.
func (m *ExtendedModel) PredictVia(ctx context.Context, x *Table, confLevel float64, keepDraws bool, summarizePosteriorVia SummarizePosteriorVia) (Results, error) {
	if x == nil {
		return nil, errNil
	}
	r, err := m.results(ctx, x, func(_ *session, table *C.bart_table, threads C.int32_t, out **C.bart_results) C.bart_status {
		return C.bart_extended_predict_via(m.model, table, C.double(confLevel), flag(keepDraws), C.int32_t(summarizePosteriorVia), threads, out)
	})
	if err != nil {
		return nil, err
	}
	err = m.use(ctx, func(s *session) error {
		if !m.verbose {
			return nil
		}
		return s.warnOfUnreliableMeans(r, x.numRows)
	})
	return r, err
}

// QuantileTestPredictions are the predictions of a model of a quantile for data whose response is known, and their errors: what ExtendedModel.BartPredictForTestData returns.
type QuantileTestPredictions struct {
	// YHat are the predicted quantiles, and E the errors, the response minus them.
	YHat, E []float64
	QuantileErrors
}

// BartPredictForTestData is R's bart_predict_for_test_data() of a model of a Quantile: it predicts at the rows of newData, compares with their response newY, made by Values, and
// returns both. SummaryValues with HeldOutData has the errors of the other models.
func (m *ExtendedModel) BartPredictForTestData(ctx context.Context, newData *Table, newY Response) (*QuantileTestPredictions, error) {
	return m.BartPredictForTestDataVia(ctx, newData, newY, ViaMean)
}

// BartPredictForTestDataVia is BartPredictForTestData with the mean, the median or the mode of the posterior draws of the quantile as the predictions. The errors are those of these
// predictions.
func (m *ExtendedModel) BartPredictForTestDataVia(ctx context.Context, newData *Table, newY Response, summarizePosteriorVia SummarizePosteriorVia) (*QuantileTestPredictions, error) {
	if newY.err != nil {
		return nil, newY.err
	}
	quantile := m.Quantile()
	if math.IsNaN(quantile) && m.Kind() != 0 { // 0: the model is closed, which Predict says
		return nil, invalid("BartPredictForTestData is for quantile models here: SummaryValues with HeldOutData has the errors of the others")
	}
	if newY.classification {
		return nil, invalid("the model is a regression, and newY has classes")
	}
	if err := sameRows("newY", len(newY.y), newData); err != nil {
		return nil, err
	}
	r, err := m.PredictVia(ctx, newData, 0.95, false, summarizePosteriorVia)
	if err != nil {
		return nil, err
	}
	out := &QuantileTestPredictions{YHat: r.Values("y_hat")}
	for i, v := range out.YHat {
		out.E = append(out.E, newY.y[i]-v)
	}
	out.QuantileErrors, err = errorsOfQuantile(newY.y, out.YHat, quantile)
	return out, err
}

// BartMachineGetSdPosterior returns R's bart_machine_get_sd_posterior(): the posterior draws of the standard deviation of the noise at the rows of x, which only
// a model with Heteroskedastic noise has: a row per row of x and a column per draw. R's sd_hat is the mean over the draws.
// This is the noise of such a model. The sigsq of its summary is not: it is a constant, the squared range of the
// responses, so it can be far above their variance.
func (m *ExtendedModel) BartMachineGetSdPosterior(ctx context.Context, x *Table) (*Matrix[float64], error) {
	if !m.IsHeteroskedastic() && m.Kind() != 0 { // 0: the model is closed, which Predict says
		return nil, invalid("This model was not built with Heteroskedastic = true.")
	}
	r, err := m.Predict(ctx, x, 0.95, true)
	if err != nil {
		return nil, err
	}
	return r.Get("sd_draws").Matrix(), nil
}

// PredictClass returns the class at every row of x: of an ordinal model the most probable level, of a classification the second class where its probability
// is more than probRuleClass.
func (m *ExtendedModel) PredictClass(ctx context.Context, x *Table, probRuleClass float64) ([]string, error) {
	r, err := m.Predict(ctx, x, 0.95, false)
	if err != nil {
		return nil, err
	}
	classes := m.Classes()
	if len(classes) == 0 {
		return nil, invalid("a regression model has no classes")
	}
	codes := r.Values("class")
	if codes == nil {
		for _, p := range r.Values("mean") {
			code := 0.0
			if p > probRuleClass {
				code = 1
			}
			codes = append(codes, code)
		}
	}
	out := make([]string, len(codes))
	for i, k := range codes {
		out[i] = classes[int(k)]
	}
	return out, nil
}

// GetLinearPart returns R's get_linear_part(): the draws of what the model has of beta (draws x linear covariates, per unit of each), random_intercepts (draws x
// groups) and tau_sq (their variance), on the scale of the response (the probit scale for classes).
func (m *ExtendedModel) GetLinearPart() (Results, error) {
	return m.results(context.Background(), nil, func(_ *session, _ *C.bart_table, _ C.int32_t, out **C.bart_results) C.bart_status {
		return C.bart_extended_linear_part(m.model, out)
	})
}

// GetCutpoints returns R's get_cutpoints() of an ordinal model: a row per draw and a column per cutpoint, one less than the levels.
func (m *ExtendedModel) GetCutpoints() (*Matrix[float64], error) {
	r, err := m.results(context.Background(), nil, func(_ *session, _ *C.bart_table, _ C.int32_t, out **C.bart_results) C.bart_status {
		return C.bart_extended_cutpoints(m.model, out)
	})
	if err != nil {
		return nil, err
	}
	return r.Get("cutpoints").Matrix(), nil
}

// GetErrorDensity returns R's get_error_density() of a model with nonparametric errors: the density of the errors y - E(y | x), on the scale of the response, at the points of
// grid; nil: at 201 equally spaced points between the 0.001 and the 0.999 quantile of an error. The results: grid; density, its posterior mean, which is the predictive
// density of an error; intervals (points x 2), its credible intervals of level confLevel; density_posterior_samples (points x draws); and by draw num_clusters, the
// number of clusters of the training rows, and concentration.
func (m *ExtendedModel) GetErrorDensity(ctx context.Context, grid []float64, confLevel float64) (Results, error) {
	if grid != nil && len(grid) == 0 {
		return nil, invalid("the grid must have a point")
	}
	return m.results(ctx, nil, func(s *session, _ *C.bart_table, threads C.int32_t, out **C.bart_results) C.bart_status {
		var at *C.double // NULL: the engine's points
		if grid != nil {
			at = s.numbers(grid)
		}
		return C.bart_extended_error_density(m.model, at, C.int32_t(len(grid)), C.double(confLevel), threads, out)
	})
}

// AFTOptions are those of BartMachineAftSurvival. Start from DefaultAFTOptions; nil means the defaults.
type AFTOptions struct {
	// LogScale: the response of the model is the logarithm of the time; else the time itself.
	LogScale bool
	// RmstHorizon is the end of the restricted mean survival time (R's rmst_horizon); NaN: the last of the times.
	RmstHorizon float64
	ConfLevel   float64
	// KeepDraws also gives the draws median and rmst (rows x draws).
	KeepDraws bool
}

// DefaultAFTOptions returns the defaults of R's bart_machine_aft_survival().
func DefaultAFTOptions() *AFTOptions {
	return &AFTOptions{LogScale: true, RmstHorizon: math.NaN(), ConfLevel: 0.95}
}

// BartMachineAftSurvival returns R's bart_machine_aft_survival(): the survival curves of a censored model at increasing times, for the rows of x. The results: times,
// survival_mean, survival_lower, survival_upper (times x rows), median_estimate, ..., rmst_mean, ..., average_rmst_mean, ..., rmst_horizon,
// average_survival_mean, ...
func (m *ExtendedModel) BartMachineAftSurvival(ctx context.Context, x *Table, times []float64, o *AFTOptions) (Results, error) {
	if x == nil {
		return nil, errNil
	}
	if o == nil {
		o = DefaultAFTOptions()
	}
	return m.results(ctx, x, func(s *session, table *C.bart_table, threads C.int32_t, out **C.bart_results) C.bart_status {
		return C.bart_extended_aft_survival(m.model, table, s.numbers(times), C.int32_t(len(times)), flag(o.LogScale), C.double(o.RmstHorizon), C.double(o.ConfLevel),
			flag(o.KeepDraws), threads, out)
	})
}

// FitResults returns what only fitting gives, at the training rows; it is empty after loading: in_sample_mean and, for an ordinal model, class_probs, class
// (from 0) and misclassification_error; of a quantile check_loss, PseudoR1 and share_below.
func (m *ExtendedModel) FitResults() (Results, error) {
	return m.results(context.Background(), nil, func(_ *session, _ *C.bart_table, _ C.int32_t, out **C.bart_results) C.bart_status {
		return C.bart_extended_fit_results(m.model, out)
	})
}

// Summary returns R's summary() (and print()) of the model, line for line.
// With test data, one HeldOutData, it also has the held-out errors.
func (m *ExtendedModel) Summary(test ...HeldOutData) (text string, err error) {
	err = m.use(context.Background(), func(s *session) error {
		text, err = s.text(func(buffer *C.char, size *C.size_t) C.bart_status {
			return C.bart_extended_summary(m.model, buffer, size)
		})
		return err
	})
	if err != nil {
		return "", err
	}
	_, text, err = m.heldOut(test, text)
	return text, err
}

// ---- Bayesian causal forests

// BCFOptions are the settings of BartMachineBcf besides those of mu. Start from DefaultBCFOptions; nil means the defaults.
type BCFOptions struct {
	// NumEffectTrees are the trees of the effect b(x); EffectAlpha, EffectBeta and EffectK their prior, which makes them shallower than those of mu.
	NumEffectTrees                   int
	EffectAlpha, EffectBeta, EffectK float64
	// Propensity has a score per row, between 0 and 1; nil: they are estimated by a probit model of the treatment.
	Propensity []float64
	// OverlapRule and OverlapCut flag the units without overlap, and ExcludeFlagged leaves them out of the averages, as in WrapperOptions.
	OverlapRule    OverlapRule
	OverlapCut     float64
	ExcludeFlagged bool
	// ConfLevel of the intervals at the training rows
	ConfLevel float64
	// Impute (the default): missing values of a covariate are imputed: each covariate that has some is predicted from the other covariates by a model (of 250 samples) of the rows that have
	// it, a number by its posterior mean and a factor by its most probable level among the 10 most frequent. Never from the treatment or the response, which would bias the effects. These models also
	// impute new data. The uncertainty of the imputed values is not part of that of the effects. If false, missing values are an error. The models are in the BCFModel, not in
	// its file: a model read from it needs new data without missing values. (BartMachineCausal can also let the trees use the missing values: Options.UseMissingData.)
	Impute bool
}

func bcfDefaults() (o C.bart_options, b C.bart_bcf_options) {
	C.bart_bcf_options_default(&o, C.sizeof_bart_options, &b, C.sizeof_bart_bcf_options)
	return o, b
}

// DefaultBCFOptions returns the defaults of the engine, which are R's.
func DefaultBCFOptions() *BCFOptions {
	_, c := bcfDefaults()
	b := &BCFOptions{NumEffectTrees: int(c.num_effect_trees), EffectAlpha: float64(c.effect_alpha), EffectBeta: float64(c.effect_beta), EffectK: float64(c.effect_k),
		OverlapCut: float64(c.overlap_cut), ExcludeFlagged: c.exclude_flagged != 0, ConfLevel: float64(c.conf_level), Impute: c.impute != 0}
	if c.overlap_chisq != 0 {
		b.OverlapRule = OverlapChisq
	}
	return b
}

// DefaultBCFModelOptions returns the defaults of the Options of BartMachineBcf, those of mu, which are R's of bart_machine_bcf(): more trees and a longer burn-in than
// DefaultOptions.
func DefaultBCFModelOptions() *Options {
	o, _ := bcfDefaults()
	return optionsOf(&o)
}

// bcfProblem prepares the arguments that the functions of the engine for a Bayesian causal forest share, and prints what R prints first.
func bcfProblem(ctx context.Context, x *Table, treatment, y []float64, opts *Options, b *BCFOptions,
	f func(s *session, p *data, treatment *C.double, c *C.bart_bcf_options) error) error {
	if b == nil {
		b = DefaultBCFOptions()
	}
	if err := opts.noIllustrations("Bayesian causal forests"); err != nil {
		return err
	}
	if err := sameRows("treatment", len(treatment), x); err != nil {
		return err
	}
	if b.Propensity != nil {
		if err := sameRows("the propensity scores", len(b.Propensity), x); err != nil {
			return err
		}
	}
	return problem(ctx, x, Values(y), opts, func(s *session, p *data) error {
		_, defaults := bcfDefaults()
		c := &defaults
		var err error
		if c.num_effect_trees, err = int32Of("NumEffectTrees", b.NumEffectTrees); err != nil {
			return err
		}
		c.effect_alpha, c.effect_beta, c.effect_k = C.double(b.EffectAlpha), C.double(b.EffectBeta), C.double(b.EffectK)
		c.propensity_scores = s.numbers(b.Propensity)
		c.overlap_chisq, c.overlap_cut = flag(b.OverlapRule == OverlapChisq), C.double(b.OverlapCut)
		c.exclude_flagged, c.conf_level, c.impute = flag(b.ExcludeFlagged), C.double(b.ConfLevel), flag(b.Impute)
		if opts.Verbose {
			if err := s.say(func(buffer *C.char, size *C.size_t) C.bart_status { return C.bart_bcf_fit_messages(c, buffer, size) }); err != nil {
				return err
			}
		}
		return f(s, p, s.numbers(treatment), c)
	})
}

// BartMachineBcf builds a Bayesian causal forest (R's bart_machine_bcf(); Hahn, Murray and Carvalho 2020): y = mu(x, propensity) + b(x) treatment + noise, with a
// forest for mu, whose settings are opts (nil: DefaultBCFModelOptions, from which to start), and one of shallower trees for the effect b. treatment is 0 or
// 1 per row. Missing values of x are imputed (BCFOptions.Impute). A covariate of numbers called "propensity", as the column that the model adds, is called "x_propensity" in the
// trees, with a warning on the standard error; new data keep the name. Contexts and Options.Progress work as for BartMachine.
func BartMachineBcf(ctx context.Context, x *Table, treatment, y []float64, opts *Options, b *BCFOptions) (*BCFModel, error) {
	if opts == nil {
		opts = DefaultBCFModelOptions()
	}
	var m *BCFModel
	err := bcfProblem(ctx, x, treatment, y, opts, b, func(s *session, p *data, treatment *C.double, c *C.bart_bcf_options) error {
		var model *C.bart_bcf
		err := s.withProgress(opts.Progress, func(progress C.bart_progress, user unsafe.Pointer) C.bart_status {
			return C.bart_fit_bcf(p.table, treatment, p.y, p.options, c, p.numThreads, progress, user, &model)
		})
		if err == nil {
			m, err = s.fittedBCF(model, opts)
		}
		return err
	})
	return m, err
}

// fittedBCF takes the model of a fit, and gives its warning.
func (s *session) fittedBCF(model *C.bart_bcf, opts *Options) (*BCFModel, error) {
	m := new(BCFModel)
	m.set(model, opts.NumThreads, opts.Verbose)
	return m, s.warn(m.fitWarning)
}

// A BCFModel is a Bayesian causal forest, made by BartMachineBcf. Several goroutines can use it at once; Close or the garbage collector frees it.
type BCFModel struct {
	mu         sync.RWMutex
	model      *C.bart_bcf
	cleanup    runtime.Cleanup
	numThreads int
	verbose    bool
}

func (m *BCFModel) set(model *C.bart_bcf, numThreads int, verbose bool) {
	m.model, m.numThreads, m.verbose = model, numThreads, verbose
	m.cleanup = runtime.AddCleanup(m, func(model *C.bart_bcf) { C.bart_bcf_free(model) }, model)
}

// Close frees the model, after the calls that use it have returned. Later calls return ErrClosed. Closing twice is fine.
func (m *BCFModel) Close() error {
	m.mu.Lock()
	defer m.mu.Unlock()
	if m.model != nil {
		m.cleanup.Stop()
		C.bart_bcf_free(m.model)
		m.model = nil
	}
	return nil
}

func (m *BCFModel) use(ctx context.Context, f func(s *session) error) error {
	m.mu.RLock()
	defer m.mu.RUnlock()
	if m.model == nil {
		return ErrClosed
	}
	return run(ctx, f)
}

func (m *BCFModel) number(f func() C.int32_t) (n int) {
	m.mu.RLock()
	defer m.mu.RUnlock()
	if m.model != nil {
		n = int(f())
	}
	return n
}

// BartMachineSave writes the model (version 3 of the model file), which R's bart_machine_load() reads too.
func (m *BCFModel) BartMachineSave(path string) error {
	data, err := m.MarshalBinary()
	if err != nil {
		return err
	}
	return os.WriteFile(path, data, 0o644)
}

// MarshalBinary returns what BartMachineSave writes to a file.
func (m *BCFModel) MarshalBinary() (data []byte, err error) {
	err = m.use(context.Background(), func(s *session) error {
		data, err = s.bytes(func(buffer *C.uchar, size *C.size_t) C.bart_status {
			return C.bart_bcf_serialize(m.model, buffer, size)
		})
		return err
	})
	return data, err
}

// UnmarshalBinary replaces the model by the one in data, the bytes of a file of such a model; BartMachineLoad reads a file of any kind.
func (m *BCFModel) UnmarshalBinary(data []byte) error {
	var model *C.bart_bcf
	err := run(context.Background(), func(s *session) error {
		return s.check(C.bart_bcf_deserialize(bytesPointer(data), C.size_t(len(data)), &model))
	})
	if err != nil {
		return err
	}
	if err := m.Close(); err != nil {
		return err
	}
	m.mu.Lock()
	defer m.mu.Unlock()
	m.set(model, runtime.GOMAXPROCS(0), false)
	return nil
}

// Kind returns KindBCF.
func (m *BCFModel) Kind() Kind { return KindBCF }

// NumSamples returns the number of posterior draws, NumTrees the trees of mu and NumEffectTrees those of the effect.
func (m *BCFModel) NumSamples() int {
	return m.number(func() C.int32_t { return C.bart_bcf_num_samples(m.model) })
}
func (m *BCFModel) NumTrees() int {
	return m.number(func() C.int32_t { return C.bart_bcf_num_trees(m.model) })
}
func (m *BCFModel) NumEffectTrees() int {
	return m.number(func() C.int32_t { return C.bart_bcf_num_effect_trees(m.model) })
}

// EstimatedPropensity reports whether the model has a model of the propensity score; false: it was given the scores.
func (m *BCFModel) EstimatedPropensity() bool {
	return m.number(func() C.int32_t { return C.bart_bcf_estimated_propensity(m.model) }) != 0
}

// TrainingColumns returns the columns of the covariates, which new data must have.
func (m *BCFModel) TrainingColumns() []TrainingColumn {
	m.mu.RLock()
	defer m.mu.RUnlock()
	if m.model == nil {
		return nil
	}
	columns := make([]TrainingColumn, C.bart_bcf_num_columns(m.model))
	for j := range columns {
		c := C.int32_t(j)
		columns[j].Name = C.GoString(C.bart_bcf_column_name(m.model, c))
		for l := range C.bart_bcf_column_num_levels(m.model, c) {
			columns[j].Levels = append(columns[j].Levels, C.GoString(C.bart_bcf_column_level(m.model, c, l)))
		}
	}
	return columns
}

// SetNumThreads sets the number of threads of BcfEffects; the results do not depend on it.
func (m *BCFModel) SetNumThreads(n int) {
	m.mu.Lock()
	defer m.mu.Unlock()
	m.numThreads = n
}

// SetVerbose sets whether BcfEffects warns on the standard error, as R does, of features of new data that the training data did not have, which are ignored
// (NewDataWarning): at first as Options.Verbose, false for a model from a file.
func (m *BCFModel) SetVerbose(verbose bool) {
	m.mu.Lock()
	defer m.mu.Unlock()
	m.verbose = verbose
}

// FitWarning returns what a fit warns of on the standard error, always: a covariate of numbers with the name of a column that the model adds is called x_<name> in the trees;
// new data keep the name. "": there is none.
func (m *BCFModel) FitWarning() (text string, err error) {
	err = m.use(context.Background(), func(s *session) error {
		text, err = s.text(m.fitWarning)
		return err
	})
	return text, err
}

func (m *BCFModel) fitWarning(buffer *C.char, size *C.size_t) C.bart_status {
	return C.bart_bcf_fit_warning(m.model, buffer, size)
}

func (m *BCFModel) newDataWarning(table *C.bart_table) func(buffer *C.char, size *C.size_t) C.bart_status {
	return func(buffer *C.char, size *C.size_t) C.bart_status {
		return C.bart_bcf_new_data_warning(m.model, table, buffer, size)
	}
}

// NewDataWarning returns R's warning about features of new data that the training data did not have, which BcfEffects ignores; "" if there are none.
func (m *BCFModel) NewDataWarning(x *Table) (text string, err error) {
	err = m.use(context.Background(), func(s *session) error {
		table, err := s.table(x)
		if err != nil {
			return err
		}
		text, err = s.text(m.newDataWarning(table))
		return err
	})
	return text, err
}

func (m *BCFModel) results(f func(out **C.bart_results) C.bart_status) (Results, error) {
	var r Results
	err := m.use(context.Background(), func(s *session) (err error) {
		r, err = s.results(f)
		return err
	})
	return r, err
}

// SummaryValues returns num_units, num_treated and ate_draws, the draws of the average effect over the training rows; of a model that is not from a file also
// averaged_ate_draws (over the units not left out), att_draws, atc_draws, estimates (3 x 4: ATE, ATT, ATC by mean, sd, lower, upper), num_averaged and num_flagged.
func (m *BCFModel) SummaryValues() (Results, error) {
	return m.results(func(out **C.bart_results) C.bart_status { return C.bart_bcf_results(m.model, out) })
}

// Summary returns R's print() of the model, line for line; SummaryValues gives the numbers.
func (m *BCFModel) Summary() (text string, err error) {
	err = m.use(context.Background(), func(s *session) error {
		text, err = s.text(func(buffer *C.char, size *C.size_t) C.bart_status {
			return C.bart_bcf_summary_text(m.model, buffer, size)
		})
		return err
	})
	return text, err
}

// FitResults returns what only fitting gives, at the training rows; it is empty after loading: cate_draws, cate_mean, cate_sd, cate_lower, cate_upper, mu_0,
// mu_1, sd_0, sd_1, sd_factual, sd_counterfactual, flagged, propensity.
func (m *BCFModel) FitResults() (Results, error) {
	return m.results(func(out **C.bart_results) C.bart_status { return C.bart_bcf_fit_results(m.model, out) })
}

// BcfEffects returns the effects at the rows of x (R's bcf_effects()), whose missing values are imputed if the fit imputed those of the same covariates: ate_draws (the draws of the mean effect over them), cate_draws (rows x draws), cate_mean,
// cate_sd, cate_lower, cate_upper, mu_0, mu_1, sd_0, sd_1. propensity: the rows' if the model was given scores, else nil.
func (m *BCFModel) BcfEffects(ctx context.Context, x *Table, propensity []float64, confLevel float64) (Results, error) {
	if propensity != nil {
		if err := sameRows("the propensity scores", len(propensity), x); err != nil {
			return nil, err
		}
	}
	var r Results
	err := m.use(ctx, func(s *session) error {
		table, err := s.table(x)
		if err != nil {
			return err
		}
		if m.verbose {
			if err := s.warn(m.newDataWarning(table)); err != nil {
				return err
			}
		}
		threads, err := int32Of("the number of threads", m.numThreads)
		if err != nil {
			return err
		}
		r, err = s.results(func(out **C.bart_results) C.bart_status {
			return C.bart_bcf_effects(m.model, table, s.numbers(propensity), C.double(confLevel), threads, out)
		})
		return err
	})
	return r, err
}
