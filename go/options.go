package bartmachine

// #include "bridge.h"
import "C"

import (
	"math"
	"runtime"
)

// A VarianceEstimate is what sigma^2 is estimated with, for the prior of the variance of the errors.
type VarianceEstimate int

const (
	// OLS is the mean squared error of ordinary least squares.
	OLS VarianceEstimate = C.BART_OLS
	// Variance is the variance of the response.
	Variance VarianceEstimate = C.BART_VARIANCE
)

// A ResponseTransform is what a regression models: the response or its logarithm.
type ResponseTransform int

const (
	// NoTransform models the response as it is.
	NoTransform ResponseTransform = C.BART_TRANSFORM_NONE
	// LogTransform models log(y), for a response above 0, and predicts on the scale of y.
	LogTransform ResponseTransform = C.BART_TRANSFORM_LOG
)

// ErrorPrior is the prior of nonparametric errors (R's error_prior), a Dirichlet-process mixture of normals. NaN, as in DefaultOptions, means that a part is not given: it then has
// the value of George et al. (2019). Q and Nu of the Options are not used with these errors.
type ErrorPrior struct {
	// Nu is the degrees of freedom of the prior of the variance of a cluster (10), above 2, and Q the probability that this variance is below the estimate of sigma^2
	// from the data (0.95).
	Nu, Q float64
	// MeanScale: the scale of the means of the clusters is the largest residual of the linear regression divided by this (10).
	MeanScale float64
	// MaxClusters: the prior of the concentration reaches up to the value with which about so many clusters are the most likely number (a tenth of the number of rows,
	// rounded down, at least 2). A whole number.
	MaxClusters float64
	// Power is the power of that prior (0.5).
	Power float64
	// Concentration is a fixed concentration (not given: it is sampled).
	Concentration float64
}

// DefaultErrorPrior returns a prior of which no part is given.
func DefaultErrorPrior() ErrorPrior {
	nan := math.NaN()
	return ErrorPrior{Nu: nan, Q: nan, MeanScale: nan, MaxClusters: nan, Power: nan, Concentration: nan}
}

// Options are the settings of a model. Start from DefaultOptions, which asks the engine, and change fields; the zero value is not valid. Where a
// function takes a *Options, nil means the defaults.
//
// The names are those of the R package bartMachine, whose help says more: https://kapelner.github.io/bartMachine/reference/bartMachine.html
//
// With a Seed and NumChains the model is the same on every machine and for every number of threads. Without NumChains there is
// a chain per thread, so the model depends on their number.
type Options struct {
	// NumTrees is the number of trees whose sum is the model.
	NumTrees int
	// NumBurnIn is the number of first iterations of every chain that are thrown away. Large data may need more than the default.
	NumBurnIn int
	// NumSamples is the number of posterior draws that are kept, over all chains. 0 (the default): 1500 for binary classification with a sampled k, else 1000.
	NumSamples int
	// Alpha and Beta are the prior of the trees: a node at depth d is split with probability Alpha (1 + d)^-Beta.
	Alpha, Beta float64
	// K says how strongly the leaves are shrunk towards the middle: more for a larger K. NaN, the engine's default: 5 with a Quantile, else 2.
	K float64
	// Q is the quantile of the prior of the variance of the errors at which its estimate lies, and Nu its degrees of freedom (regression).
	Q, Nu float64
	// MHProbSteps are the probabilities with which the sampler tries to grow, prune and change a tree.
	MHProbSteps [3]float64
	// NumChains is the number of independent chains; 0: one per thread.
	NumChains int
	// Thin: every Thin-th iteration is kept.
	Thin int
	// NumCuts: 0: splits are at the values of the data; otherwise at so many evenly spaced values.
	NumCuts int
	// DispersedStarts starts the chains at trees drawn from the prior.
	DispersedStarts bool
	// ChangeAnyNode lets the CHANGE step choose any split, not only those right above leaves.
	ChangeAnyNode bool
	// SampleK gives K a prior and samples it: Bool(true), Bool(false) (K fixed), or nil, the engine's default, which samples it for
	// classification only.
	SampleK *bool
	// Sparse is Linero's prior for many predictors of which few matter: Bool(true), Bool(false), or nil, the default of the model: on, but off for
	// BartMachineCausal, whose small average effects it shrinks.
	Sparse *bool
	// NumWarmStart of the first iterations grow whole trees at once, which finds good trees sooner.
	NumWarmStart int
	// FactorOrders: 0: an indicator per level of a factor; otherwise a factor becomes so many random orders of its levels, for many levels.
	FactorOrders int
	// UseMissingData lets the trees send missing values to the left or the right. Without it missing values are an error.
	UseMissingData bool
	// MissingIndicators also lets the trees split on whether a value is missing.
	MissingIndicators bool
	// SSqY is what sigma^2 is estimated with (regression), and SigSqEst an estimate to use instead of computing it. NaN: compute it.
	SSqY     VarianceEstimate
	SigSqEst float64
	// Seed is the seed of the random numbers, for example Seed(1). nil: a different model every time.
	Seed *int32
	// CovPriorVec says how often each column of the table is tried for splits, relative to the others. nil: equally often.
	CovPriorVec []float64
	// InteractionConstraints are groups of names of columns that may interact. Empty: all may.
	InteractionConstraints [][]string
	// NumThreads is the number of threads; at first GOMAXPROCS.
	NumThreads int
	// KeepLeafYAvg: the kept trees also hold the average response of the training rows in every leaf (R's keep_leaf_y_avg); it changes no draw,
	// and the model file never holds them.
	KeepLeafYAvg bool
	// ResponseTransform (R's response_transform) is NoTransform, the default, or LogTransform: a regression of log(y), y > 0, whose predictions, intervals and
	// errors of KFoldCv are on the scale of y. For BartMachineExtended, BartMachineExtendedCV and KFoldCv; everything else refuses it: give it log(y) as the
	// response.
	ResponseTransform ResponseTransform
	// Quantile, a probability strictly between 0 and 1, makes a regression of that quantile of the response instead of its mean, such as 0.5 for the median (quantile
	// BART); NaN, the default: none. For BartMachineExtended and KFoldCv, whose errors are then QuantileErrors; everything else refuses it. Not to be confused with Q.
	Quantile float64
	// NonparametricErrors (R's nonparametric_errors): the errors of a regression are not assumed normal. Their distribution, the same at every x, is a Dirichlet-process
	// mixture of normals, estimated with the trees. For BartMachineExtended, with linear covariates or without; everything else refuses it. See
	// ExtendedModel.GetErrorDensity.
	NonparametricErrors bool
	// ErrorPrior is the prior of nonparametric errors; set the fields that DefaultOptions leaves as NaN.
	ErrorPrior ErrorPrior
	// ConstantVarianceShare (R's constant_variance_share), for a model with ExtendedOptions.Heteroskedastic: the share of the burn-in, at least 0 and below 1, in which the
	// trees of the mean are fitted at a constant variance, before the variance forest gives the weights. 0, the default: none. Models of constant variance refuse it.
	ConstantVarianceShare float64
	// Verbose prints what R prints with verbose = TRUE: the messages of BartMachine, BartMachineMulticlass (FitMessages), BartMachineExtended, BartMachineOrdinal, BartMachineBcf and BartMachineCV to the standard output, and
	// R's warnings to the standard error: when variables cannot be selected with so few permutations, and, by predictions of the models made with it,
	// of features of new data that the training data did not have, which are ignored. Off by default. Progress reports what R prints of the
	// iterations. The models built on the fits (BartMachineCausal, ...) print nothing when they are fitted, as R.
	Verbose bool
	// PrintTreeIllustrations also draws the trees of the model that BartMachine, BartMachineCV, BartMachineExtended, BartMachineExtendedCV, BartMachineOrdinal or BartMachineOrdinalCV builds to PNG files in the working
	// directory, a file per posterior sample with its trees side by side: BART_sample_00001.png, BART_sample_00002.png, ... (R's print_tree_illustrations).
	// At a split is its rule, which sends a row to the left, at a leaf its value. This is slow, and there are as many files as samples: use it with few trees
	// and samples. As in R, models of three or more classes and those built on the fits (BartMachineCausal, ...) refuse it; what builds no model for the user
	// draws nothing. Off by default.
	PrintTreeIllustrations bool
	// Progress, if not nil, is called now and then with the share of the work that is done. An error stops the call, which returns that error.
	// It runs on the goroutine of the call, and must not end it with runtime.Goexit, as testing.T.FailNow does.
	Progress func(share float64) error
}

// Bool returns a pointer to b, for Options.SampleK and Options.Sparse.
func Bool(b bool) *bool { return &b }

// Seed returns a pointer to seed, for the field of Options.
func Seed(seed int32) *int32 { return &seed }

// DefaultOptions returns the defaults of the engine.
func DefaultOptions() *Options {
	var c C.bart_options
	C.bart_options_default(&c, C.sizeof_bart_options)
	return optionsOf(&c)
}

// optionsOf are defaults that the engine gave.
func optionsOf(c *C.bart_options) *Options {
	o := &Options{
		NumTrees: int(c.num_trees), NumBurnIn: int(c.num_burn_in), NumSamples: int(c.num_samples),
		Alpha: float64(c.alpha), Beta: float64(c.beta), K: float64(c.k), Q: float64(c.q), Nu: float64(c.nu),
		NumChains: int(c.num_chains), Thin: int(c.thin), NumCuts: int(c.num_cuts),
		DispersedStarts: c.dispersed_starts != 0, ChangeAnyNode: c.change_any_node != 0,
		NumWarmStart: int(c.num_warm_start), FactorOrders: int(c.factor_orders),
		UseMissingData: c.use_missing_data != 0, MissingIndicators: c.missing_indicators != 0,
		SSqY: VarianceEstimate(c.s_sq_y), SigSqEst: float64(c.sig_sq_est),
		NumThreads: runtime.GOMAXPROCS(0), KeepLeafYAvg: c.keep_leaf_y_avg != 0, ResponseTransform: ResponseTransform(c.response_transform),
		Quantile:            float64(c.quantile),
		ConstantVarianceShare: float64(c.constant_variance_share),
		NonparametricErrors: c.nonparametric_errors != 0, ErrorPrior: DefaultErrorPrior(),
	}
	for i, p := range c.mh_prob_steps {
		o.MHProbSteps[i] = float64(p)
	}
	if c.has_seed != 0 {
		o.Seed = Seed(int32(c.seed))
	}
	if c.sample_k >= 0 {
		o.SampleK = Bool(c.sample_k != 0)
	}
	if c.sparse >= 0 {
		o.Sparse = Bool(c.sparse != 0)
	}
	return o
}

func flag(b bool) C.int32_t {
	if b {
		return 1
	}
	return 0
}

// options makes the options of C for data in t.
func (s *session) options(o *Options, t *Table, classification bool) (*C.bart_options, error) {
	return s.optionsAdding(o, t, classification, nil)
}

// optionsAdding: added are the columns that a model built on the fits adds after those of t, which interaction groups may name.
func (s *session) optionsAdding(o *Options, t *Table, classification bool, added []string) (*C.bart_options, error) {
	c := new(C.bart_options)
	C.bart_options_default(c, C.sizeof_bart_options)
	c.classification = flag(classification)
	for _, v := range []struct {
		name string
		from int
		to   *C.int32_t
	}{
		{"NumTrees", o.NumTrees, &c.num_trees}, {"NumBurnIn", o.NumBurnIn, &c.num_burn_in}, {"NumSamples", o.NumSamples, &c.num_samples},
		{"NumChains", o.NumChains, &c.num_chains}, {"Thin", o.Thin, &c.thin}, {"NumCuts", o.NumCuts, &c.num_cuts},
		{"NumWarmStart", o.NumWarmStart, &c.num_warm_start}, {"FactorOrders", o.FactorOrders, &c.factor_orders}, {"SSqY", int(o.SSqY), &c.s_sq_y},
		{"ResponseTransform", int(o.ResponseTransform), &c.response_transform},
	} {
		var err error
		if *v.to, err = int32Of(v.name, v.from); err != nil {
			return nil, err
		}
	}
	c.alpha, c.beta, c.k, c.q, c.nu = C.double(o.Alpha), C.double(o.Beta), C.double(o.K), C.double(o.Q), C.double(o.Nu)
	c.quantile = C.double(o.Quantile)
	c.constant_variance_share = C.double(o.ConstantVarianceShare)
	for i, p := range o.MHProbSteps {
		c.mh_prob_steps[i] = C.double(p)
	}
	c.dispersed_starts, c.change_any_node = flag(o.DispersedStarts), flag(o.ChangeAnyNode)
	if o.SampleK != nil { // nil: the engine's default, which depends on the kind of model
		c.sample_k = flag(*o.SampleK)
	}
	if o.Sparse != nil { // nil: the same
		c.sparse = flag(*o.Sparse)
	}
	c.use_missing_data, c.missing_indicators = flag(o.UseMissingData), flag(o.MissingIndicators)
	c.keep_leaf_y_avg = flag(o.KeepLeafYAvg)
	c.nonparametric_errors = flag(o.NonparametricErrors)
	p := &o.ErrorPrior // NaN: not given, in C too
	c.error_prior_nu, c.error_prior_q, c.error_prior_mean_scale = C.double(p.Nu), C.double(p.Q), C.double(p.MeanScale)
	c.error_prior_max_clusters, c.error_prior_power, c.error_prior_concentration = C.double(p.MaxClusters), C.double(p.Power), C.double(p.Concentration)
	if !math.IsNaN(o.SigSqEst) {
		c.sig_sq_est = C.double(o.SigSqEst)
	}
	if o.Seed != nil {
		c.has_seed, c.seed = 1, C.int32_t(*o.Seed)
	}
	if o.CovPriorVec != nil {
		if len(o.CovPriorVec) != len(t.columns) {
			return nil, invalid("CovPriorVec has %d weights for %d columns", len(o.CovPriorVec), len(t.columns))
		}
		c.cov_prior_vec = s.numbers(o.CovPriorVec)
	}
	if len(o.InteractionConstraints) > 0 {
		starts, members := []int32{0}, make([]int32, 0, len(t.columns)+1)
		for _, group := range o.InteractionConstraints {
			columns, err := t.positionsAdding(group, added)
			if err != nil {
				return nil, err
			}
			members = append(members, columns...)
			starts = append(starts, int32(len(members)))
		}
		c.num_interaction_groups = C.int32_t(len(o.InteractionConstraints))
		c.interaction_group_starts = s.integers(starts)
		c.interaction_columns = s.integers(members[:max(1, len(members))]) // never NULL, which C would refuse
	}
	return c, nil
}
