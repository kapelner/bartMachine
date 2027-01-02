// The crash corpus in Go: runs the cases and writes what the package makes of them (../README.md has the format).
//
//	crashcorpus CORPUS_DIR RESULTS_FILE [FIRST_CASE]
package main

import (
	"context"
	"crypto/sha256"
	"fmt"
	"math"
	"os"
	"path/filepath"
	"slices"
	"strconv"
	"strings"

	bart "github.com/kapelner/bartMachine/go/v2"
)

var (
	ctx = context.Background()
	out *os.File
)

type column struct {
	name     string
	isFactor bool
	numbers  []float64
	codes    []int32
	levels   []string
}

type testCase struct {
	id                       int
	dataSet, model, function string
	arguments                map[string][]string
	constraints              [][]string
	eventTimes               [][]float64
	levels, labels           []string
	rows                     []int
	training, odd            []column
}

type prediction struct {
	name   string
	values []float64
}

func must[T any](v T, err error) T {
	if err != nil {
		fmt.Fprintln(os.Stderr, err)
		os.Exit(2)
	}
	return v
}

func float(s string) float64 { return must(strconv.ParseFloat(s, 64)) }
func integer(s string) int   { return must(strconv.Atoi(s)) }
func integer32(s string) int32 {
	return int32(must(strconv.ParseInt(s, 10, 32)))
}

func each[T any](values []string, f func(string) T) []T {
	converted := make([]T, len(values))
	for i, v := range values {
		converted[i] = f(v)
	}
	return converted
}

func read(path string) [][]string {
	lines := strings.Split(strings.TrimSuffix(string(must(os.ReadFile(path))), "\n"), "\n")
	return each(lines, func(line string) []string { return strings.Split(line, "\t") })
}

// readColumns reads the columns from the line after the head, until a line that is none
func readColumns(lines [][]string, at int) ([]column, int) {
	var columns []column
	for ; ; at++ {
		switch f := lines[at]; f[0] {
		case "number":
			columns = append(columns, column{name: f[1], numbers: each(f[2:], float)}) // NaN is a missing value
		case "factor":
			k := 3 + integer(f[2])
			columns = append(columns, column{name: f[1], isFactor: true, levels: f[3:k], codes: each(f[k:], integer32)})
		default:
			return columns, at
		}
	}
}

func readCases(path string) (cases []*testCase) {
	lines := read(path)
	for at := 0; at < len(lines); at++ {
		f := lines[at]
		c := &testCase{id: integer(f[1]), dataSet: f[2], model: f[3], function: f[4], arguments: map[string][]string{}}
		for at++; lines[at][0] != "end"; {
			f = lines[at]
			at++
			switch f[0] {
			case "training":
				c.training, at = readColumns(lines, at)
			case "odd":
				c.odd, at = readColumns(lines, at)
			case "rows":
				c.rows = each(f[1:], integer)
			case "events", "groups":
				for range integer(f[2]) {
					if f[0] == "events" {
						c.eventTimes = append(c.eventTimes, each(lines[at][1:], float))
					} else {
						c.constraints = append(c.constraints, lines[at][1:])
					}
					at++
				}
			case "classes":
				k := 3 + integer(f[2])
				c.levels = f[3:k]
				c.labels = each(f[k:], func(code string) string { return c.levels[integer(code)] })
			default:
				c.arguments[f[1]] = f[2:]
			}
		}
		cases = append(cases, c)
	}
	return cases
}

func table(columns []column) *bart.Table {
	t := bart.NewTable()
	for _, c := range columns {
		if c.isFactor {
			t.FactorCodes(c.name, c.codes, c.levels)
		} else {
			t.Numbers(c.name, c.numbers)
		}
	}
	return t
}

// settings are the arguments of a case in the forms of the package.
type settings struct {
	o                           *bart.Options
	e                           *bart.ExtendedOptions
	m                           *bart.MulticlassOptions
	w                           *bart.WrapperOptions
	b                           *bart.BCFOptions
	cv                          *bart.CVOptions
	y, treatment, time, endTime []float64
	event                       []int32
}

func (s settings) response(c *testCase) bart.Response {
	if c.labels != nil {
		return bart.ClassesOf(c.labels, c.levels[0]) // R predicts the probability of the first level
	}
	return bart.Values(s.y)
}

func settingsOf(c *testCase, numThreads int) settings {
	o := bart.DefaultOptions()
	if c.function == "bart_machine_bcf" {
		o = bart.DefaultBCFModelOptions()
	}
	o.NumThreads, o.InteractionConstraints = numThreads, c.constraints
	e, m, w, b, cv := bart.DefaultExtendedOptions(), bart.DefaultMulticlassOptions(), bart.DefaultWrapperOptions(), bart.DefaultBCFOptions(), bart.DefaultCVOptions()
	var y, treatment, time, endTime []float64
	var event []int32
	for name, v := range c.arguments {
		flag := v[0] == "1"
		unknown := false
		switch name {
		case "y":
			y = each(v, float)
		case "treatment":
			treatment = each(v, float)
		case "time":
			time = each(v, float)
		case "end_time":
			endTime = each(v, float)
		case "event":
			event = each(v, integer32)
		case "num_trees":
			o.NumTrees = integer(v[0])
		case "num_burn_in":
			o.NumBurnIn = integer(v[0])
		case "num_samples":
			o.NumSamples = integer(v[0])
		case "num_chains":
			o.NumChains = integer(v[0])
		case "num_cuts":
			o.NumCuts = integer(v[0])
		case "num_warm_start":
			o.NumWarmStart = integer(v[0])
		case "factor_orders":
			o.FactorOrders = integer(v[0])
		case "thin":
			o.Thin = integer(v[0])
		case "seed":
			o.Seed = bart.Seed(integer32(v[0]))
		case "alpha":
			o.Alpha = float(v[0])
		case "beta":
			o.Beta = float(v[0])
		case "k":
			o.K = float(v[0])
		case "q":
			o.Q = float(v[0])
		case "nu":
			o.Nu = float(v[0])
		case "sig_sq_est":
			o.SigSqEst = float(v[0])
		case "mh_prob_steps":
			o.MHProbSteps = [3]float64(each(v, float))
		case "cov_prior_vec":
			o.CovPriorVec = each(v, float)
		case "keep_leaf_y_avg":
			o.KeepLeafYAvg = flag
		case "quantile":
			o.Quantile = float(v[0])
		case "change_any_node":
			o.ChangeAnyNode = flag
		case "dispersed_starts":
			o.DispersedStarts = flag
		case "missing_indicators":
			o.MissingIndicators = flag
		case "nonparametric_errors":
			o.NonparametricErrors = flag
		case "sample_k":
			o.SampleK = bart.Bool(flag)
		case "sparse":
			o.Sparse = bart.Bool(flag)
		case "use_missing_data":
			o.UseMissingData = flag
		case "s_sq_y":
			kind, known := map[string]bart.VarianceEstimate{"mse": bart.OLS, "mse_df": bart.OLSDf, "var": bart.Variance}[v[0]]
			o.SSqY, unknown = kind, !known
		case "response_transform":
			o.ResponseTransform, unknown = bart.LogTransform, v[0] != "log"
		case "censored":
			e.Censored = each(v, func(s string) bool { return s == "1" })
		case "heteroskedastic":
			e.Heteroskedastic = flag
		case "num_variance_trees":
			e.NumVarianceTrees = integer(v[0])
		case "variance_prior_sd":
			e.VariancePriorSD = float(v[0])
		case "linear_covariates":
			e.LinearCovariates = v
		case "random_intercepts":
			e.RandomIntercepts = v[0]
		case "ordinal_link":
			e.OrdinalLink, unknown = bart.CloglogLink, v[0] != "cloglog" && v[0] != "probit"
			if v[0] == "probit" {
				e.OrdinalLink = bart.ProbitLink
			}
		case "multiclass_method":
			methods := map[string]bart.MulticlassMethod{"sequential": bart.Sequential, "probit_independent": bart.ProbitIndependent, "probit": bart.Probit, "logit": bart.Logit}
			method, known := methods[v[0]]
			m.MulticlassMethod, unknown = method, !known
		case "family":
			w.Family, unknown = bart.NegativeBinomial, v[0] != "negative_binomial" && v[0] != "poisson"
			if v[0] == "poisson" {
				w.Family = bart.Poisson
			}
		case "prior_sd":
			w.PriorSD = float(v[0])
		case "dispersion_prior":
			w.DispersionPrior = [2]float64(each(v, float))
		case "log_transform":
			w.LogTransform = flag
		case "conf_level":
			w.ConfLevel, b.ConfLevel = float(v[0]), float(v[0])
		case "num_time_points":
			w.NumTimePoints = integer(v[0])
		case "exposure":
			w.Exposure = each(v, float)
		case "num_effect_trees":
			b.NumEffectTrees = integer(v[0])
		case "effect_alpha":
			b.EffectAlpha = float(v[0])
		case "effect_beta":
			b.EffectBeta = float(v[0])
		case "effect_k":
			b.EffectK = float(v[0])
		case "impute":
			b.Impute = flag
		case "num_trees_cvs":
			cv.NumTreesCVs = each(v, integer)
		case "k_cvs":
			cv.KCVs = each(v, float)
		case "nu_cvs":
			cv.NuQCVs = [][2]float64{{float(v[0]), float(c.arguments["q_cvs"][0])}}
		case "q_cvs": // with nu_cvs
		case "folds_vec":
			cv.Folds = bart.Folds{FoldsVec: each(v, integer32)}
		default:
			unknown = true
		}
		if unknown {
			panic(fmt.Sprintf("the runner does not know the argument %s = %q", name, v))
		}
	}
	return settings{o, e, m, w, b, cv, y, treatment, time, endTime, event}
}

func fit(c *testCase, columns []column, numThreads int) (bart.AnyModel, error) {
	s := settingsOf(c, numThreads)
	x, response, o := table(columns), s.response(c), s.o
	switch c.function {
	case "bart_machine":
		return bart.BartMachine(ctx, x, response, o)
	case "bart_machine_cv":
		fit, err := bart.BartMachineCV(ctx, x, response, o, s.cv)
		if err != nil {
			return nil, err
		}
		return fit.Model, nil
	case "bart_machine_extended":
		return bart.BartMachineExtended(ctx, x, response, o, s.e)
	case "bart_machine_ordinal":
		return bart.BartMachineOrdinal(ctx, x, c.labels, c.levels, o, s.e)
	case "bart_machine_multiclass":
		return bart.BartMachineMulticlass(ctx, x, c.labels, o, s.m)
	case "bart_machine_bcf":
		return bart.BartMachineBcf(ctx, x, s.treatment, s.y, o, s.b)
	case "bart_machine_causal":
		return bart.BartMachineCausal(ctx, x, s.treatment, s.y, o, s.w)
	case "bart_machine_survival":
		return bart.BartMachineSurvival(ctx, x, s.time, s.event, o, s.w)
	case "bart_machine_competing_risks":
		return bart.BartMachineCompetingRisks(ctx, x, s.time, s.event, o, s.w)
	case "bart_machine_recurrent":
		return bart.BartMachineRecurrent(ctx, x, c.eventTimes, s.endTime, o, s.w)
	case "bart_machine_hurdle":
		return bart.BartMachineHurdle(ctx, x, s.y, o, s.w)
	case "bart_machine_count":
		return bart.BartMachineCount(ctx, x, s.y, o, s.w)
	}
	return must[bart.AnyModel](nil, fmt.Errorf("the corpus has the function %s", c.function)), nil
}

func byRow(rows int, values []float64) []float64 {
	transposed := make([]float64, 0, len(values))
	for i := range rows {
		for k := i; k < len(values); k += rows {
			transposed = append(transposed, values[k])
		}
	}
	return transposed
}

// picked returns those of the results that there are. Their first dimension is the fastest: the times of the survival curves, as wanted, and the rows of class_probs.
func picked(results bart.Results, err error, names ...string) ([]prediction, error) {
	var p []prediction
	for _, name := range names {
		if a := results.Get(name); err == nil && a != nil {
			if name == "class_probs" {
				p = append(p, prediction{name, byRow(a.Dims[0], a.Values)})
			} else {
				p = append(p, prediction{name, a.Values})
			}
		}
	}
	return p, err
}

func ends(name string, intervals []bart.Interval) []prediction {
	lower, upper := make([]float64, len(intervals)), make([]float64, len(intervals))
	for i, v := range intervals {
		lower[i], upper[i] = v.Lower, v.Upper
	}
	return []prediction{{name + "lower", lower}, {name + "upper", upper}}
}

func predictions(c *testCase, model bart.AnyModel, columns []column) ([]prediction, error) {
	x := table(columns)
	switch m := model.(type) {
	case *bart.Model:
		credible, err := m.CalcCredibleIntervals(ctx, x, 0.95)
		if err != nil {
			return nil, err
		}
		mean, err := m.Predict(ctx, x)
		if err != nil {
			return nil, err
		}
		p := append([]prediction{{"mean", mean}}, ends("", credible)...)
		if !m.IsClassification() {
			intervals, err := m.CalcPredictionIntervals(ctx, x, 0.95, 0)
			if err != nil {
				return nil, err
			}
			p = append(p, ends("prediction_", intervals)...)
		}
		return p, nil
	case *bart.MulticlassModel:
		mean, err := m.Predict(ctx, x)
		if err != nil {
			return nil, err
		}
		return []prediction{{"mean", byRow(mean.Rows, mean.Data)}}, nil
	case *bart.ExtendedModel:
		r, err := m.Predict(ctx, x, 0.95, false)
		if c.function == "bart_machine_ordinal" {
			return picked(r, err, "class_probs")
		}
		return picked(r, err, "mean", "lower", "upper", "prediction_lower", "prediction_upper")
	case *bart.BCFModel:
		r, err := m.BcfEffects(ctx, x, nil, 0.95)
		return picked(r, err, "cate_mean", "cate_lower", "cate_upper")
	}
	m, level := model.(*bart.WrapperModel), 0.95
	if v := c.arguments["conf_level"]; v != nil { // as R: that of the fit
		level = float(v[0])
	}
	switch c.function {
	case "bart_machine_causal":
		r, err := m.PredictCausal(ctx, x, nil, level)
		return picked(r, err, "cate_mean", "mu_0", "mu_1")
	case "bart_machine_survival":
		r, err := m.PredictSurvival(ctx, x, math.NaN(), level)
		return picked(r, err, "survival_mean", "survival_lower", "survival_upper")
	case "bart_machine_competing_risks":
		r, err := m.PredictSurvival(ctx, x, math.NaN(), level)
		return picked(r, err, "survival_mean", "incidence_mean")
	case "bart_machine_recurrent":
		var histories [][]float64
		var endTime []float64
		for _, i := range c.rows {
			histories, endTime = append(histories, c.eventTimes[i]), append(endTime, float(c.arguments["end_time"][i]))
		}
		r, err := m.PredictRecurrent(ctx, x, histories, endTime, level)
		return picked(r, err, "expected_mean")
	case "bart_machine_hurdle":
		r, err := m.PredictHurdle(ctx, x, level, nil, false)
		return picked(r, err, "mean", "lower", "upper", "pi_lower", "pi_upper")
	}
	r, err := m.PredictCount(ctx, x, []float64{1}, level, false)
	return picked(r, err, "mean", "lower", "upper", "pi_lower", "pi_upper", "prob_zero")
}

func floats[T int | int32](values []T) []float64 {
	converted := make([]float64, len(values))
	for i, v := range values {
		converted[i] = float64(v)
	}
	return converted
}

func tested(checks *bart.AssumptionChecks) []prediction {
	statistic, p := prediction{name: "statistic"}, prediction{name: "p_value"}
	for _, t := range checks.Tests {
		statistic.values, p.values = append(statistic.values, t.Statistic), append(p.values, t.PValue)
	}
	return []prediction{statistic, p}
}

func permuted(t *bart.PermutationTest, err error) ([]prediction, error) {
	if err != nil {
		return nil, err
	}
	return []prediction{{"fit", []float64{t.Fit}}, {"permuted_fits", t.PermutedFits}, {"p_value", []float64{t.PValue}}}, nil
}

// analysis returns the results of an analysis function, a matrix column by column, on one thread as R's: refits of a classification have a chain per thread.
func analysis(c *testCase, m *bart.Model, columns []column, name string, values []string) ([]prediction, error) {
	m.SetNumThreads(1)
	s, x, one := settingsOf(c, 1), table(columns), bart.Seed(1)
	y, o := s.response(c), s.o
	switch name {
	case "get_var_counts_over_chain":
		splits, err := m.GetVarCountsOverChain(bart.CountSplits)
		if err != nil {
			return nil, err
		}
		trees, err := m.GetVarCountsOverChain(bart.CountTrees)
		if err != nil {
			return nil, err
		}
		return []prediction{{"splits", floats(splits.Data)}, {"trees", floats(trees.Data)}}, nil
	case "get_var_props_over_chain":
		splits, err := m.GetVarPropsOverChain(bart.CountSplits)
		if err != nil {
			return nil, err
		}
		trees, err := m.GetVarPropsOverChain(bart.CountTrees)
		return []prediction{{"splits", splits}, {"trees", trees}}, err
	case "get_sigsqs":
		sigsqs, err := m.GetSigsqs()
		return []prediction{{"sigsqs", sigsqs}}, err
	case "bart_machine_convergence_diagnostics":
		options := bart.DefaultConvergenceOptions()
		options.NumRows = 5
		d, err := m.BartMachineConvergenceDiagnostics(ctx, x, options)
		if err != nil {
			return nil, err
		}
		return picked(d.Results, nil, "rhat", "ess_bulk", "ess_tail", "geweke_z_max", "max_rhat")
	case "check_assumption_homoskedasticity":
		options := bart.DefaultHomoskedasticityOptions()
		options.NumPermutations, options.NumTrees, options.Seed, options.Plot = 3, 5, one, false
		t, err := m.CheckAssumptionHomoskedasticity(ctx, x, options)
		if err != nil {
			return nil, err
		}
		return append(tested(t), prediction{"residuals", t.Residuals}), nil
	case "check_assumption_independence":
		options := bart.DefaultIndependenceOptions()
		options.NumPermutations, options.BARTPermutations, options.NumTrees, options.Seed = 9, 3, 5, one
		for i := m.NumRows(); i > 0; i-- {
			options.Order = append(options.Order, float64(i))
		}
		t, err := m.CheckAssumptionIndependence(ctx, options)
		if err != nil {
			return nil, err
		}
		return tested(t), nil
	case "check_assumption_error_normality":
		t, err := m.CheckAssumptionErrorNormality(&bart.NormalityOptions{})
		if err != nil {
			return nil, err
		}
		return tested(t), nil
	case "check_calibration":
		options := bart.DefaultCalibrationOptions()
		options.KFolds, options.NumBins, options.Seed, options.Plot = 2, 5, one, false
		t, err := m.CheckCalibration(ctx, x, options)
		if err != nil {
			return nil, err
		}
		p := []prediction{{"statistic", t.Table.Statistic}, {"p_value", t.Table.PValue}, {"folds", floats(t.Folds)}}
		if t.PHat != nil {
			return append(p, prediction{"p_hat", t.PHat.Data}), nil
		}
		return append(p, prediction{"pit", t.Pit}), nil
	case "log_predictive_density":
		options := bart.DefaultLogPredictiveDensityOptions()
		options.KFolds, options.Seed = 2, one
		t, err := m.LogPredictiveDensity(ctx, x, options)
		if err != nil {
			return nil, err
		}
		return []prediction{{"log_density", t.Table.LogDensity}, {"se", t.Table.SE}, {"mean", t.Table.Mean}, {"pointwise", t.Pointwise}}, nil
	case "check_posterior_predictive":
		options := bart.DefaultPosteriorPredictiveOptions()
		options.Statistics = []bart.Statistic{{Statistic: "mean"}, {Statistic: "variance"}, {Statistic: "min"}, {Statistic: "max"}}
		options.NumDraws, options.Seed, options.Plot = 20, one, false
		t, err := m.CheckPosteriorPredictive(ctx, x, options)
		if err != nil {
			return nil, err
		}
		return []prediction{{"observed", t.Table.Observed}, {"mean", t.Table.Mean}, {"lower", t.Table.Lower}, {"upper", t.Table.Upper}, {"p_value", t.Table.PValue},
			{"replicated", t.Replicated.Data}}, nil
	case "check_systematic_error_regions":
		options := bart.DefaultSystematicErrorRegionsOptions()
		options.NumSignFlips, options.KFolds, options.Seed, options.Plot = 9, 2, one, false
		t, err := m.CheckSystematicErrorRegions(ctx, x, options)
		if err != nil {
			return nil, err
		}
		return []prediction{{"n", floats(t.Table.N)}, {"mean_error", t.Table.MeanError}, {"lower", t.Table.Lower}, {"upper", t.Table.Upper}, {"statistic", t.Table.Statistic},
			{"p_value", t.Table.PValue}, {"share_of_mse", t.Table.ShareOfMSE}, {"errors", t.Errors}}, nil
	case "check_extrapolation":
		t, err := m.CheckExtrapolation(ctx, x, table(c.odd), &bart.ExtrapolationOptions{})
		if err != nil {
			return nil, err
		}
		flagged := make([]float64, len(t.Table.Flagged))
		for i, f := range t.Table.Flagged {
			if f == nil {
				flagged[i] = math.NaN()
			} else if *f {
				flagged[i] = 1
			}
		}
		return []prediction{{"dissimilarity", t.Table.Dissimilarity}, {"flagged", flagged}, {"threshold", []float64{t.Threshold}}}, nil
	case "cov_importance_test":
		return permuted(bart.CovImportanceTest(ctx, x, y, o, values[:1], 3, 0))
	case "linearity_test":
		return permuted(bart.LinearityTest(ctx, x, s.y, o, 3, 0))
	case "k_fold_cv":
		r, err := bart.KFoldCv(ctx, x, y, o, nil, bart.Folds{KFolds: 2})
		if err != nil {
			return nil, err
		}
		p := []prediction{{"predictions", r.Data}, {"folds", floats(r.Folds)}}
		for _, e := range r.RegressionErrors {
			p = append(p, prediction{"rmse", []float64{e.RMSE}}, prediction{"L1_err", []float64{e.L1}})
		}
		for _, e := range r.ClassificationErrors {
			p = append(p, prediction{"brier_score", []float64{e.BrierScore}}, prediction{"log_loss", []float64{e.LogLoss}})
		}
		return p, nil
	case "investigate_var_importance":
		r, err := bart.InvestigateVarImportance(ctx, x, y, o, 2, 5, bart.CountSplits)
		if err != nil {
			return nil, err
		}
		mean, _ := r.MeanSD()
		return []prediction{{"mean", mean}}, nil
	case "interaction_investigator":
		r, err := bart.InteractionInvestigator(ctx, x, y, o, 2, 5)
		if err != nil {
			return nil, err
		}
		return []prediction{{"mean", r.Mean.Data}}, nil
	case "var_selection_by_permute":
		r, err := bart.VarSelectionByPermute(ctx, x, y, o, bart.Selection{NumReplicates: 2, NumPermutations: 3, NumTrees: 5, Alpha: 0.05})
		if err != nil {
			return nil, err
		}
		return []prediction{{"inclusion", r.Inclusion}}, nil
	case "rmse_by_num_trees":
		r, err := bart.RmseByNumTrees(ctx, x, y, o, []int{2, 5}, 1, 0.3)
		if err != nil {
			return nil, err
		}
		return []prediction{{"rmses", r.RMSE.Data}}, nil
	case "pd_plot":
		r, err := m.PdPlot(ctx, x, values[0], each(values[1:], float), 0.95, false)
		if err != nil {
			return nil, err
		}
		return []prediction{{"averages", r.Averages.Data}}, nil
	case "get_projection_weights":
		r, err := m.GetProjectionWeights(ctx, x, nil, table(c.training))
		if err != nil {
			return nil, err
		}
		return []prediction{{"weights", r.Data}}, nil
	case "tidy.bartMachine":
		rows, err := m.Tidy(bart.CountSplits)
		share, count := prediction{name: "inclusion_proportion"}, prediction{name: "count"}
		for _, f := range rows {
			share.values, count.values = append(share.values, f.InclusionProportion), append(count.values, float64(f.Count))
		}
		return []prediction{share, count}, err
	case "glance.bartMachine":
		g, err := m.Glance()
		if err != nil {
			return nil, err
		}
		p := []prediction{{"nobs", floats([]int{g.NObs})}, {"num_predictors", floats([]int{g.NumPredictors})}, {"num_trees", floats([]int{g.NumTrees})},
			{"num_samples", floats([]int{g.NumSamples})}, {"num_chains", floats([]int{g.NumChains})}, {"rhat", []float64{g.Rhat}}}
		if m.IsClassification() {
			return append(p, prediction{"misclassification_error", []float64{g.MisclassificationError}}), nil
		}
		return append(p, prediction{"sigma", []float64{g.Sigma}}, prediction{"rmse", []float64{g.RMSE}}, prediction{"r.squared", []float64{g.RSquared}}), nil
	case "bartMachineArr":
		models, err := bart.BartMachineArr(ctx, x, y, o, 2)
		if err != nil {
			return nil, err
		}
		mean, err := bart.PredictBartMachineArr(ctx, models, table(c.training))
		for _, model := range models {
			model.Close()
		}
		return []prediction{{"mean", mean}}, err
	}
	panic("the runner does not know the analysis " + name)
}

func summary(model bart.AnyModel) (string, error) {
	switch m := model.(type) {
	case *bart.Model:
		return m.Summary()
	case *bart.MulticlassModel:
		return m.Summary()
	case *bart.ExtendedModel:
		return m.Summary()
	case *bart.BCFModel:
		return m.Summary()
	}
	return model.(*bart.WrapperModel).Summary()
}

func save(model bart.AnyModel, path string) (string, error) {
	if err := model.BartMachineSave(path); err != nil {
		return "", err
	}
	data, err := os.ReadFile(path)
	return fmt.Sprintf("%x", sha256.Sum256(data)), err
}

var blanks = strings.NewReplacer("\t", " ", "\n", " ", "\r", " ")

// say writes a line. The file has no buffer: a crash must not lose what came before it.
func say(fields ...string) {
	must(out.WriteString(strings.Join(each(fields, blanks.Replace), "\t") + "\n"))
}

// attempt says "refused" for the package's own errors, "error" for a panic.
func attempt[T any](what string, action func() (T, error)) (result T, ok bool) {
	defer func() {
		if r := recover(); r != nil {
			say(what, "error", fmt.Sprintf("panicked: %v", r))
		}
	}()
	result, err := action()
	if err != nil {
		say(what, "refused", err.Error())
	}
	return result, err == nil
}

func writePredictions(what string, c *testCase, model bart.AnyModel, x []column) {
	write(what, func() ([]prediction, error) { return predictions(c, model, x) })
}

func write(what string, results func() ([]prediction, error)) {
	p, _ := attempt(what, results)
	for _, r := range p {
		fields := []string{what, r.name}
		for _, v := range r.values {
			fields = append(fields, strings.TrimPrefix(strconv.FormatFloat(v, 'g', -1, 64), "+")) // the shortest form, NaN, Inf and -Inf
		}
		say(fields...)
	}
}

func main() {
	corpus, first := os.Args[1], 0
	if len(os.Args) > 3 {
		first = integer(os.Args[3])
	}
	out = must(os.OpenFile(os.Args[2], os.O_APPEND|os.O_CREATE|os.O_WRONLY, 0o644))
	folder := must(os.MkdirTemp("", "crash-corpus-"))
	defer os.RemoveAll(folder)
	file := filepath.Join(folder, "m.bart")
	analyses := map[int][][]string{}
	for _, f := range read(filepath.Join(corpus, "analyses.txt")) {
		if f[0] != "" {
			analyses[integer(f[0])] = append(analyses[integer(f[0])], f[1:])
		}
	}
	cases := readCases(filepath.Join(corpus, "cases.txt"))
	for _, c := range slices.DeleteFunc(cases, func(c *testCase) bool { return c.id < first }) {
		say("case", strconv.Itoa(c.id), c.dataSet, c.model)
		x, _ := readColumns(read(filepath.Join(corpus, "data", c.dataSet+".txt")), 1)
		if model, ok := attempt("fit", func() (bart.AnyModel, error) { return fit(c, x, 2) }); ok {
			say("fit", "ok")
			writePredictions("training", c, model, c.training)
			writePredictions("odd", c, model, c.odd)
			if c.arguments["factor_orders"] == nil {
				if hash, ok := attempt("saved", func() (string, error) { return save(model, file) }); ok {
					say("saved", "sha256", hash)
					if loaded, ok := attempt("loaded", func() (bart.AnyModel, error) { return bart.BartMachineLoad(file) }); ok {
						writePredictions("loaded", c, loaded, c.training)
						loaded.Close()
					}
				}
				hash, ok := attempt("threads", func() (string, error) {
					again, err := fit(c, x, 1)
					if err != nil {
						return "", err
					}
					defer again.Close()
					return save(again, file)
				})
				if ok {
					say("threads", "sha256", hash)
				}
			}
			for _, f := range analyses[c.id] {
				write("fn:"+f[0], func() ([]prediction, error) { return analysis(c, model.(*bart.Model), x, f[0], f[1:]) })
			}
			if len(x) > 1 {
				if _, ok := attempt("lacking", func() ([]prediction, error) { return predictions(c, model, c.training[1:]) }); ok {
					say("lacking", "ok")
				}
			}
			if _, ok := attempt("text", func() (string, error) { return summary(model) }); ok {
				say("text", "ok")
			}
			model.Close()
		}
		say("end")
	}
	say("finished")
}
