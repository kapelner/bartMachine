package bartmachine

// The checks of fitted models against bindings/reference/diagnostics (what R gives: make_diagnostics_reference.R): every number and text of every kind of
// model, exactly. The calls are those of cpp_tests/test_model_checks.py.

import (
	"context"
	"encoding"
	"errors"
	"fmt"
	"math"
	"reflect"
	"slices"
	"strings"
	"testing"
	"time"
)

// diagnostics are what R gives of some of the checks, and the data. The names begin with that of the check: calibration/regression.pit.
type diagnostics struct {
	*studyReference
	texts map[string]string
	d     *wrapperData
}

func readDiagnostics(t *testing.T, parts ...string) *diagnostics {
	t.Helper()
	r := &diagnostics{&studyReference{t: t, values: map[string][]float64{}, compared: map[string]bool{}}, map[string]string{}, readWrapperData(t)}
	for _, part := range parts {
		for _, prefix := range []string{"", "more_"} {
			names, values := referenceLines(t, "diagnostics", prefix+part+".txt")
			for _, name := range names {
				if !strings.HasPrefix(name, "soft.") { // no language has soft splits
					r.names = append(r.names, part+"/"+name)
					r.values[part+"/"+name] = values[name]
				}
			}
		}
	}
	for file, prefix := range map[string]string{"texts": "", "more_texts": "", "printed": "print/"} {
		for _, block := range strings.Split("\n"+strings.TrimSuffix(string(referenceFile(t, "diagnostics", file+".txt")), "\n"), "\n== ")[1:] {
			name, text, _ := strings.Cut(block, "\n")
			if part, _, _ := strings.Cut(name, "."); slices.Contains(parts, part) {
				r.names = append(r.names, prefix+name)
				r.texts[prefix+name] = text
			}
		}
	}
	return r
}

func (r *diagnostics) integers(name string, got []int) {
	r.t.Helper()
	values := make([]float64, len(got))
	for i, v := range got {
		values[i] = float64(v)
	}
	r.same(name, values...)
}

func (r *diagnostics) text(name, got string) {
	r.t.Helper()
	if want, known := r.texts[name]; !known || got != want {
		r.t.Errorf("%s:\n%s\nR:\n%s", name, got, want)
	}
	r.compared[name] = true
}

// printed compares what is printed, where R's text is there, also with 5 digits.
func (r *diagnostics) printed(name string, got interface {
	fmt.Stringer
	Text(digits int) (string, error)
}) {
	r.t.Helper()
	if _, known := r.texts["print/"+name]; known {
		// this package sorts the classes of a multiclass model by their names: "nigh" stands for R's "high", see labels
		r.text("print/"+name, strings.ReplaceAll(got.String(), "nigh", "high"))
	}
	if _, known := r.texts["print/"+name+".digits5"]; known {
		r.text("print/"+name+".digits5", strings.TrimRight(must(got.Text(5))(r.t), "\n"))
	}
}

func (r *diagnostics) of(name string) []float64 { return floats(r.t, r.d.columns[name]) }
func (r *diagnostics) event() []int32           { return codesOf(r.t, r.d.columns["event"]) }
func (r *diagnostics) table() *Table            { return r.d.table(r.t, 0, r.d.n()) }

// incomplete is the table with missing values.
func (r *diagnostics) incomplete(rows int) *Table {
	x1, g := r.of("x1"), slices.Clone(r.d.columns["g"])
	for i := 2; i < 73; i += 10 {
		x1[i] = math.NaN()
	}
	for i := 4; i < 65; i += 20 {
		g[i] = ""
	}
	return NewTable().Numbers("x1", x1[:rows]).Numbers("x2", r.of("x2")[:rows]).Factor("g", g[:rows], "")
}

func (r *diagnostics) counts() []float64 {
	y := r.of("y_hurdle")
	for i, v := range y {
		y[i] = math.Round(3 * v)
	}
	return y
}

// upper are the upper ends of times of which some are censored.
func (r *diagnostics) upper(time []float64) []float64 {
	out := slices.Clone(time)
	for i, e := range r.event() {
		if e == 0 {
			out[i] = math.Inf(1)
		}
	}
	return out
}

func (r *diagnostics) levels(low, mid, high string) []string {
	var out []string
	for _, v := range r.of("y") {
		switch {
		case v <= 0.8:
			out = append(out, low)
		case v <= 1.6:
			out = append(out, mid)
		default:
			out = append(out, high)
		}
	}
	return out
}

// labels are those of the multiclass models, whose order by name is R's order of the levels.
func (r *diagnostics) labels() []string { return r.levels("low", "mid", "nigh") }

func (r *diagnostics) exposure(of string) []float64 {
	out := r.of(of)
	for i := range out {
		out[i]++
	}
	return out
}

func smallChecked(changes ...func(o *Options)) *Options {
	o := DefaultOptions()
	o.NumTrees, o.NumBurnIn, o.NumSamples, o.NumChains, o.NumThreads, o.Seed = 10, 50, 100, 1, 2, Seed(11)
	for _, change := range changes {
		change(o)
	}
	return o
}

type (
	calibrated interface {
		checkedModel
		encoding.BinaryMarshaler
		CheckCalibration(ctx context.Context, training *Table, opts *CalibrationOptions) (*CalibrationCheck, error)
		LogPredictiveDensity(ctx context.Context, training *Table, opts *LogPredictiveDensityOptions) (*LogPredictiveDensity, error)
	}
	simulating interface {
		CheckPosteriorPredictive(ctx context.Context, training *Table, opts *PosteriorPredictiveOptions) (*PosteriorPredictiveCheck, error)
		CheckSystematicErrorRegions(ctx context.Context, training *Table, opts *SystematicErrorRegionsOptions) (*SystematicErrorRegions, error)
	}
	ofSurvival interface {
		CheckSurvivalPredictions(ctx context.Context, training *Table, opts *SurvivalPredictionsOptions) (*SurvivalPredictionsCheck, error)
	}
	ofCauses interface {
		CheckCausalAssumptions(ctx context.Context, training *Table, opts *CausalAssumptionsOptions) (*CausalAssumptionsCheck, error)
	}
	extrapolating interface {
		CheckExtrapolation(ctx context.Context, training, newData *Table, opts *ExtrapolationOptions) (*ExtrapolationCheck, error)
	}
)

// model builds the model of the reference of this name, and gives the table it is fitted to.
func (r *diagnostics) model(name string) (calibrated, *Table) {
	t := r.t
	t.Helper()
	x, y, time, counts := r.table(), r.of("y"), r.of("time"), r.counts()
	extended := func(y Response, change func(o *Options, e *ExtendedOptions)) *ExtendedModel {
		o, e := smallChecked(), DefaultExtendedOptions()
		change(o, e)
		return must(BartMachineExtended(background, x, y, o, e))(t)
	}
	ordinal := func(e *ExtendedOptions) *ExtendedModel {
		return must(BartMachineOrdinal(background, x, r.levels("low", "mid", "high"), []string{"low", "mid", "high"}, smallChecked(), e))(t)
	}
	multiclass := func(method MulticlassMethod) *MulticlassModel {
		m := DefaultMulticlassOptions()
		if m.MulticlassMethod = method; method == Probit {
			m.NumMC = 50
		}
		return must(BartMachineMulticlass(background, x, r.labels(), smallChecked(), m))(t)
	}
	linear, w := DefaultExtendedOptions(), DefaultWrapperOptions()
	linear.LinearCovariates = []string{"x2"}
	switch name {
	case "regression":
		return must(BartMachine(background, x, Values(y), smallChecked()))(t), x
	case "heteroskedastic":
		return extended(Values(y), func(_ *Options, e *ExtendedOptions) { e.Heteroskedastic, e.NumVarianceTrees = true, 5 }), x
	case "nonparametric":
		return extended(Values(y), func(o *Options, _ *ExtendedOptions) { o.NonparametricErrors = true }), x
	case "log":
		return extended(Values(time), func(o *Options, _ *ExtendedOptions) { o.ResponseTransform = LogTransform }), x
	case "mixed":
		return extended(Values(y), func(_ *Options, e *ExtendedOptions) {
			e.LinearCovariates, e.RandomIntercepts = linear.LinearCovariates, "g"
		}), x
	case "censored":
		return extended(Values(time), func(_ *Options, e *ExtendedOptions) { e.YUpper = r.upper(time) }), x
	case "log_parts":
		return extended(Values(time), func(o *Options, e *ExtendedOptions) {
			o.ResponseTransform, e.LinearCovariates, e.Heteroskedastic, e.NumVarianceTrees = LogTransform, linear.LinearCovariates, true, 5
		}), x
	case "quantile":
		return extended(Values(y), func(o *Options, _ *ExtendedOptions) { o.Quantile, o.K = 0.3, 5 }), x
	case "class":
		return must(BartMachine(background, x, Classes(r.d.columns["event"]), smallChecked()))(t), x
	case "class_parts":
		return extended(Classes(r.d.columns["event"]), func(_ *Options, e *ExtendedOptions) {
			e.LinearCovariates, e.RandomIntercepts = linear.LinearCovariates, "g"
		}), x
	case "ordinal":
		return ordinal(nil), x
	case "ordinal_parts":
		return ordinal(linear), x
	case "multiclass":
		return multiclass(ProbitIndependent), x
	case "sequential":
		return multiclass(Sequential), x
	case "probit":
		return multiclass(Probit), x
	case "logit":
		return multiclass(Logit), x
	case "poisson":
		return must(BartMachineCount(background, x, counts, smallChecked(), w))(t), x
	case "negative_binomial":
		w.Family, w.Exposure = NegativeBinomial, r.exposure("x1")
		return must(BartMachineCount(background, x, counts, smallChecked(), w))(t), x
	case "hurdle":
		return must(BartMachineHurdle(background, x, r.of("y_hurdle"), smallChecked(), w))(t), x
	case "incomplete":
		x = r.incomplete(80)
		return must(BartMachine(background, x, Values(y), smallChecked(func(o *Options) { o.UseMissingData, o.MissingIndicators = true, true })))(t), x
	case "settings":
		return must(BartMachine(background, x, Values(y), smallChecked(func(o *Options) { o.SSqY, o.NumTrees, o.NumChains = Variance, 5, 2 })))(t), x
	}
	t.Fatal("no model ", name)
	return nil, nil
}

// newResponses are those of the test data, which are the training rows with the responses in the other order.
func (r *diagnostics) newResponses(name string) (y []float64, labels []string) {
	switch name {
	case "class", "class_parts":
		return nil, reversed(r.d.columns["event"])
	case "ordinal":
		return nil, reversed(r.levels("low", "mid", "high"))
	case "multiclass":
		return nil, reversed(r.labels())
	case "log", "log_parts", "censored":
		return reversed(r.of("time")), nil
	case "poisson", "negative_binomial":
		return reversed(r.counts()), nil
	case "hurdle":
		return reversed(r.of("y_hurdle")), nil
	}
	return reversed(r.of("y")), nil
}

func isCount(name string) bool { return name == "poisson" || name == "negative_binomial" }

// loaded is a model like m, from its file.
func loaded[M calibrated](t *testing.T, m M) calibrated {
	t.Helper()
	data := must(m.MarshalBinary())(t)
	again := reflect.New(reflect.TypeOf(m).Elem()).Interface()
	if err := again.(encoding.BinaryUnmarshaler).UnmarshalBinary(data); err != nil {
		t.Fatal(err)
	}
	return again.(calibrated)
}

func someFolds() []int32 { return slices.Repeat([]int32{7, 2, 9, 2}, 20) }

func (r *diagnostics) calibration(name string, c *CalibrationCheck) {
	r.t.Helper()
	of := func(what string) string { return "calibration/" + name + "." + what }
	r.same(of("statistic"), c.Table.Statistic...)
	r.same(of("df"), c.Table.DF...)
	r.same(of("p_value"), c.Table.PValue...)
	if _, known := r.values[of("folds")]; known {
		r.integers(of("folds"), c.Folds)
	} else if c.Folds != nil {
		r.t.Error(name, "has folds")
	}
	if c.Pit != nil {
		if !slices.Equal(c.Table.Test, []string{"location", "spread", "skewness", "omnibus", "coverage"}) || c.Table.Level != nil || c.Bins != nil || c.Coverage.Level[98] != 0.99 {
			r.t.Error(name, c.Table)
		}
		r.same(of("pit"), c.Pit...)
		r.same(of("density"), c.Histogram.Density...)
		r.same(of("density_lower"), c.Histogram.Lower[0])
		r.same(of("density_upper"), c.Histogram.Upper[0])
		g, sizes := c.CoverageByPrediction, []float64(nil)
		for _, n := range g.N {
			sizes = append(sizes, float64(n))
		}
		for what, values := range map[string][]float64{"from": g.From, "to": g.To, "n": sizes, "coverage": g.Coverage, "lower": g.Lower, "upper": g.Upper} {
			r.same(of("group_"+what), values...)
		}
		for what, values := range map[string][]float64{"coverage": c.Coverage.Coverage, "coverage_lower": c.Coverage.Lower, "coverage_upper": c.Coverage.Upper} {
			var some []float64
			for _, i := range []int{9, 24, 49, 74, 89, 94, 98} {
				some = append(some, values[i])
			}
			r.same(of(what), some...)
		}
		return
	}
	var levels []int
	for _, level := range c.Bins.Level {
		levels = append(levels, slices.Index(c.Levels, level))
	}
	r.integers(of("bin_level"), levels)
	r.same(of("predicted"), c.Bins.Predicted...)
	r.same(of("observed"), c.Bins.Observed...)
	r.same(of("lower"), c.Bins.Lower...)
	r.same(of("upper"), c.Bins.Upper...)
	r.integers(of("bin_n"), c.Bins.N)
	r.same(of("calibration_error"), c.CalibrationError...)
	r.same(of("p_hat"), c.PHat.Data...)
	if c.PHat.Rows != 80 || c.PHat.Cols != len(c.Levels) || c.Histogram != nil {
		r.t.Error(name, c.PHat.Rows, c.PHat.Cols, c.Levels)
	}
}

func (r *diagnostics) density(name string, d *LogPredictiveDensity) {
	r.t.Helper()
	r.same("density/"+name+".log_density", d.Table.LogDensity...)
	r.same("density/"+name+".se", d.Table.SE...)
	r.same("density/"+name+".mean", d.Table.Mean...)
	r.same("density/"+name+".pointwise", d.Pointwise...)
}

func TestCalibrationAndLogDensityAreRs(t *testing.T) {
	r := readDiagnostics(t, "calibration", "density")
	names := map[string]bool{}
	for _, name := range r.names {
		if rest, ok := strings.CutPrefix(name, "density/"); ok {
			if name, ok := strings.CutSuffix(rest, ".pointwise"); ok {
				names[name] = true
			}
		}
	}
	done := map[string]bool{}
	for name := range names {
		kind := strings.TrimSuffix(name, "_new")
		if done[kind] {
			continue
		}
		done[kind] = true
		m, x := r.model(kind)
		c, l := DefaultCalibrationOptions(), DefaultLogPredictiveDensityOptions()
		c.NumBins, c.KFolds, c.Seed, l.KFolds, l.Seed = 5, 3, Seed(3), 3, Seed(3)
		if kind == "settings" {
			l.KFolds = math.Inf(1)
			r.density(kind, must(m.LogPredictiveDensity(background, x, l))(t))
			continue
		}
		if kind == "regression" {
			g := *c
			g.FoldsVec = someFolds()
			r.calibration("given_folds", must(m.CheckCalibration(background, x, &g))(t))
			w := *DefaultCalibrationOptions()
			w.KFolds, w.NumBins, w.NumGroups, w.CoverageLevel, w.Seed = 3, 5, 3, 0.8, g.Seed
			r.calibration("given_groups", must(m.CheckCalibration(background, x, &w))(t))
		}
		if names[kind] {
			calibration, density := must(m.CheckCalibration(background, x, c))(t), must(m.LogPredictiveDensity(background, x, l))(t)
			r.calibration(kind, calibration)
			r.printed("calibration."+kind, calibration)
			r.density(kind, density)
			r.printed("density."+kind, density)
		}
		if name := kind + "_new"; names[name] {
			c.NewData, l.NewData = x, x
			c.NewY, c.NewLabels = r.newResponses(kind)
			l.NewY, l.NewLabels = c.NewY, c.NewLabels
			if isCount(kind) {
				c.NewExposure, l.NewExposure = r.exposure("x2"), r.exposure("x2")
			}
			if kind == "censored" {
				c.NewYUpper = reversed(r.upper(r.of("time")))
				l.NewYUpper = c.NewYUpper
			}
			// new data need no training data
			calibration, density := must(m.CheckCalibration(background, nil, c))(t), must(m.LogPredictiveDensity(background, nil, l))(t)
			r.calibration(name, calibration)
			r.printed("calibration."+name, calibration)
			r.density(name, density)
			r.printed("density."+name, density)
			if kind != "censored" {
				// and neither does a model from a file, which refuses what needs them
				again := loaded(t, m)
				r.calibration(name, must(again.CheckCalibration(background, nil, c))(t))
				r.density(name, must(again.LogPredictiveDensity(background, nil, l))(t))
				_, err := again.CheckCalibration(background, x, nil)
				wantError(t, err, "needs the training data, which")
			}
		}
	}
	r.nothingIsLeft()
}

func (r *diagnostics) predictive(name string, c *PosteriorPredictiveCheck) {
	r.t.Helper()
	of := func(what string) string { return "predictive/" + name + "." + what }
	r.same(of("observed"), c.Table.Observed...)
	r.same(of("mean"), c.Table.Mean...)
	r.same(of("lower"), c.Table.Lower...)
	r.same(of("upper"), c.Table.Upper...)
	r.same(of("p_value"), c.Table.PValue...)
	r.same(of("replicated"), c.Replicated.Data...)
	if c.Replicated.Cols != len(c.Table.Statistic) || c.Replicated.Rows != c.Table.NumDraws[0] {
		r.t.Error(name, c.Replicated.Rows, c.Replicated.Cols, c.Table.NumDraws)
	}
}

func TestPosteriorPredictiveChecksAreRs(t *testing.T) {
	r := readDiagnostics(t, "predictive")
	for _, name := range []string{"regression", "heteroskedastic", "nonparametric", "log", "mixed", "poisson", "negative_binomial", "hurdle"} {
		m, x := r.model(name)
		o := DefaultPosteriorPredictiveOptions()
		o.KFolds, o.NumDraws, o.Seed = 3, 40, Seed(3)
		for _, statistic := range []string{"mean", "variance", "skewness", "min", "max", "share_zeros"} {
			o.Statistics = append(o.Statistics, Statistic{Statistic: statistic})
		}
		c := must(m.(simulating).CheckPosteriorPredictive(background, x, o))(t)
		r.predictive(name, c)
		if c.Table.Statistic[5] != "share_zeros" {
			t.Error(name, c.Table.Statistic)
		}
		o.Predictions = "out_of_fold"
		c = must(m.(simulating).CheckPosteriorPredictive(background, x, o))(t)
		r.predictive(name+"_folds", c)
	}
	for name, kind := range map[string]string{"log_parts": "log_parts", "poisson_default": "poisson"} {
		m, x := r.model(kind)
		o := DefaultPosteriorPredictiveOptions()
		o.Seed = Seed(3)
		c := must(m.(simulating).CheckPosteriorPredictive(background, x, o))(t)
		r.predictive(name, c)
		r.text("predictive."+name, strings.Join(c.Table.Statistic, "\n"))
		r.printed("predictive."+name, c)
	}
	// functions of the user's, with and without names
	poisson, x := r.model("poisson")
	above := func(y []float64) float64 {
		n := 0.0
		for _, v := range y {
			if v > 2 {
				n++
			}
		}
		return n / float64(len(y))
	}
	squares := func(y []float64) (sum float64) {
		for _, v := range y {
			sum += float64(v * v)
		}
		return sum
	}
	o := DefaultPosteriorPredictiveOptions()
	o.NumDraws, o.ConfLevel, o.Seed = 40, 0.8, Seed(3)
	o.Statistics = []Statistic{{Function: above, Name: "above"}, {Statistic: "max"}, {Function: squares}, {Statistic: "min", Name: "max"}, {Statistic: "max"}}
	c := must(poisson.(simulating).CheckPosteriorPredictive(background, x, o))(t)
	r.predictive("functions", c)
	r.text("predictive.functions", strings.Join(c.Table.Statistic, "\n"))
	r.printed("predictive.functions", c)
	o.Statistics = []Statistic{{Function: func([]float64) float64 { return math.NaN() }, Name: "bad"}}
	_, err := poisson.(simulating).CheckPosteriorPredictive(background, x, o)
	wantError(t, err, "not defined for the data or for a simulated set: bad.")
	r.nothingIsLeft()
}

func drawn(t *testing.T, figures ...*Figure) {
	t.Helper()
	for i, f := range figures {
		if f == nil || !strings.Contains(string(must(f.JSON())(t)), `"panels"`) {
			t.Error("no figure ", i)
		}
	}
}

func TestSurvivalChecksAreRs(t *testing.T) {
	r := readDiagnostics(t, "survival")
	x, time, event := r.table(), r.of("time"), r.event()
	w := DefaultWrapperOptions()
	discrete := must(BartMachineSurvival(background, x, time, event, smallChecked(), w))(t)
	w.NumTimePoints = 8
	grid := must(BartMachineSurvival(background, x, time, event, smallChecked(), w))(t)
	// log() of another platform can differ from that of the reference by a last bit
	logTime := r.values["survival/aft.response"]
	r.same("survival/aft.response", logTime...)
	e := DefaultExtendedOptions()
	e.YUpper = r.upper(logTime)
	aft := must(BartMachineExtended(background, x, Values(logTime), smallChecked(), e))(t)
	censored, _ := r.model("censored")
	options := func(isNew bool, change func(o *SurvivalPredictionsOptions)) *SurvivalPredictionsOptions {
		o := DefaultSurvivalPredictionsOptions()
		if o.KFolds, o.Seed = 3, Seed(3); isNew {
			o.NewData, o.NewTime, o.NewEvent = x, reversed(time), reversed(event)
		}
		change(o)
		return o
	}
	nothing := func(*SurvivalPredictionsOptions) {}
	check := func(m any, o *SurvivalPredictionsOptions) (*SurvivalPredictionsCheck, error) {
		training := x
		if o.NewData != nil {
			training = nil
		}
		return m.(ofSurvival).CheckSurvivalPredictions(background, training, o)
	}
	for _, c := range []struct {
		name string
		m    any
		o    *SurvivalPredictionsOptions
	}{
		{"discrete", discrete, options(false, nothing)},
		{"grid", grid, options(false, func(o *SurvivalPredictionsOptions) { o.Times = []float64{0.5, 1, 2} })},
		{"aft", aft, options(false, nothing)},
		{"new", discrete, options(true, func(o *SurvivalPredictionsOptions) { o.NumGroups = 2 })},
		{"aft_new", aft, options(true, nothing)},
		{"time", censored, options(false, func(o *SurvivalPredictionsOptions) { o.LogScale = false })},
		{"time_new", censored, options(true, func(o *SurvivalPredictionsOptions) { o.LogScale, o.Times, o.NumGroups = false, []float64{0.5, 1}, 1 })},
		{"settings", discrete, options(false, func(o *SurvivalPredictionsOptions) { o.ConfLevel, o.NumGroups, o.FoldsVec = 0.8, 5, someFolds() })},
	} {
		s := must(check(c.m, c.o))(t)
		for what, values := range map[string][]float64{
			"estimate": s.Summary.Estimate, "lower": s.Summary.Lower, "upper": s.Summary.Upper,
			"observed": s.RiskGroups.Observed, "expected": s.RiskGroups.Expected, "statistic": s.RiskGroups.Statistic, "p_value": s.RiskGroups.PValue,
			"time": s.Brier.Time, "brier": s.Brier.Brier, "brier_km": s.Brier.BrierKm, "scaled_brier": s.Brier.ScaledBrier,
			"predicted": s.Curves.Predicted, "km": s.Curves.Observed, "km_lower": s.Curves.Lower, "km_upper": s.Curves.Upper,
		} {
			r.same("survival/"+c.name+"."+what, values...)
		}
		r.integers("survival/"+c.name+".n", s.RiskGroups.N)
		r.integers("survival/"+c.name+".at_risk", s.Curves.AtRisk)
		if c.name == "grid" {
			r.same("survival/grid.survival", s.Survival.Data...)
		}
		if s.Survival.Rows != 80 || s.Survival.Cols != len(s.Brier.Time) || s.Title == "" || len(s.Summary.Measure) != len(s.Summary.Estimate) {
			t.Error(c.name, s.Survival.Rows, s.Survival.Cols, s.Title, s.Summary.Measure)
		}
		r.printed("survival."+c.name, s)
		drawn(t, s.Figures.Brier, s.Figures.RiskGroups)
		if c.name == "new" {
			again := must(check(loaded(t, discrete), c.o))(t)
			// as texts, in which NaN is equal to NaN and other numbers are written so that they are read back exactly
			if fmt.Sprint(again.Summary, again.Curves) != fmt.Sprint(s.Summary, s.Curves) {
				t.Error("a model from a file differs")
			}
		}
	}
	mixed, _ := r.model("mixed")
	for _, c := range []struct {
		m     any
		o     *SurvivalPredictionsOptions
		words string
	}{
		{discrete, options(false, func(o *SurvivalPredictionsOptions) { o.NewTime = time }), "Give new_data, new_time and new_event together."},
		{discrete, options(true, func(o *SurvivalPredictionsOptions) { o.NewEvent = make([]int32, 80) }), "There are no events, so there is nothing to compare"},
		{discrete, options(true, func(o *SurvivalPredictionsOptions) { o.NewEvent = slices.Repeat([]int32{2}, 80) }), "new_event must be 1 (or TRUE) for an event"},
		{mixed, options(false, nothing), "needs a model of bart_machine_survival()"},
		{loaded(t, discrete), options(false, nothing), "check_survival_predictions() needs the training data, which a model loaded from a file does not have"},
	} {
		_, err := check(c.m, c.o)
		wantError(t, err, c.words)
	}
	_, err := discrete.CheckCalibration(background, x, nil)
	wantError(t, err, "check_calibration() does not support survival models: see check_survival_predictions().")
	r.nothingIsLeft()
}

func TestCausalChecksAreRs(t *testing.T) {
	r := readDiagnostics(t, "causal")
	x, treatment, y, given := r.table(), r.of("treatment"), r.of("y"), r.of("x1")
	for i, v := range given {
		given[i] = 0.3 + float64(0.4*v) // float64: no fused multiply-add (arm64), as in R
	}
	fit := func(y []float64, change func(w *WrapperOptions)) *WrapperModel {
		w := DefaultWrapperOptions()
		change(w)
		return must(BartMachineCausal(background, x, treatment, y, smallChecked(), w))(t)
	}
	effect := fit(y, func(*WrapperOptions) {})
	none := fit(y, func(w *WrapperOptions) { w.Propensity, w.ConfLevel = PropensityNone, 0.9 })
	mu, b := DefaultBCFModelOptions(), DefaultBCFOptions()
	mu.NumTrees, mu.NumBurnIn, mu.NumSamples, mu.NumChains, mu.NumThreads, mu.Seed, b.NumEffectTrees = 10, 50, 100, 1, 2, Seed(11), 5
	bcf := must(BartMachineBcf(background, x, treatment, y, mu, b))(t)
	options := func(change func(o *CausalAssumptionsOptions)) *CausalAssumptionsOptions {
		o := DefaultCausalAssumptionsOptions()
		o.KFolds, o.Seed = 3, Seed(3)
		change(o)
		return o
	}
	nothing := func(*CausalAssumptionsOptions) {}
	for name, c := range map[string]struct {
		m ofCauses
		o *CausalAssumptionsOptions
	}{
		"folds":  {effect, options(nothing)},
		"model":  {effect, options(func(o *CausalAssumptionsOptions) { o.Propensity, o.Estimand = "model", "ATT" })},
		"given":  {effect, options(func(o *CausalAssumptionsOptions) { o.PropensityScores, o.Estimand = given, "ATC" })},
		"binary": {fit(r.of("event"), func(w *WrapperOptions) { w.Binary = true }), options(nothing)},
		"bcf":    {bcf, options(nothing)},
		"scores": {fit(y, func(w *WrapperOptions) { w.Propensity, w.PropensityScores = PropensityGiven, given }), options(nothing)},
		"none":   {none, options(nothing)},
	} {
		s := must(c.m.CheckCausalAssumptions(background, x, c.o))(t)
		whole := func(v []int) (out []float64) {
			for _, v := range v {
				out = append(out, float64(v))
			}
			return out
		}
		o, b, v, k := s.Overlap, s.Balance, s.Sensitivity, s.Benchmarks
		for what, values := range map[string][]float64{
			"overlap.n": whole(o.N), "overlap.effective_n": o.EffectiveN, "overlap.min": o.Min, "overlap.median": o.Median, "overlap.max": o.Max,
			"overlap.outside": whole(o.Outside), "overlap.flagged": whole(o.Flagged),
			"balance.mean_treated": b.MeanTreated, "balance.mean_control": b.MeanControl, "balance.difference": b.Difference,
			"balance.weighted_difference": b.WeightedDifference, "balance.variance_ratio": b.VarianceRatio, "balance.weighted_variance_ratio": b.WeightedVarianceRatio,
			"sensitivity.estimate": v.Estimate, "sensitivity.lower": v.Lower, "sensitivity.upper": v.Upper, "sensitivity.bias_estimate": v.BiasEstimate,
			"sensitivity.bias_interval": v.BiasInterval, "sensitivity.strength_estimate": v.StrengthEstimate, "sensitivity.strength_interval": v.StrengthInterval,
			"benchmarks.difference": k.Difference, "benchmarks.effect": k.Effect, "benchmarks.bias": k.Bias, "propensity": s.Propensity, "weights": s.Weights,
		} {
			if _, known := r.values["causal/"+name+"."+what]; known {
				r.same("causal/"+name+"."+what, values...)
			}
		}
		if len(o.Arm) != 2 || len(b.Covariate) != len(b.Difference) || len(k.Covariate) != len(k.Bias) || s.Title == "" {
			t.Error(name, o.Arm, b.Covariate, k.Covariate, s.Title)
		}
		r.printed("causal."+name, s)
		drawn(t, s.Figures.Overlap, s.Figures.Balance, s.Figures.Sensitivity)
	}
	refuse := func(m any, change func(o *CausalAssumptionsOptions), words string) {
		t.Helper()
		_, err := m.(ofCauses).CheckCausalAssumptions(background, x, options(change))
		wantError(t, err, words)
	}
	refuse(none, func(o *CausalAssumptionsOptions) { o.Propensity = "model" }, "propensity = FALSE")
	refuse(effect, func(o *CausalAssumptionsOptions) { o.PropensityScores = make([]float64, 80) }, "above 0 and below 1")
	refuse(effect, func(o *CausalAssumptionsOptions) { o.PropensityScores = []float64{0.5} }, "a score, not missing, for each of the 80 training rows")
	refuse(effect, func(o *CausalAssumptionsOptions) { o.Estimand = "ATX" }, "ATE, ATT or ATC")
	refuse(effect, func(o *CausalAssumptionsOptions) { o.Propensity = "forest" }, "forest")
	poisson, _ := r.model("poisson")
	refuse(poisson, nothing, `this object has the class "bartMachineCount"`)
	refuse(loaded(t, effect), nothing, "check_causal_assumptions() needs the training data, which a model loaded from a file does not have")
	r.nothingIsLeft()
}

func TestErrorRegionsAndExtrapolationAreRs(t *testing.T) {
	r := readDiagnostics(t, "regions", "extrapolation")
	for _, name := range []string{"regression", "class", "poisson", "hurdle", "deep", "elsewhere", "mixed", "incomplete", "negative_binomial_new", "hurdle_new",
		"class_new", "censored_new"} {
		kind, isNew := strings.CutSuffix(name, "_new")
		if name == "deep" || name == "elsewhere" {
			kind = "regression"
		}
		m, x := r.model(kind)
		o := DefaultSystematicErrorRegionsOptions()
		o.NumSignFlips, o.KFolds, o.Seed = 39, 3, Seed(3)
		if isNew || name == "deep" {
			o.NewData = x
			o.NewY, o.NewLabels = r.newResponses(kind)
		}
		switch name {
		case "deep":
			o.MaxDepth, o.MinSize = 3, 5
		case "elsewhere":
			o.SearchIn = NewTable().Numbers("time", r.of("time")).Numbers("end_time", r.of("end_time"))
		case "negative_binomial_new":
			o.NewExposure = r.exposure("x2")
		}
		c := must(m.(simulating).CheckSystematicErrorRegions(background, x, o))(t)
		of := "regions/" + name + "."
		r.integers(of+"n", c.Table.N)
		r.integers(of+"region_of_record", c.RegionOfRecord)
		r.same(of+"mean_error", c.Table.MeanError...)
		r.same(of+"lower", c.Table.Lower...)
		r.same(of+"upper", c.Table.Upper...)
		r.same(of+"statistic", c.Table.Statistic...)
		r.same(of+"p_value", c.Table.PValue...)
		r.same(of+"share_of_mse", c.Table.ShareOfMSE...)
		r.same(of+"errors", c.Errors...)
		r.text("regions."+name, strings.Join(c.Table.Region, "\n"))
		r.printed("regions."+name, c)
		drawn(t, c.Figure)
		if (c.Folds == nil) != (o.NewData != nil) {
			t.Error(name, c.Folds)
		}
		if name == "class_new" || name == "hurdle_new" {
			if again := must(loaded(t, m).(simulating).CheckSystematicErrorRegions(background, nil, o))(t); !reflect.DeepEqual(again.Table, c.Table) {
				t.Error(name, "a model from a file differs")
			}
		}
	}
	far := NewTable().Numbers("x1", []float64{-1, 0.2, 0.5, 3, 0.7}).Numbers("x2", []float64{0.5, 0.5, 9, -9, 0.1}).Factor("g", r.d.columns["g"][:5])
	for _, name := range []string{"regression", "multiclass", "mixed", "heteroskedastic", "class_parts", "ordinal", "quantile", "incomplete"} {
		m, x := r.model(name)
		new := far
		if name == "incomplete" {
			new = r.incomplete(5)
		}
		c := must(m.(extrapolating).CheckExtrapolation(background, x, new, nil))(t)
		of := "extrapolation/" + name + "."
		var flagged []float64
		for _, f := range c.Table.Flagged {
			v := math.NaN()
			if f != nil {
				v = float64(flag(*f))
			}
			flagged = append(flagged, v)
		}
		nearest := slices.Clone(c.Table.Nearest)
		for i := range nearest {
			nearest[i]++ // this package counts from 0
		}
		r.same(of+"dissimilarity", c.Table.Dissimilarity...)
		r.same(of+"flagged", flagged...)
		r.integers(of+"nearest", nearest)
		r.same(of+"training", c.Training...)
		r.same(of+"threshold", c.Threshold)
		r.same(of+"weights", c.Weights...)
		if len(c.Features) != len(c.Weights) {
			t.Error(name, c.Features)
		}
		r.text("extrapolation."+name, strings.Join(c.Table.Outside, "\n"))
		r.printed("extrapolation."+name, c)
		drawn(t, c.Figure)
		if name == "regression" {
			_, err := loaded(t, m).(extrapolating).CheckExtrapolation(background, x, x, nil)
			wantError(t, err, "check_extrapolation() needs the training data, which an imported model does not have")
			_, err = m.(extrapolating).CheckExtrapolation(background, x, nil, nil)
			if err == nil {
				t.Error("no new data are no error")
			}
		}
	}
	r.nothingIsLeft()
}

func TestWhatCannotBeCheckedIsRefusedWithTheWordsOfR(t *testing.T) {
	r := readDiagnostics(t)
	y, inf := reversed(r.of("y")), math.Inf(1)
	calibration := func(kind string, isNew bool, change func(o *CalibrationOptions), words string) {
		t.Helper()
		m, x := r.model(kind)
		o := DefaultCalibrationOptions()
		if isNew {
			o.NewData = x
			o.NewY, o.NewLabels = r.newResponses(kind)
		}
		change(o)
		_, err := m.CheckCalibration(background, x, o)
		wantError(t, err, words)
	}
	nothing := func(*CalibrationOptions) {}
	m, x := r.model("regression")
	_, err := m.CheckCalibration(background, nil, nil)
	wantError(t, err, "give the table the model was fitted to")
	calibration("regression", false, func(o *CalibrationOptions) { o.NewY = y }, "Give new_data and new_y together.")
	calibration("regression", true, func(o *CalibrationOptions) { o.NewY = y[:5] }, "new_y must have a value, not missing, for each row of new_data.")
	calibration("regression", true, func(o *CalibrationOptions) { o.NewYUpper = y }, "new_y_upper is for models built with censored or y_upper")
	calibration("regression", true, func(o *CalibrationOptions) { o.NewExposure = []float64{1} }, "new_exposure is for count models.")
	calibration("regression", true, func(o *CalibrationOptions) { o.NewData = r.incomplete(80) }, "new_data has rows with missing values")
	calibration("regression", false, func(o *CalibrationOptions) { o.KFolds = 81 }, "k_folds must be at least 2 and at most the number of rows (Inf for leave-one-out).")
	calibration("regression", false, func(o *CalibrationOptions) { o.KFolds = inf - inf }, "k_folds must be at least 2")
	calibration("regression", false, func(o *CalibrationOptions) { o.FoldsVec = slices.Repeat([]int32{4}, 80) }, "folds_vec must have at least two folds.")
	calibration("regression", false, func(o *CalibrationOptions) { o.FoldsVec = []int32{1, 2} }, "folds_vec must have the fold of each of the 80 training rows")
	calibration("regression", false, func(o *CalibrationOptions) { o.ConfLevel = 1 }, "conf_level")
	calibration("regression", false, func(o *CalibrationOptions) { o.NumBins = 1 }, "num_bins")
	calibration("regression", true, func(o *CalibrationOptions) { o.NewY, o.NewLabels = nil, r.labels() }, "give NewY and not NewLabels")
	calibration("log", true, func(o *CalibrationOptions) { o.NewY = make([]float64, 80) }, "new_y must be positive: the model is one of log(y).")
	calibration("poisson", true, func(o *CalibrationOptions) { o.NewY = slices.Repeat([]float64{0.5}, 80) }, "new_y must have whole numbers: the model is of counts.")
	calibration("multiclass", true, func(o *CalibrationOptions) { o.NewLabels[3], o.NewLabels[5], o.NewLabels[7] = "what", "else", "what" },
		"new_y has levels the model was not trained on: what, else.")
	calibration("ordinal", true, func(o *CalibrationOptions) { o.NewY, o.NewLabels = y, nil }, "give NewLabels and not NewY")
	calibration("quantile", false, nothing, "does not support quantile models (this one was built with quantile = 0.3)")

	predictive := func(m any, statistic, words string) {
		t.Helper()
		o := DefaultPosteriorPredictiveOptions()
		if statistic != "" {
			o.Statistics = []Statistic{{Statistic: statistic}}
		}
		_, err := m.(simulating).CheckPosteriorPredictive(background, x, o)
		wantError(t, err, words)
	}
	regions := func(m any, search *Table, words string) {
		t.Helper()
		o := DefaultSystematicErrorRegionsOptions()
		o.SearchIn = search
		_, err := m.(simulating).CheckSystematicErrorRegions(background, x, o)
		wantError(t, err, words)
	}
	class, _ := r.model("class")
	censored, _ := r.model("censored")
	ordinal, _ := r.model("ordinal")
	poisson, _ := r.model("poisson")
	predictive(class, "", "for the probabilities of a classification model see check_calibration().")
	predictive(censored, "", "check_posterior_predictive() does not support censored responses")
	predictive(m, "median", "statistics must have names of statistics (mean, variance, skewness, min, max, share_zeros)")
	predictive(loaded(t, poisson), "", "needs the training data, which a model loaded from a file does not have: rebuild the model.")
	regions(ordinal, nil, "binary classification models, not for ordinal ones, which have an error per level.")
	regions(censored, nil, "does not support censored responses, whose errors are not known")
	regions(m, NewTable().Numbers("a", make([]float64, 5)), "search_in must have a row for each of the 80 records; it has 5.")
	o := DefaultPosteriorPredictiveOptions()
	o.Predictions = "in_fold"
	_, err = m.(simulating).CheckPosteriorPredictive(background, x, o)
	wantError(t, err, "in_sample or out_of_fold")
}

func TestChecksStopDrawAndDoNotDependOnTheThreads(t *testing.T) {
	r := readDiagnostics(t)
	enough := errors.New("enough")
	for _, name := range []string{"regression", "mixed", "ordinal", "multiclass", "poisson", "hurdle"} {
		m, x := r.model(name)
		o := DefaultCalibrationOptions()
		o.Progress = func(float64) error { return enough }
		if _, err := m.CheckCalibration(background, x, o); !errors.Is(err, enough) {
			t.Error(name, err)
		}
	}
	model, x := r.model("mixed")
	m := model.(*ExtendedModel)
	// the engine asks every 0.1 seconds whether to stop, so this needs a check that takes far longer on any machine: 2000 models
	values := make([]float64, 2000)
	for i := range values {
		values[i] = math.Sin(float64(i))
	}
	many := NewTable().Numbers("x", values)
	long := must(BartMachine(background, many, Values(values), small()))(t)
	ctx, cancel := context.WithCancel(background)
	defer cancel()
	o := DefaultCalibrationOptions()
	o.KFolds, o.Progress = math.Inf(1), func(float64) error { cancel(); return nil }
	start := time.Now()
	if _, err := long.CheckCalibration(ctx, many, o); !errors.Is(err, context.Canceled) {
		t.Error(err)
	}
	t.Log("stopped after", time.Since(start))

	last := 0.0
	o.KFolds, o.Seed, o.Progress = 3, Seed(3), func(share float64) error { last = share; return nil }
	two := must(m.CheckCalibration(background, x, o))(t)
	if last <= 0.5 || last > 1 {
		t.Error("the last share is ", last)
	}
	m.SetNumThreads(1)
	o.Plot = false
	one := must(m.CheckCalibration(background, x, o))(t)
	if !slices.Equal(one.Pit, two.Pit) || !slices.Equal(one.Table.Statistic, two.Table.Statistic) || one.String() != two.String() {
		t.Error("the threads change the results")
	}
	if one.Figure != nil {
		t.Error("a figure that was not asked for")
	}
	if later := must(PlotCheckCalibration(one))(t); string(must(later.JSON())(t)) != string(must(two.Figure.JSON())(t)) {
		t.Error("the figures differ")
	}
	if far := must(m.CheckExtrapolation(background, x, x, &ExtrapolationOptions{}))(t); far.Figure != nil {
		t.Error("a figure that was not asked for")
	}
	m.Close()
	if _, err := m.CheckCalibration(background, x, nil); !errors.Is(err, ErrClosed) {
		t.Error(err)
	}
}
