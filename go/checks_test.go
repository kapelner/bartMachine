package bartmachine

// The checks of the assumptions about the noise, the list of summary(), Glance, Tidy and Augment against bindings/reference/checks (what R gives:
// make_checks_reference.R), number for number with == but the p-values of R's own shapiro.test() and t.test()

import (
	"cmp"
	"context"
	"errors"
	"math"
	"path/filepath"
	"slices"
	"strings"
	"testing"
)

// nothingIsLeftOf says which names with one of the prefixes were not compared; another test has the others.
func (r *studyReference) nothingIsLeftOf(prefixes ...string) {
	r.t.Helper()
	for _, name := range r.names {
		if !r.compared[name] && slices.ContainsFunc(prefixes, func(p string) bool { return strings.HasPrefix(name, p) }) {
			r.t.Errorf("%s was not compared", name)
		}
	}
}

func checksReference(t *testing.T, kind string) *studyReference {
	names, values := referenceLines(t, "checks", kind+".txt")
	return &studyReference{t: t, names: names, values: values, compared: map[string]bool{}}
}

// checksTexts are the texts of checks/messages.txt by name, without the last end of line.
func checksTexts(t *testing.T) map[string]string {
	texts := map[string]string{}
	for _, part := range strings.Split("\n"+string(referenceFile(t, "checks", "messages.txt")), "\n== ")[1:] {
		name, text, _ := strings.Cut(part, "\n")
		texts[name] = strings.TrimSuffix(text, "\n")
	}
	return texts
}

func (r *studyReference) checks(name string, c *AssumptionChecks, tolerance float64) {
	r.t.Helper()
	tests := []string{"breusch_pagan", "white", "bart", "ljung_box", "durbin_watson", "bart_order", "groups", "bart_groups", "morans_i", "bart_coordinates",
		"shapiro_wilk", "t_test_mean_zero"}
	of := func(what string, f func(a AssumptionTest) float64, tolerance float64) {
		r.t.Helper()
		values := make([]float64, len(c.Tests))
		for i, a := range c.Tests {
			values[i] = f(a)
		}
		r.near(name+"."+what, values, tolerance)
	}
	of("test", func(a AssumptionTest) float64 { return float64(slices.Index(tests, a.Test)) }, 0)
	of("statistic", func(a AssumptionTest) float64 { return a.Statistic }, tolerance)
	of("p_value", func(a AssumptionTest) float64 { return a.PValue }, tolerance)
	of("n", func(a AssumptionTest) float64 { return float64(a.N) }, 0)
	if strings.HasPrefix(name, "normality") {
		if !math.IsNaN(c.Tests[0].DF) {
			r.t.Error(c.Tests[0].DF)
		}
	} else {
		of("df", func(a AssumptionTest) float64 { return a.DF }, 0)
	}
	tolerance = 0
	if strings.HasPrefix(name, "normality_") { // of the models with additions to the sampler, whose residuals R takes from its own sums
		tolerance = 1e-12
	}
	r.near(name+".residuals", c.Residuals, tolerance)
}

// summary compares every number of the reference, and nothing else is there but the time of the build and, of a loaded model, the threads.
func (r *studyReference) summary(name string, v *SummaryValues) {
	r.t.Helper()
	names := r.of(name)
	if len(names) == 0 || v.Version != EngineVersion() {
		r.t.Fatal(name, v.Version)
	}
	for _, what := range names {
		tolerance := 0.0
		if strings.HasSuffix(what, "_p_val") {
			tolerance = 1e-9
		}
		r.near(name+"."+what, v.Values.Values(what), tolerance)
	}
	for _, what := range v.Values.Names() {
		if !slices.Contains(names, what) && what != "time_to_build" && what != "num_cores" {
			r.t.Errorf("%s has %s, R's not", name, what)
		}
	}
}

func TestChecksOfTheNoiseAreRs(t *testing.T) {
	r, x, model := checksReference(t, "regression"), referenceTable(t, "regression"), fitReference(t, "regression", 2)
	defer model.Close()
	_, d := readColumns(t, "regression", "data.csv")
	y := floats(t, d["y"])
	h := DefaultHomoskedasticityOptions()
	h.NumPermutations, h.NumTrees, h.Seed = 19, 5, Seed(3)
	o := DefaultIndependenceOptions()
	o.Order, o.Groups, o.Coordinates = r.values["order"], d["group"], &Matrix[float64]{Rows: len(y), Cols: 2, Data: append(floats(t, d["x1"]), floats(t, d["x2"])...)}
	o.NumPermutations, o.BARTPermutations, o.NumTrees, o.Seed = 99, 19, 5, Seed(4)
	for _, threads := range []int{1, 3} {
		model.SetNumThreads(threads)
		var shares []float64
		h.Residuals, h.Progress = "in_sample", func(share float64) error { shares = append(shares, share); return nil }
		c := must(model.CheckAssumptionHomoskedasticity(background, x, h))(t)
		r.checks("homoskedasticity", c, 0)
		for i := range y {
			if math.Abs(y[i]-c.Fitted[i]-c.Residuals[i]) > 1e-12 {
				t.Fatal(i, y[i], c.Fitted[i], c.Residuals[i])
			}
		}
		h.Residuals, h.KFolds, h.Progress = "out_of_fold", 4, nil
		r.checks("homoskedasticity_folds", must(model.CheckAssumptionHomoskedasticity(background, x, h))(t), 0)
		r.checks("independence", must(model.CheckAssumptionIndependence(background, o))(t), 0)
		if len(shares) == 0 {
			t.Error("no progress")
		}
	}
	h.Residuals, h.Tests = "in_sample", []string{"white"}
	white := must(model.CheckAssumptionHomoskedasticity(background, x, h))(t)
	if len(white.Tests) != 1 || white.Test("white") == nil || white.Test("bart") != nil {
		t.Error(white.Tests)
	}
	some := *o
	some.Tests, some.MaxLag, some.KNeighbors = []string{"morans_i", "ljung_box"}, 3, 4
	c := must(model.CheckAssumptionIndependence(background, &some))(t)
	r.checks("independence_some", c, 0)
	if c.Tests[0].Structure != "order" || c.Tests[1].Structure != "coordinates" || c.Fitted != nil {
		t.Error(c.Tests)
	}
	// the plots, drawn unless turned off, with the same tests
	drawn := func(c *AssumptionChecks) string {
		t.Helper()
		if c.Figure == nil {
			t.Fatal("no figure")
		}
		return string(must(c.Figure.JSON())(t))
	}
	normality := must(model.CheckAssumptionErrorNormality(nil))(t)
	r.checks("normality", normality, 1e-9)
	if text := drawn(normality); !strings.Contains(text, "Assessment of Normality") {
		t.Error(text[:min(300, len(text))])
	}
	quiet := must(model.CheckAssumptionErrorNormality(&NormalityOptions{Plot: false}))(t)
	r.checks("normality", quiet, 1e-9)
	h.Tests, h.Plot = nil, false
	unplotted := must(model.CheckAssumptionHomoskedasticity(background, x, h))(t)
	r.checks("homoskedasticity", unplotted, 0)
	if quiet.Figure != nil || unplotted.Figure != nil || c.Figure != nil {
		t.Error("a figure nobody asked for")
	}
	h.Plot = true
	fitted := drawn(must(model.CheckAssumptionHomoskedasticity(background, x, h))(t))
	if !strings.Contains(fitted, "Fitted Values") {
		t.Error("not against the fitted values")
	}
	// the plot shows the residuals that were tested, in sample or out of fold
	for _, residuals := range []string{"in_sample", "out_of_fold"} {
		h.Residuals = residuals
		for _, against := range []string{"yhats", "ys"} {
			h.HeteroPlot = against
			c := must(model.CheckAssumptionHomoskedasticity(background, x, h))(t)
			at := slices.Clone(c.Fitted)
			if against == "ys" {
				for i := range at {
					at[i] += c.Residuals[i]
				}
			}
			text := drawn(c)
			if text != string(must(must(PlotCheckAssumptionHomoskedasticity(at, c.Residuals, against == "yhats"))(t).JSON())(t)) || strings.Contains(text, "Actual Values") != (against == "ys") {
				t.Error(residuals, against, "the plot is not of the residuals tested")
			}
			if (residuals == "in_sample" && against == "yhats") != (text == fitted) {
				t.Error(residuals, against, "the plot of other residuals")
			}
		}
	}
	h.Residuals, h.HeteroPlot = "in_sample", "yhats"
	for part, wrong := range map[string]*HomoskedasticityOptions{"Residuals must be": {Residuals: "folds"}, "HeteroPlot must be": {HeteroPlot: "y"}, "KFolds": {Residuals: "out_of_fold", KFolds: 1}} {
		_, err := model.CheckAssumptionHomoskedasticity(background, x, wrong)
		wantError(t, err, part)
	}

	refused := func(part string, tests ...string) {
		t.Helper()
		_, err := model.CheckAssumptionHomoskedasticity(background, x, &HomoskedasticityOptions{Tests: tests, NumPermutations: 1, NumTrees: 1})
		wantError(t, err, part)
	}
	refused("there is no test", "levene")
	refused("ljung_box", "ljung_box")
	_, err := model.CheckAssumptionIndependence(background, nil)
	wantError(t, err, "structure")
	_, err = model.CheckAssumptionIndependence(background, &IndependenceOptions{Order: []float64{1, 2}})
	wantError(t, err, "per training row")
	enough := errors.New("enough")
	h.Tests, h.Progress = nil, func(float64) error { return enough }
	if _, err := model.CheckAssumptionHomoskedasticity(background, x, h); !errors.Is(err, enough) {
		t.Error(err)
	}
	stopped, cancel := context.WithCancel(background)
	cancel()
	if _, err := model.CheckAssumptionIndependence(stopped, o); !errors.Is(err, context.Canceled) {
		t.Error(err)
	}
	loaded := new(Model)
	if err := loaded.UnmarshalBinary(must(model.MarshalBinary())(t)); err != nil {
		t.Fatal(err)
	}
	_, err = loaded.CheckAssumptionErrorNormality(nil)
	wantError(t, err, "loaded model")
	_, err = loaded.CheckAssumptionIndependence(background, o)
	wantError(t, err, "loaded model")
	loaded.Close()
	if _, err := loaded.CheckAssumptionErrorNormality(nil); !errors.Is(err, ErrClosed) {
		t.Error(err)
	}
}

func TestSummaryGlanceAndTidyAreRs(t *testing.T) {
	for _, kind := range []string{"regression", "classification"} {
		r, model, loaded := checksReference(t, kind), fitReference(t, kind, 2), new(Model)
		if err := loaded.UnmarshalBinary(must(model.MarshalBinary())(t)); err != nil {
			t.Fatal(err)
		}
		v := must(model.SummaryValues(0.5))(t)
		r.summary("summary", v)
		if v.PredType != kind || v.RhatOf != "f(x)" || !(v.Values.Values("time_to_build")[0] >= 0) {
			t.Error(v)
		}
		// the errors of predictions of the training data are R's in-sample ones, but for the last bits: the summary's are of the sampler's own sums of the trees
		_, y := referenceProblem(t, kind, 2)
		test := must(model.BartPredictForTestData(background, referenceTable(t, kind), y, 0.5))(t)
		if kind == "regression" {
			r.near("summary.L1_err", []float64{test.RegressionErrors.L1}, 1e-12)
			r.near("summary.L2_err", []float64{test.RegressionErrors.L2}, 1e-12)
			r.near("summary.rmse", []float64{test.RegressionErrors.RMSE}, 1e-12)
		} else {
			matrix, counts := r.values["summary.confusion_matrix"], test.ClassificationErrors.Counts
			if !slices.Equal([]float64{matrix[0], matrix[1], matrix[3], matrix[4]}, []float64{float64(counts[0][0]), float64(counts[1][0]), float64(counts[0][1]), float64(counts[1][1])}) {
				t.Error(matrix, counts)
			}
		}
		r.summary("summary_loaded", must(loaded.SummaryValues(0.5))(t))
		g := must(model.Glance())(t)
		for what, value := range map[string]float64{"nobs": float64(g.NObs), "num_predictors": float64(g.NumPredictors), "num_trees": float64(g.NumTrees),
			"num_samples": float64(g.NumSamples), "num_chains": float64(g.NumChains), "rhat": g.Rhat, "sigma": g.Sigma, "rmse": g.RMSE, "r.squared": g.RSquared,
			"misclassification_error": g.MisclassificationError} {
			if _, known := r.values["glance."+what]; known {
				r.same("glance."+what, value)
			} else if !math.IsNaN(value) {
				t.Error(kind, what, value)
			}
		}
		if g := must(loaded.Glance())(t); g.NObs != 0 || !math.IsNaN(g.RMSE) || !math.IsNaN(g.MisclassificationError) {
			t.Error(g)
		}
		for name, countType := range map[string]CountType{"tidy": CountSplits, "tidy_trees": CountTrees} {
			var terms, shares, counts []float64
			for _, f := range must(model.Tidy(countType))(t) {
				terms, shares = append(terms, float64(slices.Index(model.FeatureNames(), f.Term))), append(shares, f.InclusionProportion)
				counts = append(counts, float64(f.Count))
			}
			r.same(name+".term", terms...)
			r.same(name+".inclusion_proportion", shares...)
			r.same(name+".count", counts...)
		}
		held := HeldOutData{NewData: referenceTable(t, kind), NewY: reversed(y.y)}
		if kind == "classification" {
			held = HeldOutData{NewData: held.NewData, NewLabels: reversed(y.labels)}
		}
		text := r.heldOut("errors", must(model.SummaryValues(0.5, held))(t), must(model.Summary())(t), must(model.Summary(held))(t))
		lines := func(text string) []string {
			return slices.DeleteFunc(strings.Split(text, "\n"), func(line string) bool { return strings.HasPrefix(line, "built in") })
		}
		if want := string(referenceFile(t, kind, "summary_held_out.txt")); !slices.Equal(lines(text), lines(want)) {
			t.Error(text, want)
		}
		if _, err := model.Summary(HeldOutData{NewData: held.NewData}); err == nil {
			t.Error("test data without responses")
		}
		if kind == "classification" {
			_, err := model.CheckAssumptionErrorNormality(nil)
			wantError(t, err, "regression")
			_, err = model.SummaryValues(1)
			wantError(t, err, "prob_rule")
			r.nothingIsLeft()
		}
	}
}

func reversed[T any](x []T) []T {
	out := slices.Clone(x)
	slices.Reverse(out)
	return out
}

// heldOut compares the errors of data given as test data, in the list and in the text.
func (r *studyReference) heldOut(name string, v *SummaryValues, without, with string) string {
	r.t.Helper()
	for _, what := range r.of(name) {
		r.same(name+"."+what, v.Values.Values(what)...)
	}
	if len(r.of(name)) != 3 || !strings.Contains(with, "held-out statistics (n = ") || strings.Contains(with, "held-out error:") || !strings.Contains(without, "held-out error:") {
		r.t.Error(name, without, with)
	}
	return with
}

func TestHeldOutErrorsOfTheExtendedModelsAreRs(t *testing.T) {
	r, d := checksReference(t, "extended"), readWrapperData(t)
	x, y, time := d.table(t, 0, d.n()), floats(t, d.columns["y"]), floats(t, d.columns["time"])
	levels := make([]string, len(y))
	censored := make([]bool, len(y))
	for i, v := range y {
		levels[i] = map[bool]string{true: "low", false: map[bool]string{true: "mid", false: "high"}[v <= 1.6]}[v <= 0.8]
		censored[i] = d.columns["event"][i] == "0"
	}
	fit := func(response Response, change func(o *Options, e *ExtendedOptions)) *ExtendedModel {
		o, e := smallExtended(2), DefaultExtendedOptions()
		change(o, e)
		return must(BartMachineExtended(background, x, response, o, e))(t)
	}
	linear := func(e *ExtendedOptions) { e.LinearCovariates = []string{"x2"} }
	ordinalOptions := DefaultExtendedOptions()
	linear(ordinalOptions)
	for name, c := range map[string]struct {
		model *ExtendedModel
		test  HeldOutData
	}{
		"mixed": {fit(Values(y), func(_ *Options, e *ExtendedOptions) { linear(e); e.RandomIntercepts = "g" }), HeldOutData{NewY: reversed(y)}},
		"mixed_class": {fit(Classes(d.columns["event"]), func(_ *Options, e *ExtendedOptions) { e.RandomIntercepts = "g" }),
			HeldOutData{NewLabels: reversed(d.columns["event"])}},
		"ordinal": {must(BartMachineOrdinal(background, x, levels, []string{"low", "mid", "high"}, smallExtended(2), ordinalOptions))(t),
			HeldOutData{NewLabels: reversed(levels)}},
		"heteroskedastic": {fit(Values(y), func(_ *Options, e *ExtendedOptions) { e.Heteroskedastic, e.NumVarianceTrees = true, 5 }), HeldOutData{NewY: reversed(y)}},
		"of_log":          {fit(Values(time), func(o *Options, _ *ExtendedOptions) { o.ResponseTransform = LogTransform }), HeldOutData{NewY: reversed(time)}},
	} {
		c.test.NewData = x
		text := r.heldOut("errors_"+name, must(c.model.SummaryValues(c.test))(t), must(c.model.Summary())(t), must(c.model.Summary(c.test))(t))
		if strings.Contains(text, "on the scale of y") != (name == "of_log") {
			t.Error(text)
		}
		c.model.Close()
	}
	r.nothingIsLeftOf("errors_")
	time = slices.Clone(time)
	for i := range time {
		time[i] = math.Log(time[i])
	}
	model := fit(Values(time), func(_ *Options, e *ExtendedOptions) { e.Censored = censored })
	defer model.Close()
	if text := must(model.Summary())(t); strings.Contains(text, "held-out error:") {
		t.Error(text)
	}
	_, err := model.Summary(HeldOutData{NewData: x, NewY: y})
	wantError(t, err, "censored")
}

func TestTidyAndAugmentOfACausalModelAreRs(t *testing.T) {
	r, d := checksReference(t, "causal"), readWrapperData(t)
	loaded := must(loadAs[*WrapperModel](filepath.Join("..", "bindings", "reference", "wrappers", "causal.bart")))(t)
	for name, level := range map[string]float64{"tidy": 0.95, "tidy_80": 0.8} {
		var estimate, sd, low, high, n []float64
		for i, e := range must(loaded.Tidy(level))(t) {
			if e.Term != []string{"ATE", "ATT", "ATC"}[i] {
				t.Error(e.Term)
			}
			estimate, sd, low, high, n = append(estimate, e.Estimate), append(sd, e.StdError), append(low, e.ConfLow), append(high, e.ConfHigh), append(n, float64(e.N))
		}
		r.same(name+".estimate", estimate...)
		r.same(name+".std.error", sd...)
		r.same(name+".conf.low", low...)
		r.same(name+".conf.high", high...)
		r.same(name+".n", n...)
	}
	r.nothingIsLeftOf("tidy") // the others are of a causal forest
	fitted, z := fitWrapperReference(t, d, "causal", 2), floats(t, d.columns["treatment"])
	fit := must(fitted.FitResults())(t)
	for i, u := range must(fitted.Augment(z))(t) {
		mean := fit.Values("mu_0")[i]
		if z[i] == 1 {
			mean = fit.Values("mu_1")[i]
		}
		if u.Fitted != mean || u.CATE != fit.Values("cate_mean")[i] || u.CATEUpper != fit.Values("cate_upper")[i] || u.Treatment != z[i] {
			t.Fatal(i, u)
		}
	}
	_, err := loaded.Augment(z)
	wantError(t, err, "training rows")
	_, err = fitted.Augment(z[:1])
	wantError(t, err, "1 values")
	_, err = fitWrapperReference(t, d, "hurdle", 2).Tidy(0.95)
	wantError(t, err, "causal")
	loaded.Close()
	if _, err := loaded.Tidy(0.95); !errors.Is(err, ErrClosed) {
		t.Error(err)
	}
}

func TestMulticlassSummariesAreRs(t *testing.T) {
	_, d := readColumns(t, "multiclass", "data.csv")
	r := checksReference(t, "multiclass")
	for _, method := range []string{"sequential", "probit_independent", "probit"} {
		opts, options := multiclassOptions(t, 2, method)
		x := multiclassTable(t, d, len(d["y"]))
		model := must(BartMachineMulticlass(background, x, d["y"], opts, options))(t)
		v := must(model.SummaryValues())(t)
		r.summary("summary_"+method, v)
		test := HeldOutData{NewData: x, NewLabels: reversed(d["y"])}
		r.heldOut("errors_"+method, must(model.SummaryValues(test))(t), must(model.Summary())(t), must(model.Summary(test))(t))
		if v.PredType != "multiclass" || v.MulticlassMethod != method || !slices.Equal(v.Classes, []string{"hi", "lo", "mid"}) {
			t.Error(v)
		}
	}
	r.nothingIsLeftOf("summary_")
}

// What the features do in a multiclass model: importance, partial dependence and the permutation test
func TestFeaturesOfMulticlassModelsAreRs(t *testing.T) {
	_, d := readColumns(t, "multiclass", "data.csv")
	r := checksReference(t, "multiclass")
	x, y := multiclassTable(t, d, len(d["y"])), d["y"]
	drawn := func(f *Figure, want string, count int) {
		t.Helper()
		if text := string(must(f.JSON())(t)); strings.Count(text, want) != count {
			t.Error(want, text[:min(300, len(text))])
		}
		if png := must(f.PNG(300, 200, 1))(t); len(png) < 1000 {
			t.Error(len(png))
		}
	}
	for method, forests := range map[string][]string{"sequential": {"lo vs later", "mid vs later"}, "probit_independent": {"hi", "lo", "mid"}, "probit": {"hi", "mid"}} {
		opts, options := multiclassOptions(t, 2, method)
		model := must(BartMachineMulticlass(background, x, y, opts, options))(t)
		defer model.Close()
		loaded := must(UnmarshalAny(must(model.MarshalBinary())(t)))(t).(*MulticlassModel)
		values := r.values["pd_"+method+".values"]
		r.same("pd_"+method+".values", values...)
		for _, m := range []*MulticlassModel{model, loaded} {
			for _, countType := range []CountType{CountSplits, CountTrees} {
				name := "importance_" + method
				if countType == CountTrees {
					name = "importance_trees_" + method
				}
				v := must(m.InvestigateVarImportance(countType))(t)
				if !slices.Equal(v.Forests, forests) || !slices.Equal(v.Features, m.FeatureNames()) || v.ByForest.Rows != len(forests) {
					t.Error(v)
				}
				terms := make([]int, len(v.Mean))
				for j := range terms {
					terms[j] = j
				}
				slices.SortStableFunc(terms, func(a, b int) int { return cmp.Compare(v.Mean[b], v.Mean[a]) })
				var term, mean, byForest []float64
				for _, j := range terms {
					term, mean, byForest = append(term, float64(j)), append(mean, v.Mean[j]), append(byForest, v.ByForest.Col(j)...)
				}
				r.same(name+".term", term...)
				r.same(name+".mean", mean...)
				r.same(name+".by_forest", byForest...)
				drawn(must(v.Plot(len(v.Mean)))(t), "average over the forests", 1)
			}
			pd := must(m.PdPlot(background, x, "x1", values, 0.95, true))(t)
			averages := pd.Averages
			if !slices.Equal(averages.Dims, []int{3, 100, 3}) {
				t.Error(averages.Dims)
			}
			r.same("pd_"+method+".draws", averages.Values...)
			drawn(pd.Figure, "class probability", 3)
			if quiet := must(m.PdPlot(background, x, "x1", values, 0.95, false))(t); quiet.Figure != nil || !slices.Equal(quiet.Averages.Values, averages.Values) {
				t.Error("a figure nobody asked for")
			}
			if _, err := plotMulticlassPartialDependence(values[:2], averages, m.ClassLabels(), 0.95, "x1"); err == nil {
				t.Error("two values of three")
			}
			if _, err := plotMulticlassPartialDependence(values, averages, []string{"a"}, 0.95, "x1"); err == nil {
				t.Error("one label of three")
			}
		}
		_, err := model.PdPlot(background, x, "x9", values, 0.95, true)
		wantError(t, err, "x9")
		loaded.Close()
		if _, err := loaded.InvestigateVarImportance(CountSplits); !errors.Is(err, ErrClosed) {
			t.Error(err)
		}
		if _, err := loaded.PdPlot(background, x, "x1", values, 0.95, true); !errors.Is(err, ErrClosed) {
			t.Error(err)
		}
		for name, columns := range map[string][]string{"test_g_" + method: {"g"}, "test_all_" + method: nil} {
			for _, threads := range []int{1, 2} {
				opts, options := multiclassOptions(t, threads, method)
				var shares []float64
				opts.Progress = func(share float64) error { shares = append(shares, share); return nil }
				test := must(CovImportanceTestMulticlass(background, x, y, opts, options, columns, 7))(t)
				r.same(name+".fit", test.Fit)
				r.same(name+".permuted_fits", test.PermutedFits...)
				r.same(name+".p_value", test.PValue)
				if !slices.IsSorted(shares) || len(shares) == 0 || shares[len(shares)-1] != 1 {
					t.Error(shares)
				}
				drawn(must(test.PlotMulticlass("bartMachine omnibus test for covariate importance (multiclass)"))(t), "Null Samples of Multiclass Brier Scores", 1)
			}
		}
		_, err = CovImportanceTestMulticlass(background, x, y, opts, options, []string{"x9"}, 7)
		wantError(t, err, "x9")
		_, err = CovImportanceTestMulticlass(background, x, y, opts, options, nil, 0)
		wantError(t, err, "at least one permutation")
		enough := errors.New("enough")
		opts.Progress = func(float64) error { return enough }
		if _, err := CovImportanceTestMulticlass(background, x, y, opts, options, nil, 7); !errors.Is(err, enough) {
			t.Error(err)
		}
	}
	r.nothingIsLeftOf("importance_", "pd_", "test_")
}

// The ATE of a causal forest that leaves flagged units out is over the others, as the ATT and the ATC.
func TestTidyOfACausalForestWithoutFlaggedUnitsIsRs(t *testing.T) {
	_, d := readColumns(t, "wrappers", "data.csv")
	r, y := checksReference(t, "causal"), floats(t, d["y"])
	b := DefaultBCFOptions()
	b.NumEffectTrees, b.OverlapCut, b.ExcludeFlagged = 5, 0.1, true
	for _, v := range floats(t, d["x1"]) {
		b.Propensity = append(b.Propensity, 0.3+float64(0.4*v)) // float64: no fused multiply-add (arm64), as in R
	}
	model := must(BartMachineBcf(background, firstOf(t, d, len(y)), floats(t, d["treatment"]), y, smallExtended(2), b))(t)
	defer model.Close()
	summary := must(model.SummaryValues())(t)
	r.same("forest.num_flagged", summary.Values("num_flagged")...)
	if slices.Equal(summary.Values("ate_draws"), summary.Values("averaged_ate_draws")) {
		t.Error("the two averages are the same")
	}
	for name, confLevel := range map[string]float64{"forest": 0.95, "forest_80": 0.8} {
		columns := map[string][]float64{}
		for _, e := range must(model.Tidy(confLevel))(t) {
			for what, v := range map[string]float64{"estimate": e.Estimate, "std.error": e.StdError, "conf.low": e.ConfLow, "conf.high": e.ConfHigh, "n": float64(e.N)} {
				columns[what] = append(columns[what], v)
			}
		}
		for what, values := range columns {
			r.same(name+"."+what, values...)
		}
	}
	r.nothingIsLeftOf("forest")
}

func TestBuildInfo(t *testing.T) {
	if info := must(BartMachineBuildInfo())(t); len(info) != 5 || info["version"] != EngineVersion() || info["fast_math"] != "false" {
		t.Error(info)
	}
}

func TestTheChoiceOfAGpu(t *testing.T) {
	defer SetBartMachineGpu("off")
	if err := SetBartMachineGpu("off"); err != nil || must(BartMachineGpuStatus())(t) != "CPU (no GPU was asked for)" {
		t.Error(err, must(BartMachineGpuStatus())(t))
	}
	if err := SetBartMachineGpu("auto"); err != nil || must(BartMachineGpuStatus())(t) == "" {
		t.Error(err)
	}
	for _, gpu := range must(BartMachineGpuDevices())(t) {
		if gpu.Memory <= 0 || gpu.Vendor == "" {
			t.Error(gpu)
		}
	}
	if err := SetBartMachineGpu("cuda"); err == nil || !strings.Contains(err.Error(), "gpu must be auto, off") {
		t.Error(err)
	}
}
