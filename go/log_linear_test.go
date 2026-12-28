package bartmachine

// The log-linear models (Murray 2021), counts and the multiclass method Logit, against what R gives (bindings/reference/log_linear, make_log_linear_reference.R): the bytes
// of the files, every number exactly and R's texts.

import (
	"bytes"
	"errors"
	"math"
	"path/filepath"
	"regexp"
	"slices"
	"strings"
	"testing"
)

func logLinearReference(t *testing.T, name string) (*studyReference, map[string]string) {
	names, values := referenceLines(t, "log_linear", name+".txt")
	texts := map[string]string{}
	for _, part := range strings.Split("\n"+string(referenceFile(t, "log_linear", "messages.txt")), "\n== ")[1:] {
		name, text, _ := strings.Cut(part, "\n")
		texts[name] = strings.TrimRight(text, "\n")
	}
	return &studyReference{t: t, names: names, values: values, compared: map[string]bool{}}, texts
}

// logLinearTable holds the first rows of the covariates; with holes, x2 is missing in the rows 0, 3, 6, ...
func logLinearTable(t *testing.T, d map[string][]string, rows int, holes bool) *Table {
	x2 := floats(t, d["x2"][:rows])
	for i := 0; holes && i < rows; i += 3 {
		x2[i] = math.NaN()
	}
	return NewTable().Numbers("x1", floats(t, d["x1"][:rows])).Numbers("x2", x2).Factor("g", d["g"][:rows])
}

func logLinearOptions(threads int) *Options {
	o := DefaultOptions()
	o.NumTrees, o.NumBurnIn, o.NumSamples, o.NumChains, o.Seed, o.NumThreads = 10, 50, 100, 2, Seed(7), threads
	return o
}

func logLinearPath(name string) string {
	return filepath.Join("..", "bindings", "reference", "log_linear", name+".bart")
}

func TestCountsAreRs(t *testing.T) {
	_, d := readColumns(t, "log_linear", "data.csv")
	exposure := floats(t, d["exposure"])
	for _, name := range []string{"poisson", "negative_binomial", "poisson_missing"} {
		r, texts := logLinearReference(t, name)
		holes, negativeBinomial := name == "poisson_missing", name == "negative_binomial"
		w, y, its := DefaultWrapperOptions(), floats(t, d["y_poisson"]), exposure[:10]
		if holes {
			its = nil
		} else {
			w.Exposure = exposure
		}
		if negativeBinomial {
			y = floats(t, d["y_nb"])
			w.Family, w.PriorSD, w.DispersionPrior, w.ConfLevel = NegativeBinomial, 0.7, [2]float64{4, 2}, 0.9
		}
		file := referenceFile(t, "log_linear", name+".bart")
		loaded := must(loadAs[*WrapperModel](logLinearPath(name)))(t)
		sameMasked(t, name, must(loaded.Summary())(t), texts[name+".loaded"])
		if fitted := must(loaded.FitResults())(t); len(fitted) != 0 {
			t.Error(fitted.Names())
		}
		models := []*WrapperModel{loaded}
		for _, threads := range []int{1, 4} {
			o := logLinearOptions(threads)
			if holes {
				o.UseMissingData, o.MissingIndicators, o.K, o.CovPriorVec = true, true, 3, []float64{1, 2, 1}
				o.InteractionConstraints = [][]string{{"x1"}, {"x2", "g"}}
			}
			model := must(BartMachineCount(background, logLinearTable(t, d, 80, holes), y, o, w))(t)
			sameMasked(t, name, must(model.Summary())(t), texts[name+".fit"])
			fitted := must(model.FitResults())(t)
			if (len(fitted) == 1) != negativeBinomial {
				t.Error(fitted.Names())
			}
			if negativeBinomial {
				r.same("dispersion_trace", fitted.Values("dispersion_trace")...)
			}
			models = append(models, model)
		}
		first := logLinearTable(t, d, 10, holes)
		for _, model := range models {
			if model.Kind() != KindCount || model.Kind().String() != "count" || !bytes.Equal(must(model.MarshalBinary())(t), file) {
				t.Errorf("%s: %v, or the bytes of the file differ", name, model.Kind())
			}
			expected := must(model.PredictCount(background, first, its, w.ConfLevel, true))(t)
			for _, what := range r.of("expected") {
				r.same("expected."+what, expected.Values(what)...)
			}
			rates := must(model.PredictCount(background, first, nil, 0.8, false))(t)
			for _, what := range r.of("rates") {
				r.same("rates."+what, rates.Values(what)...)
			}
			if rates.Get("mean_draws") != nil {
				t.Error("draws nobody asked for")
			}
			s := must(model.SummaryValues())(t)
			for _, what := range r.of("summary") {
				r.same("summary."+what, s.Values(map[bool]string{true: "num_rows", false: what}[what == "n"])...)
			}
			if (s.Values("negative_binomial")[0] == 1) != negativeBinomial || !slices.Equal(s.Values("dispersion"), r.values["dispersion"]) {
				t.Error("the dispersion")
			}
			r.compared["dispersion"] = true
			model.Close()
		}
		r.nothingIsLeft()
	}
}

func TestExposuresAndRefusalsOfCounts(t *testing.T) {
	_, d := readColumns(t, "log_linear", "data.csv")
	x, first, y := logLinearTable(t, d, 80, false), logLinearTable(t, d, 10, false), floats(t, d["y_poisson"])
	model := must(loadAs[*WrapperModel](logLinearPath("poisson")))(t)
	one := must(model.PredictCount(background, first, []float64{10}, 0.95, true))(t)
	each := must(model.PredictCount(background, first, slices.Repeat([]float64{10}, 10), 0.95, true))(t)
	for i := range one {
		sameNumbers(t, one[i].Name, one[i].Values, each[i].Values)
	}
	_, err := model.PredictCount(background, first, []float64{0}, 0.95, false)
	wantError(t, err, "exposure must be positive")
	_, err = model.PredictCount(background, first, []float64{1, 2}, 0.95, false)
	wantError(t, err, "exposure")
	_, err = model.PredictHurdle(background, first, 0.95, nil, false)
	wantError(t, err, "another kind")
	each2 := func(f func(v float64) float64) []float64 {
		out := slices.Clone(y)
		for i := range out {
			out[i] = f(out[i])
		}
		return out
	}
	refused := func(part string, x *Table, y []float64, change func(o *Options, w *WrapperOptions)) {
		t.Helper()
		o, w := logLinearOptions(2), DefaultWrapperOptions()
		change(o, w)
		_, err := BartMachineCount(background, x, y, o, w)
		wantError(t, err, part)
	}
	nothing := func(*Options, *WrapperOptions) {}
	refused("whole numbers", x, each2(func(v float64) float64 { return v + 0.5 }), nothing)
	refused("not negative", x, each2(func(v float64) float64 { return -v }), nothing)
	refused("All counts are 0", x, each2(func(float64) float64 { return 0 }), nothing)
	refused("y", x, y[1:], nothing)
	refused("missing", logLinearTable(t, d, 80, true), y, nothing)
	refused("exposure must be positive", x, y, func(_ *Options, w *WrapperOptions) { w.Exposure = each2(func(float64) float64 { return -1 }) })
	refused("Exposure", x, y, func(_ *Options, w *WrapperOptions) { w.Exposure = y[1:] })
	refused("prior_sd", x, y, func(_ *Options, w *WrapperOptions) { w.PriorSD = 0 })
	refused("dispersion_prior", x, y, func(_ *Options, w *WrapperOptions) { w.DispersionPrior[0] = 0 })
	refused("does not support sample_k", x, y, func(o *Options, _ *WrapperOptions) { o.SampleK = Bool(true) })
	refused("does not support num_warm_start", x, y, func(o *Options, _ *WrapperOptions) { o.NumWarmStart = 5 })
	refused("does not support dispersed_starts", x, y, func(o *Options, _ *WrapperOptions) { o.DispersedStarts = true })
	refused("q is for the error variance", x, y, func(o *Options, _ *WrapperOptions) { o.Q = 0.99 })
	enough, o := errors.New("enough"), logLinearOptions(2)
	o.Progress = func(float64) error { return enough }
	if _, err := BartMachineCount(background, x, y, o, nil); !errors.Is(err, enough) {
		t.Error(err)
	}
}

// The summary of a multiclass model names no cores, which timeOfBuild wants: "built in 0.06 secs with 10 trees per forest"
var timeOfLogit = regexp.MustCompile(`built in [0-9.]+ secs with`)

func TestLogitIsRs(t *testing.T) {
	r, texts := logLinearReference(t, "logit")
	_, d := readColumns(t, "multiclass", "data.csv")
	x, first, y := multiclassTable(t, d, len(d["y"])), multiclassTable(t, d, 10), d["y"]
	logit := DefaultMulticlassOptions()
	logit.MulticlassMethod = Logit
	file := referenceFile(t, "log_linear", "logit.bart")
	loaded := must(loadAs[*MulticlassModel](logLinearPath("logit")))(t)
	sameMasked(t, "loaded", must(loaded.Summary())(t), texts["logit.loaded"])
	models := []*MulticlassModel{loaded}
	for _, threads := range []int{1, 4} {
		o := logLinearOptions(threads)
		o.Verbose = true
		var model *MulticlassModel
		out, _ := said(t, func() (err error) {
			model, err = BartMachineMulticlass(background, x, y, o, logit)
			return err
		})
		sameText(t, "messages", out, texts["logit.messages"])
		sameText(t, "fit", strings.TrimRight(timeOfLogit.ReplaceAllString(must(model.Summary())(t), "built in <time> secs with"), "\n"), texts["logit.fit"])
		fitted := must(model.FitResults())(t)
		for _, what := range r.of("fit") {
			r.same("fit."+what, fitted.Values(what)...)
		}
		c := DefaultConvergenceOptions()
		c.NumRows = 5
		diagnostics := must(model.BartMachineConvergenceDiagnostics(background, x, c))(t)
		sameText(t, "convergence", strings.TrimRight(diagnostics.Text, "\n"), texts["logit.convergence"])
		for _, what := range r.of("convergence") {
			r.same("convergence."+what, diagnostics.Results.Values(what)...)
		}
		models = append(models, model)
	}
	for _, m := range models {
		if m.Method() != Logit || m.Kind() != KindMulticlassLogit || m.Kind().String() != "multiclass_logit" || !bytes.Equal(must(m.MarshalBinary())(t), file) {
			t.Error(m.Kind(), "or the bytes of the file differ")
		}
		r.same("probabilities.mean", must(m.Predict(background, first))(t).Data...)
		r.same("probabilities.draws", must(m.BartMachineGetPosterior(background, first))(t).Values...)
		r.same("credible_intervals", must(m.CalcCredibleIntervals(background, first, 0.95))(t).Values...)
		for name, countType := range map[string]CountType{"importance": CountSplits, "importance_trees": CountTrees} {
			v := must(m.InvestigateVarImportance(countType))(t)
			r.same(name+".by_forest", v.ByForest.Data...)
			r.same(name+".mean", v.Mean...)
			if !slices.Equal(v.Forests, m.ClassLabels()) {
				t.Error(v.Forests)
			}
		}
		pd := must(m.PdPlot(background, x, "x1", r.values["pd.values"], 0.95, false))(t)
		r.same("pd.values", pd.Values...)
		r.same("pd.draws", pd.Averages.Values...)
		v := must(m.SummaryValues(HeldOutData{NewData: x, NewLabels: reversed(y)}))(t)
		if v.MulticlassMethod != "logit" {
			t.Error(v.MulticlassMethod)
		}
		for _, what := range r.of("errors") {
			r.same("errors."+what, v.Values.Values(what)...)
		}
	}
	test := must(CovImportanceTestMulticlass(background, x, y, logLinearOptions(2), logit, []string{"g"}, 7))(t)
	r.same("test_g.fit", test.Fit)
	r.same("test_g.permuted_fits", test.PermutedFits...)
	r.same("test_g.p_value", test.PValue)

	cv := DefaultCVOptions()
	cv.NumTreesCVs = []int{5, 10}
	for _, f := range r.values["cv.folds"] {
		cv.Folds.FoldsVec = append(cv.Folds.FoldsVec, int32(f)-1)
	}
	o := logLinearOptions(2)
	o.Verbose = true
	var fit *MulticlassCVFit
	out, _ := said(t, func() (err error) {
		fit, err = BartMachineMulticlassCV(background, x, y, o, logit, cv)
		return err
	})
	if !strings.HasPrefix(out, texts["logit.cv"]) || fit.Model.Method() != Logit {
		t.Error(out)
	}
	ks := slices.Sorted(slices.Values(fit.CVStats.Values("k")))
	if !slices.Equal(slices.Compact(ks), []float64{1, 2, 3.5}) {
		t.Error(ks)
	}
	r.same("cv.mean", must(fit.Model.Predict(background, first))(t).Data...)
	for _, what := range r.of("cv") {
		switch what {
		case "mean":
		case "folds":
			r.same("cv.folds", from1(fit.Folds)...)
		default:
			r.same("cv."+what, fit.CVStats.Values(what)...)
		}
	}
	r.nothingIsLeft()

	for part, change := range map[string]func(o *Options){"does not support sample_k": func(o *Options) { o.SampleK = Bool(true) },
		"does not support num_warm_start":   func(o *Options) { o.NumWarmStart = 5 },
		"does not support dispersed_starts": func(o *Options) { o.DispersedStarts = true }} {
		o := logLinearOptions(2)
		change(o)
		_, err := BartMachineMulticlass(background, x, y, o, logit)
		wantError(t, err, part)
		_, err = BartMachineMulticlassCV(background, x, y, o, logit, cv)
		wantError(t, err, part)
	}
	bad := *logit
	bad.ReferenceClass = "lo"
	_, err := BartMachineMulticlass(background, x, y, logLinearOptions(2), &bad)
	wantError(t, err, "only")
	bad = *logit
	bad.ClassOrder = []string{"lo", "hi"}
	_, err = BartMachineMulticlass(background, x, y, logLinearOptions(2), &bad)
	wantError(t, err, "only")
}
