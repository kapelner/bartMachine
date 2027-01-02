package bartmachine

// The models whose sampler does more than the trees, and Bayesian causal forests, against bindings/reference/extended (what R gives:
// make_extended_reference.R): the same files (of bcf the MD5 sum), numbers with ==, texts line for line with the build time masked

import (
	"bytes"
	"context"
	"crypto/md5"
	"encoding/hex"
	"errors"
	"fmt"
	"math"
	"path/filepath"
	"regexp"
	"slices"
	"strings"
	"testing"
)

func extendedTexts(t *testing.T) map[string]string {
	texts := map[string]string{}
	for _, part := range strings.Split("\n"+string(referenceFile(t, "extended", "messages.txt")), "\n== ")[1:] {
		name, text, _ := strings.Cut(part, "\n")
		texts[name] = strings.TrimRight(text, "\n")
	}
	return texts
}

var timeOfBuild = regexp.MustCompile(`built in [0-9.e-]+ secs on [0-9]+ cores?,`)

func sameMasked(t *testing.T, name, got, want string) {
	t.Helper()
	sameText(t, name, strings.TrimRight(timeOfBuild.ReplaceAllString(got, "built in <time> secs on 2 cores,"), "\n"), want)
}

// wrapperRows are the predictors of the data at some rows, with the groups.
func wrapperRows(t *testing.T, d map[string][]string, rows []int, groups []string) *Table {
	pick := func(name string) []float64 {
		all := floats(t, d[name])
		out := make([]float64, len(rows))
		for i, r := range rows {
			out[i] = all[r]
		}
		return out
	}
	return NewTable().Numbers("x1", pick("x1")).Numbers("x2", pick("x2")).Factor("g", groups)
}

func firstOf(t *testing.T, d map[string][]string, n int) *Table {
	rows := make([]int, n)
	for i := range rows {
		rows[i] = i
	}
	return wrapperRows(t, d, rows, d["g"][:n])
}

func smallExtended(threads int) *Options {
	o := DefaultOptions()
	o.NumTrees, o.NumBurnIn, o.NumSamples, o.NumChains, o.Seed, o.NumThreads = 10, 50, 100, 2, Seed(7), threads
	return o
}

// sameResults compares those of the results that the reference has.
func (r *studyReference) sameResults(prefix string, results Results) {
	r.t.Helper()
	for _, a := range results {
		if _, known := r.values[prefix+a.Name]; known {
			r.same(prefix+a.Name, a.Values...)
		}
	}
}

func extendedReference(t *testing.T, name string) *studyReference {
	names, values := referenceLines(t, "extended", name+".txt")
	return &studyReference{t: t, names: names, values: values, compared: map[string]bool{}}
}

// ofLog is a fit of log(y)
func ofLog(fit func(o *Options) (*ExtendedModel, error)) func(o *Options) (*ExtendedModel, error) {
	return func(o *Options) (*ExtendedModel, error) {
		o.ResponseTransform = LogTransform
		return fit(o)
	}
}

func TestModelsOfLogYAreRs(t *testing.T) {
	_, d := readColumns(t, "wrappers", "data.csv")
	n := len(d["y"])
	x, y, r := firstOf(t, d, n), floats(t, d["time"]), extendedReference(t, "of_log_cv")
	fold := make([]int32, n)
	for i := range fold {
		fold[i] = int32(i % 3)
	}
	log := func(threads int) *Options {
		o := smallExtended(threads)
		o.ResponseTransform = LogTransform
		return o
	}
	if DefaultOptions().ResponseTransform != NoTransform {
		t.Error("log(y) is modelled by default")
	}
	for _, threads := range []int{1, 3} {
		cv := must(KFoldCv(background, x, Values(y), log(threads), nil, Folds{FoldsVec: fold, KFolds: 3}))(t)
		r.same("cv.y_hat", cv.Data...)
		e := cv.RegressionErrors[0]
		r.same("cv.L1_err", e.L1)
		r.same("cv.L2_err", e.L2)
		r.same("cv.rmse", e.RMSE)
		r.same("cv.PseudoRsq", e.PseudoRsq)
	}
	grid := DefaultCVOptions()
	grid.NumTreesCVs, grid.KCVs, grid.NuQCVs, grid.Folds = []int{5, 10}, []float64{2, 3}, [][2]float64{{3, 0.9}}, Folds{FoldsVec: fold, KFolds: 3}
	tuned := must(BartMachineExtendedCV(background, x, Values(y), log(2), grid))(t)
	var stats []float64
	for _, name := range []string{"k", "nu", "q", "num_trees", "oos_error", "alpha"} {
		stats = append(stats, tuned.CVStats.Values(name)...)
	}
	r.same("tuned.stats", stats...)
	r.same("tuned.mean", must(tuned.Model.Predict(background, firstOf(t, d, 9), 0.95, false))(t).Values("mean")...)
	if !tuned.Model.IsLogResponse() || !slices.Equal(tuned.Folds, fold) {
		t.Error(tuned.Model.Kind(), tuned.Folds)
	}
	cv := must(KFoldCvExtended(background, x, Values(y), log(2), noiseOfFive(), nil, Folds{FoldsVec: fold, KFolds: 3}, LogDensityLoss))(t)
	r.same("cv_hetero.y_hat", cv.Data...)
	r.same("cv_hetero.L1_err", cv.RegressionErrors[0].L1)
	r.same("cv_hetero.L2_err", cv.RegressionErrors[0].L2)
	r.same("cv_hetero.rmse", cv.RegressionErrors[0].RMSE)
	r.same("cv_hetero.PseudoRsq", cv.RegressionErrors[0].PseudoRsq)
	r.same("cv_hetero.log_density", cv.LogDensity...)
	r.same("cv_hetero.pointwise_log_density", cv.PointwiseLogDensity.Data...)
	noise := *grid
	noise.HeteroskedasticCVs, noise.NumVarianceTrees = []bool{false, true}, 5
	best := must(BartMachineExtendedCV(background, x, Values(y), log(2), &noise))(t)
	stats = nil
	for _, name := range []string{"k", "nu", "q", "num_trees", "oos_error", "alpha", "heteroskedastic"} {
		stats = append(stats, best.CVStats.Values(name)...)
	}
	r.same("tuned_hetero.stats", stats...)
	r.same("tuned_hetero.mean", must(best.Model.Predict(background, firstOf(t, d, 9), 0.95, false))(t).Values("mean")...)
	if !best.Model.IsLogResponse() || best.Model.IsHeteroskedastic() != (best.CVStats.Values("heteroskedastic")[0] == 1) {
		t.Error(best.Model.Kind(), best.CVStats)
	}
	r.nothingIsLeft()

	refused := func(part string, y Response, change func(e *ExtendedOptions)) {
		t.Helper()
		e := DefaultExtendedOptions()
		change(e)
		_, err := BartMachineExtended(background, x, y, log(1), e)
		wantError(t, err, part)
	}
	withZero := slices.Clone(y)
	withZero[0] = 0
	refused("needs y > 0", Values(withZero), func(*ExtendedOptions) {})
	refused("for regression", Classes(d["event"]), func(*ExtendedOptions) {})
	refused("does not support censored", Values(y), func(e *ExtendedOptions) { e.Censored = make([]bool, n) })
	_, err := BartMachine(background, x, Values(y), log(1))
	wantError(t, err, "bart_machine_extended")
	_, err = BartMachineCV(background, x, Values(y), log(1), grid)
	wantError(t, err, "bart_machine_extended")
	_, err = BartMachineExtendedCV(background, x, Values(y), smallExtended(1), grid)
	wantError(t, err, "response_transform")
	unknown := smallExtended(1)
	unknown.ResponseTransform = 7
	_, err = BartMachineExtended(background, x, Values(y), unknown, nil)
	wantError(t, err, "response_transform")
}

// sameExtendedDiagnostics compares the convergence diagnostics, whose f(x) is that of the whole model, with R's.
func sameExtendedDiagnostics(t *testing.T, name string, d *ConvergenceDiagnostics) {
	t.Helper()
	all, values := referenceLines(t, "extended", "convergence.txt")
	var names []string
	of := map[string][]float64{}
	for _, key := range all {
		if what, mine := strings.CutPrefix(key, name+"."); mine {
			names = append(names, what)
			of[what] = values[key]
		}
	}
	_, text, found := strings.Cut("\n"+string(referenceFile(t, "extended", "convergence_messages.txt")), "\n== "+name+"\n")
	if text, _, _ = strings.Cut(text, "== "); !found {
		t.Fatal("the reference has no text", name)
	}
	sameDiagnosticsAs(t, name, names, of, text, d)
}

func TestExtendedModelsAreRs(t *testing.T) {
	_, d := readColumns(t, "wrappers", "data.csv")
	n := len(d["y"])
	x, y, texts := firstOf(t, d, n), floats(t, d["y"]), extendedTexts(t)
	levels, labels := []string{"low", "mid", "high"}, make([]string, n)
	logTime, censored, upper := extendedReference(t, "censored_response").values["log_time"], make([]bool, n), slices.Clone(y)
	for i := range n {
		labels[i] = levels[2]
		if y[i] <= 0.8 {
			labels[i] = levels[0]
		} else if y[i] <= 1.6 {
			labels[i] = levels[1]
		}
		censored[i] = floats(t, d["event"][i:i+1])[0] == 0
		if i%3 == 0 {
			upper[i] += 0.5
		}
	}
	parts := func(change func(e *ExtendedOptions)) *ExtendedOptions {
		e := DefaultExtendedOptions()
		change(e)
		return e
	}
	extended := func(y Response, change func(e *ExtendedOptions)) func(o *Options) (*ExtendedModel, error) {
		return func(o *Options) (*ExtendedModel, error) {
			return BartMachineExtended(background, x, y, o, parts(change))
		}
	}
	ordinal := func(change func(e *ExtendedOptions)) func(o *Options) (*ExtendedModel, error) {
		return func(o *Options) (*ExtendedModel, error) {
			return BartMachineOrdinal(background, x, labels, levels, o, parts(change))
		}
	}
	x2 := []string{"x2"}
	for _, c := range []struct {
		name    string
		kind    Kind
		classes []string
		fit     func(o *Options) (*ExtendedModel, error)
	}{
		{"mixed", KindRandomIntercepts, nil, extended(Values(y), func(e *ExtendedOptions) { e.LinearCovariates, e.RandomIntercepts = x2, "g" })},
		{"mixed_class", KindRandomIntercepts, []string{"0", "1"}, extended(Classes(d["event"]), func(e *ExtendedOptions) { e.RandomIntercepts = "g" })},
		{"censored", KindCensored, nil, extended(Values(logTime), func(e *ExtendedOptions) { e.Censored = censored })},
		{"interval", KindLinearPart, nil, extended(Values(y), func(e *ExtendedOptions) { e.LinearCovariates, e.YUpper = x2, upper })},
		{"ordinal", KindOrdinal, levels, ordinal(func(e *ExtendedOptions) { e.LinearCovariates = x2 })},
		{"ordinal_cloglog", KindOrdinal, levels, ordinal(func(e *ExtendedOptions) { e.OrdinalLink = CloglogLink })},
		{"heteroskedastic", KindHeteroskedastic, nil, extended(Values(y), func(e *ExtendedOptions) { e.Heteroskedastic, e.NumVarianceTrees = true, 5 })},
		{"heteroskedastic_prior", KindHeteroskedastic, nil, extended(Values(y), func(e *ExtendedOptions) {
			e.Heteroskedastic, e.NumVarianceTrees, e.VariancePriorSD = true, 5, 0.5
		})},
		{"of_log", KindLogResponse, nil, ofLog(extended(Values(floats(t, d["time"])), func(*ExtendedOptions) {}))},
		{"of_log_mixed", KindLogResponse, nil, ofLog(extended(Values(floats(t, d["time"])), func(e *ExtendedOptions) {
			e.LinearCovariates, e.RandomIntercepts, e.Heteroskedastic, e.NumVarianceTrees = x2, "g", true, 5
		}))},
	} {
		t.Run(c.name, func(t *testing.T) {
			r, file := extendedReference(t, c.name), referenceFile(t, "extended", c.name+".bart")
			var model *ExtendedModel
			for _, threads := range []int{1, 2} {
				o := smallExtended(threads)
				o.Progress = func(share float64) error {
					if share < 0 || share > 1 {
						t.Error(share)
					}
					return nil
				}
				model = must(c.fit(o))(t)
				defer model.Close()
				if !bytes.Equal(must(model.MarshalBinary())(t), file) {
					t.Errorf("the file differs from R's with %d threads", threads)
				}
			}
			path := filepath.Join(t.TempDir(), "model.bart")
			if err := model.BartMachineSave(path); err != nil {
				t.Fatal(err)
			}
			loaded, ok := must(BartMachineLoad(path))(t).(*ExtendedModel)
			if !ok || !bytes.Equal(must(loaded.MarshalBinary())(t), file) {
				t.Fatal("the model is loaded as another")
			}
			for state, m := range map[string]*ExtendedModel{"fit": model, "loaded": loaded} {
				if m.Kind() != c.kind || m.NumSamples() != 100 || !slices.Equal(m.Classes(), c.classes) {
					t.Error(m.Kind(), m.NumSamples(), m.Classes())
				}
				groups := slices.Clone(d["g"][:10])
				if groups[9] = d["g"][0]; m.RandomIntercepts() != "" { // the tenth row is like the first, but of a new group
					groups[9] = "d"
					if m.RandomIntercepts() != "g" || !slices.Equal(m.Groups(), []string{"a", "b", "c"}) {
						t.Error(m.RandomIntercepts(), m.Groups())
					}
				}
				rows := wrapperRows(t, d, []int{0, 1, 2, 3, 4, 5, 6, 7, 8, 0}, groups)
				predictions := must(m.Predict(background, rows, 0.95, true))(t)
				r.sameResults("", predictions)
				if must(m.Predict(background, rows, 0.95, false))(t).Get("draws") != nil {
					t.Error("there are draws that were not asked for")
				}
				sd, err := m.BartMachineGetSdPosterior(background, rows)
				heteroskedastic := c.kind == KindHeteroskedastic || c.name == "of_log_mixed"
				if heteroskedastic {
					r.same("sd_draws", must(sd, err)(t).Data...)
				} else {
					wantError(t, err, "This model was not built with Heteroskedastic = true.")
				}
				part, err := m.GetLinearPart()
				if m.LinearCovariates() == nil && m.RandomIntercepts() == "" {
					wantError(t, err, "neither")
				} else {
					r.sameResults("", must(part, err)(t))
				}
				cutpoints, err := m.GetCutpoints()
				if c.kind == KindOrdinal {
					r.same("cutpoints", must(cutpoints, err)(t).Data...)
				} else {
					wantError(t, err, "ordinal")
				}
				classes, err := m.PredictClass(background, rows, 0.5)
				if c.classes == nil {
					wantError(t, err, "no classes")
				} else {
					for i, class := range must(classes, err)(t) {
						k := predictions.Values("mean")[i]
						if c.kind == KindOrdinal {
							k = predictions.Values("class")[i]
						} else if k = 0; predictions.Values("mean")[i] > 0.5 {
							k = 1
						}
						if class != c.classes[int(k)] {
							t.Error(i, class, k)
						}
					}
				}
				if m.IsCensored() != (c.name == "censored" || c.name == "interval") || m.IsHeteroskedastic() != heteroskedastic || m.IsLogResponse() != (c.kind == KindLogResponse) {
					t.Error(m.IsCensored(), m.IsHeteroskedastic(), m.IsLogResponse())
				}
				if c.name == "censored" {
					o := DefaultAFTOptions()
					o.KeepDraws = true
					r.sameResults("aft.", must(m.BartMachineAftSurvival(background, rows, []float64{0.5, 1, 2}, o))(t))
				}
				sameMasked(t, c.name+"."+state, must(m.Summary())(t), texts[c.name+"."+state])
				// the trees alone, without the columns of the other parts
				trees := must(m.Trees())(t)
				columns := 3 - len(m.LinearCovariates())
				if m.RandomIntercepts() != "" {
					columns--
				}
				if len(trees.TrainingColumns()) != columns || sum(must(trees.GetVarCountsOverChain(CountSplits))(t).Data) == 0 {
					t.Error(trees.TrainingColumns())
				}
				if _, _, known := trees.Classes(); known != m.IsClassification() {
					t.Error("the classes of the trees")
				}
				trees.Close()
				nine, extra := firstOf(t, d, 9), firstOf(t, d, 9).Numbers("extra", make([]float64, 9))
				if text := must(m.NewDataWarning(nine))(t); text != "" {
					t.Error(text)
				}
				m.SetVerbose(true)
				if out, err := said(t, func() error { _, err := m.Predict(background, extra, 0.95, false); return err }); out != "" || !strings.Contains(err, "extra") {
					t.Error(out, err)
				}
				m.SetVerbose(false)
			}
			r.nothingIsLeft()
			sameExtendedDiagnostics(t, c.name, must(model.BartMachineConvergenceDiagnostics(background, x, nil))(t))
			none := DefaultConvergenceOptions()
			none.NumRows = 0
			if slices.Contains([]string{"mixed", "ordinal", "of_log"}, c.name) {
				sameExtendedDiagnostics(t, c.name+"_loaded", must(loaded.BartMachineConvergenceDiagnostics(background, nil, none))(t))
			}
			if c.name == "mixed" {
				o := &ConvergenceOptions{Rows: []int{4, 0, 59, 21, 36}, RhatThreshold: 1.05, GewekeFrac1: 0.2, GewekeFrac2: 0.4, GewekeZThreshold: 1, MaxRowsShown: 1}
				sameExtendedDiagnostics(t, "mixed_rows", must(model.BartMachineConvergenceDiagnostics(background, x, o))(t))
				_, err := model.BartMachineConvergenceDiagnostics(background, nil, nil)
				wantError(t, err, "training data")
				_, err = model.BartMachineConvergenceDiagnostics(background, NewTable().Numbers("x1", floats(t, d["x1"])), nil)
				wantError(t, err, "x2")
			}
			fitted, inSample := must(model.FitResults())(t).Values("in_sample_mean"), must(model.Predict(background, x, 0.95, false))(t).Values("mean")
			for i := range inSample {
				if c.kind == KindLogResponse { // that of the fit is on the scale of log(y), and the mean of y is above exp() of it
					if len(fitted) != n || inSample[i] <= math.Exp(fitted[i]) {
						t.Error(i, fitted[i], inSample[i])
					}
				} else if math.Abs(fitted[i]-inSample[i]) > 1e-12*math.Abs(fitted[i]) {
					t.Error(i, fitted[i], inSample[i])
				}
			}
			if len(must(loaded.FitResults())(t)) != 0 {
				t.Error("a loaded model has results of the fit")
			}
			// the list of summary(), Glance and what a verbose fit prints, of the models of bindings/reference/checks
			if checks, text := checksReference(t, "extended"), checksTexts(t)[c.name]; text != "" {
				var fitted *ExtendedModel
				out, warnings := said(t, func() (err error) {
					o := smallExtended(2)
					o.Verbose = true
					fitted, err = c.fit(o)
					return err
				})
				sameText(t, c.name, out, text)
				if out, warnings := said(t, func() error { _, err := c.fit(smallExtended(2)); return err }); out != "" || warnings != "" {
					t.Error(out, warnings)
				}
				v, g := must(fitted.SummaryValues())(t), must(fitted.Glance())(t)
				if c.name != "interval" && c.name != "ordinal_cloglog" { // of which the reference has the messages only
					checks.summary("summary_"+c.name, v)
				}
				if warnings != "" || g.NObs != n || g.PredType != v.PredType || (g.PredType == "ordinal") != (c.kind == KindOrdinal) {
					t.Error(warnings, g, v.PredType)
				}
				if c.name == "heteroskedastic" { // the numbers are checked against R's above
					noise := []float64{v.Values.Values("noise_sd_min")[0], v.Values.Values("noise_sd_median")[0], v.Values.Values("noise_sd_max")[0]}
					if !math.IsNaN(g.Sigma) || !slices.Equal(noise, []float64{g.NoiseSdMin, g.NoiseSdMedian, g.NoiseSdMax}) || !slices.IsSorted(noise) {
						t.Error(g, noise)
					}
				}
				if g.PredType != "regression" {
					_, err := fitted.CheckAssumptionErrorNormality(nil)
					wantError(t, err, "regression")
				} else if c.name != "interval" {
					normality := must(fitted.CheckAssumptionErrorNormality(nil))(t)
					checks.checks("normality_"+c.name, normality, 1e-9)
					checks.near("summary_"+c.name+".normality_p_val", []float64{normality.Test("shapiro_wilk").PValue}, 1e-9)
					checks.near("summary_"+c.name+".zero_mean_p_val", []float64{normality.Test("t_test_mean_zero").PValue}, 1e-9)
					_, err := must(fitted.Trees())(t).CheckAssumptionHomoskedasticity(background, x, nil)
					wantError(t, err, "linear part")
				}
			}
			if c.name == "mixed" { // R's plot_y_vs_yhat() of such a model
				at := must(model.Predict(background, x, 0.95, false))(t)
				future := make([]Interval, n)
				for i := range future {
					future[i] = Interval{at.Values("prediction_lower")[i], at.Values("prediction_upper")[i]}
				}
				figure := must(PlotYVsYhat(y, at.Values("mean"), future, PredictionIntervals, 0.95, true))(t)
				if png := must(figure.PNG(300, 200, 1))(t); len(png) < 1000 {
					t.Error(len(png))
				}
			}
			enough := errors.New("enough")
			o := smallExtended(1)
			o.Progress = func(float64) error { return enough }
			if _, err := c.fit(o); !errors.Is(err, enough) {
				t.Error(err)
			}
			loaded.Close()
			if _, err := loaded.Predict(background, x, 0.95, false); !errors.Is(err, ErrClosed) || loaded.Classes() != nil || loaded.Kind() != 0 {
				t.Error(err)
			}
		})
	}

	refused := func(part string, change func(e *ExtendedOptions)) {
		t.Helper()
		_, err := BartMachineExtended(background, x, Values(y), smallExtended(1), parts(change))
		wantError(t, err, part)
	}
	refused("none of the parts", func(*ExtendedOptions) {})
	refused("x9", func(e *ExtendedOptions) { e.LinearCovariates = []string{"x9"} })
	refused("numbers", func(e *ExtendedOptions) { e.LinearCovariates = []string{"g"} })
	refused("twice", func(e *ExtendedOptions) { e.LinearCovariates = []string{"x1", "x1"} })
	refused("factor", func(e *ExtendedOptions) { e.RandomIntercepts = "x1" })
	refused("below y", func(e *ExtendedOptions) { e.YUpper = make([]float64, n); e.YUpper[0] = y[0] - 1 })
	refused("at least one predictor", func(e *ExtendedOptions) { e.LinearCovariates, e.RandomIntercepts = []string{"x1", "x2"}, "g" })
	refused("not both", func(e *ExtendedOptions) { e.Censored, e.YUpper = censored, upper })
	refused("per row", func(e *ExtendedOptions) { e.Censored = []bool{true} })
	_, err := BartMachineOrdinal(background, x, labels, []string{"low", "mid"}, smallExtended(1), nil)
	wantError(t, err, "not one of the levels")
	_, err = BartMachineOrdinal(background, x, labels, []string{"low", "mid", "high", "top"}, smallExtended(1), nil)
	wantError(t, err, "every level")
	_, err = BartMachineOrdinal(background, x, labels, levels, smallExtended(1), parts(func(e *ExtendedOptions) { e.Censored = censored }))
	wantError(t, err, "ordinal")
	forest := referenceFile(t, "extended", "bcf_given.bart")
	wantError(t, new(ExtendedModel).UnmarshalBinary(forest), "another kind")
	wantError(t, new(WrapperModel).UnmarshalBinary(forest), "bcf")
	if new(BCFModel).UnmarshalBinary(referenceFile(t, "extended", "mixed.bart")) == nil {
		t.Error("a causal forest is made of another kind of file")
	}
	ones := slices.Repeat([]float64{1}, n)
	_, err = BartMachineBcf(background, x, ones, y, smallExtended(1), nil)
	wantError(t, err, "both values")
	stopped, cancel := context.WithCancel(background)
	cancel()
	if _, err := BartMachineBcf(stopped, x, ones, y, nil, nil); !errors.Is(err, context.Canceled) {
		t.Error(err)
	}
}

func TestCausalForestsAreRs(t *testing.T) {
	_, d := readColumns(t, "wrappers", "data.csv")
	n := len(d["y"])
	x, y, treatment, texts := firstOf(t, d, n), floats(t, d["y"]), floats(t, d["treatment"]), extendedTexts(t)
	if o, b := DefaultBCFModelOptions(), DefaultBCFOptions(); o.NumTrees != 200 || o.NumBurnIn != 500 || o.NumSamples != 1000 || b.NumEffectTrees != 50 || b.EffectAlpha != 0.25 {
		t.Error(o, b)
	}
	scores := floats(t, d["x1"])
	for i := range scores {
		scores[i] = 0.3 + float64(0.4*scores[i]) // float64: no fused multiply-add (arm64), as in R
	}
	for name, given := range map[string][]float64{"bcf": nil, "bcf_given": scores} {
		t.Run(name, func(t *testing.T) {
			r := extendedReference(t, name)
			b := DefaultBCFOptions()
			b.NumEffectTrees, b.Propensity = 5, given
			var model *BCFModel
			var files [2][]byte
			for i := range files {
				o := smallExtended(i + 1)
				var shares []float64
				o.Progress = func(share float64) error { shares = append(shares, share); return nil }
				model = must(BartMachineBcf(background, x, treatment, y, o, b))(t)
				defer model.Close()
				files[i] = must(model.MarshalBinary())(t)
				if !slices.IsSorted(shares) || shares[len(shares)-1] > 1 {
					t.Error(shares)
				}
			}
			if !bytes.Equal(files[0], files[1]) {
				t.Error("the file depends on the number of threads")
			}
			if sum := md5.Sum(files[0]); given == nil && hex.EncodeToString(sum[:]) != texts["bcf.md5"] {
				t.Error("the file differs from R's")
			}
			if given != nil && !bytes.Equal(files[0], referenceFile(t, "extended", name+".bart")) {
				t.Error("the file differs from R's")
			}
			loaded, ok := must(UnmarshalAny(files[0]))(t).(*BCFModel)
			if !ok || !bytes.Equal(must(loaded.MarshalBinary())(t), files[0]) {
				t.Fatal("the model is loaded as another")
			}
			nine, of9 := firstOf(t, d, 9), given
			if given != nil {
				of9 = given[:9]
			}
			for state, m := range map[string]*BCFModel{"fit": model, "loaded": loaded} {
				if m.NumTrees() != 10 || m.NumEffectTrees() != 5 || m.NumSamples() != 100 || m.EstimatedPropensity() != (given == nil) || len(m.TrainingColumns()) != 3 {
					t.Error(m.NumTrees(), m.NumEffectTrees(), m.NumSamples(), m.EstimatedPropensity(), m.TrainingColumns())
				}
				r.sameResults("", must(m.BcfEffects(background, nine, of9, 0.95))(t))
				summary := must(m.SummaryValues())(t)
				r.same("ate_draws_training", summary.Values("ate_draws")...)
				if summary.Values("num_units")[0] != float64(n) || summary.Values("num_treated")[0] != sum(treatment) {
					t.Error(summary.Names())
				}
				sameMasked(t, name+"."+state, must(m.Summary())(t), texts[name+"."+state])
				if text := must(m.NewDataWarning(nine))(t); text != "" {
					t.Error(text)
				}
				m.SetVerbose(true)
				extra := firstOf(t, d, 9).Numbers("extra", make([]float64, 9))
				if out, err := said(t, func() error { _, err := m.BcfEffects(background, extra, of9, 0.95); return err }); out != "" || !strings.Contains(err, "extra") {
					t.Error(out, err)
				}
			}
			fitted := must(model.FitResults())(t)
			r.sameResults("causal.", must(model.SummaryValues())(t))
			r.sameResults("causal.", fitted)
			r.same("propensity", fitted.Values("propensity")...)
			var estimates [4][]float64 // R's estimates, column by column
			for _, e := range must(model.Tidy(0.95))(t) {
				for j, v := range []float64{e.Estimate, e.StdError, e.ConfLow, e.ConfHigh} {
					estimates[j] = append(estimates[j], v)
				}
			}
			r.same("causal.estimates", slices.Concat(estimates[0], estimates[1], estimates[2], estimates[3])...)
			for i, u := range must(model.Augment(treatment))(t) {
				mean := fitted.Values("mu_0")[i]
				if treatment[i] == 1 {
					mean = fitted.Values("mu_1")[i]
				}
				if u.Fitted != mean || u.CATE != fitted.Values("cate_mean")[i] {
					t.Fatal(i, u)
				}
			}
			_, err := loaded.Tidy(0.95)
			wantError(t, err, "fitted in this program")
			_, err = loaded.Augment(treatment)
			wantError(t, err, "training rows")
			r.nothingIsLeft()
			if len(must(loaded.FitResults())(t)) != 0 || must(loaded.SummaryValues())(t).Get("estimates") != nil {
				t.Error("a loaded model has results of the fit")
			}
			if given != nil {
				_, err := model.BcfEffects(background, nine, nil, 0.95)
				wantError(t, err, "propensity scores")
			}
			for _, verbose := range []bool{true, false} {
				var printed string
				if verbose && given == nil {
					printed = checksTexts(t)["bcf"] + "\n"
				}
				if out, err := said(t, func() error {
					o := smallExtended(2)
					o.Verbose = verbose
					_, err := BartMachineBcf(background, x, treatment, y, o, b)
					return err
				}); out != printed || err != "" {
					t.Error(out, err)
				}
			}
			enough := errors.New("enough")
			o := smallExtended(1)
			o.Progress = func(float64) error { return enough }
			if _, err := BartMachineBcf(background, x, treatment, y, o, b); !errors.Is(err, enough) {
				t.Error(err)
			}
			loaded.Close()
			if _, err := loaded.SummaryValues(); !errors.Is(err, ErrClosed) {
				t.Error(err)
			}
		})
	}
}

func TestCausalForestsImputeMissingCovariates(t *testing.T) {
	_, d := readColumns(t, "wrappers", "data.csv")
	treatment, y, x1, g := floats(t, d["treatment"]), floats(t, d["y"]), floats(t, d["x1"]), slices.Clone(d["g"])
	missing := [2]int{}
	for i := range y {
		if i%7 == 0 {
			x1[i] = math.NaN()
			missing[0]++
		}
		if i%9 == 0 {
			g[i] = ""
			missing[1]++
		}
	}
	table := func(rows int) *Table {
		return NewTable().Numbers("x1", x1[:rows]).Numbers("x2", floats(t, d["x2"][:rows])).Factor("g", g[:rows], "")
	}
	b, o := DefaultBCFOptions(), smallExtended(2)
	b.NumEffectTrees, b.Propensity = 5, floats(t, d["x1"]) // given, as the last bits of estimated scores differ between the fit and its rows as new data
	for i := range b.Propensity {
		b.Propensity[i] = 0.3 + 0.4*b.Propensity[i]
	}
	model := must(BartMachineBcf(background, table(len(y)), treatment, y, o, b))(t)
	if text := must(model.Summary())(t); !strings.Contains(text, fmt.Sprintf("missing values imputed: %d of x1, %d of g", missing[0], missing[1])) {
		t.Error(text)
	}
	trained := must(model.FitResults())(t).Values("cate_mean")
	for i, v := range must(model.BcfEffects(background, table(9), b.Propensity[:9], 0.95))(t).Values("cate_mean") {
		if !(math.Abs(v-trained[i]) < 1e-10) {
			t.Error(i, v, trained[i])
		}
	}
	_, err := model.BcfEffects(background, NewTable().Numbers("x1", []float64{0.5}).Numbers("x2", []float64{math.NaN()}).Factor("g", []string{"a"}), b.Propensity[:1], 0.95)
	wantError(t, err, "\"x2\" has missing values here and had none")
	check := DefaultCausalAssumptionsOptions()
	check.KFolds = 2
	must(model.CheckCausalAssumptions(background, table(len(y)), check))(t)
	loaded := must(UnmarshalAny(must(model.MarshalBinary())(t)))(t).(*BCFModel)
	_, err = loaded.BcfEffects(background, table(9), b.Propensity[:9], 0.95)
	wantError(t, err, "no models to impute")
	whole := firstOf(t, d, 9)
	if !slices.Equal(must(loaded.BcfEffects(background, whole, b.Propensity[:9], 0.95))(t).Values("cate_draws"), must(model.BcfEffects(background, whole, b.Propensity[:9], 0.95))(t).Values("cate_draws")) {
		t.Error("the loaded model predicts something else")
	}
	b.Impute = false
	_, err = BartMachineBcf(background, table(len(y)), treatment, y, o, b)
	wantError(t, err, "missing")
}

// The rest of what a verbose fit says, of the options that have a message. A Values response is never integer, so R's line on it does not come.
func TestMessagesOfTheOptionsOfAnExtendedFit(t *testing.T) {
	_, d := readColumns(t, "wrappers", "data.csv")
	y := floats(t, d["y"])
	x := firstOf(t, d, len(y))
	parts := DefaultExtendedOptions()
	parts.RandomIntercepts = "g"
	for _, verbose := range []bool{true, false} {
		out, warnings := said(t, func() error {
			o := smallExtended(2)
			o.NumTrees, o.DispersedStarts, o.Thin, o.NumCuts, o.SigSqEst = 7, true, 2, 20, 2
			o.UseMissingData, o.MissingIndicators, o.Verbose = true, true, verbose
			_, err := BartMachineExtended(background, x, Values(y), o, parts)
			return err
		})
		if warnings != "" || !verbose && out != "" {
			t.Error(out, warnings)
		}
		if verbose {
			sameText(t, "mixed_options", out, strings.Replace(checksTexts(t)["mixed_options"], "Warning: The response y is integer, bartMachine will run regression.\n", "", 1))
		}
	}
}

func TestNamesOfTheExtendedKinds(t *testing.T) {
	for kind, name := range map[Kind]string{KindLinearPart: "linear_part", KindRandomIntercepts: "random_intercepts", KindOrdinal: "ordinal",
		KindHeteroskedastic: "heteroskedastic", KindBCF: "bcf", KindCensored: "censored", KindLogResponse: "log_response",
		KindQuantile: "quantile", KindNonparametricErrors: "nonparametric_errors"} {
		if kind.String() != name {
			t.Errorf("%d is %q, not %q", int(kind), kind, name)
		}
	}
}
