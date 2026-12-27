package bartmachine

// Models with nonparametric errors against bindings/reference/dpm (what R gives: make_dpm_reference.R): the same files, numbers with ==, texts line for line with the
// build time masked

import (
	"bytes"
	"context"
	"math"
	"path/filepath"
	"slices"
	"strings"
	"testing"
)

// dpmRows are the first rows; x2 is missing in every seventh row, if asked for.
func dpmRows(t *testing.T, d map[string][]string, rows int, missing bool) *Table {
	x2 := slices.Clone(floats(t, d["x2"])[:rows])
	for i := range x2 {
		if missing && i%7 == 2 {
			x2[i] = math.NaN()
		}
	}
	return NewTable().Numbers("x1", floats(t, d["x1"])[:rows]).Numbers("x2", x2).Factor("g", d["g"][:rows])
}

func TestModelsWithNonparametricErrorsAreRs(t *testing.T) {
	background := context.Background()
	_, d := readColumns(t, "wrappers", "data.csv")
	y := floats(t, d["y"])
	backwards := slices.Clone(y)
	slices.Reverse(backwards)
	texts := map[string]string{}
	for _, part := range strings.Split("\n"+string(referenceFile(t, "dpm", "messages.txt")), "\n== ")[1:] {
		name, text, _ := strings.Cut(part, "\n")
		texts[name] = strings.TrimRight(text, "\n")
	}
	for name, change := range map[string]func(o *Options, e *ExtendedOptions){
		"plain": func(*Options, *ExtendedOptions) {},
		"linear": func(o *Options, e *ExtendedOptions) {
			e.LinearCovariates = []string{"x2"}
			o.ErrorPrior.Nu, o.ErrorPrior.Q, o.ErrorPrior.MeanScale, o.ErrorPrior.Concentration = 5, 0.9, 5, 0.7
		},
		"missing": func(o *Options, _ *ExtendedOptions) {
			o.UseMissingData, o.ErrorPrior.MaxClusters, o.ErrorPrior.Power = true, 20, 0
		},
		"mean": func(o *Options, _ *ExtendedOptions) { o.SSqY = Variance },
	} {
		t.Run(name, func(t *testing.T) {
			names, values := referenceLines(t, "dpm", name+".txt")
			r := &studyReference{t: t, names: names, values: values, compared: map[string]bool{}}
			file := referenceFile(t, "dpm", name+".bart")
			all, rows := dpmRows(t, d, len(y), name == "missing"), dpmRows(t, d, 9, name == "missing")
			fit := func(threads int) *ExtendedModel {
				o, e := smallExtended(threads), DefaultExtendedOptions()
				o.NonparametricErrors = true
				change(o, e)
				m, err := BartMachineExtended(background, all, Values(y), o, e)
				if err != nil {
					t.Fatal(err)
				}
				return m
			}
			loadedAs, err := BartMachineLoad(filepath.Join("..", "bindings", "reference", "dpm", name+".bart"))
			if err != nil {
				t.Fatal(err)
			}
			loaded, ok := loadedAs.(*ExtendedModel)
			if !ok {
				t.Fatalf("a %T", loadedAs)
			}
			fitted := fit(2)
			for state, m := range map[string]*ExtendedModel{"one": fit(1), "fit": fitted, "loaded": loaded} {
				if data, err := m.MarshalBinary(); err != nil || !bytes.Equal(data, file) {
					t.Errorf("%s: another file than R's (%v)", state, err)
				}
				if state == "one" {
					continue
				}
				if m.Kind() != KindNonparametricErrors || !m.HasNonparametricErrors() || m.IsHeteroskedastic() {
					t.Error(m.Kind())
				}
				got := must(m.Predict(background, rows, 0.95, true))(t)
				for _, what := range []string{"mean", "lower", "upper", "draws", "prediction_lower", "prediction_upper"} {
					r.same(what, got.Values(what)...)
				}
				got = must(m.Predict(background, rows, 0.8, false))(t)
				r.same("prediction_80_lower", got.Values("prediction_lower")...)
				r.same("prediction_80_upper", got.Values("prediction_upper")...)
				density := must(m.GetErrorDensity(background, nil, 0.95))(t)
				if draws := density.Values("density_posterior_samples"); len(density) != 6 || len(draws) != 201*100 {
					t.Error(len(density), len(draws))
				}
				for _, what := range []string{"grid", "density", "intervals", "num_clusters", "concentration"} {
					r.same("density."+what, density.Values(what)...)
				}
				density = must(m.GetErrorDensity(background, []float64{-1, -0.5, 0, 0.5, 1}, 0.8))(t)
				for _, what := range []string{"density", "intervals", "density_posterior_samples"} {
					r.same("density_at."+what, density.Values(what)...)
				}
				if name == "linear" {
					r.same("beta", must(m.GetLinearPart())(t).Values("beta")...)
				}
				r.same("sigsqs", must(must(m.Trees())(t).GetSigsqs())(t)...)
				sameMasked(t, name+"."+state, must(m.Summary())(t), texts[name+"."+state])
				held := HeldOutData{NewData: all, NewY: backwards}
				errors := must(m.SummaryValues(held))(t).Values
				for _, what := range r.of("errors") {
					r.same("errors."+what, errors.Values(what)...)
				}
				if name == "plain" && state == "fit" {
					sameMasked(t, "plain.held_out", must(m.Summary(held))(t), texts["plain.held_out"])
				}
			}
			values2 := must(fitted.SummaryValues())(t).Values
			for _, what := range []string{"sigsq_mean", "num_clusters_mean", "rmse", "rhat"} {
				r.same("summary."+what, values2.Values(what)...)
			}
			if p := values2.Values("zero_mean_p_val")[0]; math.Abs(p-r.values["summary.zero_mean_p_val"][0]) > 1e-9 { // R's own t-test
				t.Error("zero_mean_p_val", p)
			}
			if slices.Contains(values2.Names(), "normality_p_val") {
				t.Error("the errors are tested for normality")
			}
			sameMasked(t, name+".convergence", must(fitted.BartMachineConvergenceDiagnostics(background, all, nil))(t).Text, texts[name+".convergence"])
			if _, err := fitted.CheckAssumptionErrorNormality(nil); err == nil || !strings.Contains(err.Error(), "does not assume normal errors") {
				t.Error(err)
			}
		})
	}
}

func TestWhatNonparametricErrorsRefuse(t *testing.T) {
	background := context.Background()
	_, d := readColumns(t, "wrappers", "data.csv")
	x, y := dpmRows(t, d, len(d["y"]), false), Values(floats(t, d["y"]))
	for words, change := range map[string]func(o *Options, e *ExtendedOptions){
		"heteroskedastic":    func(_ *Options, e *ExtendedOptions) { e.Heteroskedastic = true },
		"random_intercepts":  func(_ *Options, e *ExtendedOptions) { e.RandomIntercepts = "g" },
		"censored":           func(_ *Options, e *ExtendedOptions) { e.YUpper = floats(t, d["y"]) },
		"response_transform": func(o *Options, _ *ExtendedOptions) { o.ResponseTransform = LogTransform },
		"num_warm_start":     func(o *Options, _ *ExtendedOptions) { o.NumWarmStart = 2 },
		"above 2":            func(o *Options, _ *ExtendedOptions) { o.ErrorPrior.Nu = 2 },
		"max_clusters":       func(o *Options, _ *ExtendedOptions) { o.ErrorPrior.MaxClusters = 2.5 },
		"q must be":          func(o *Options, _ *ExtendedOptions) { o.ErrorPrior = ErrorPrior{Nu: 3} },
		"only used with": func(o *Options, e *ExtendedOptions) {
			o.NonparametricErrors, o.ErrorPrior.Nu, e.LinearCovariates = false, 5, []string{"x2"}
		},
	} {
		o, e := smallExtended(2), DefaultExtendedOptions()
		o.NonparametricErrors = true
		change(o, e)
		if _, err := BartMachineExtended(background, x, y, o, e); err == nil || !strings.Contains(err.Error(), words) {
			t.Errorf("%s: %v", words, err)
		}
	}
	o := smallExtended(2)
	o.NonparametricErrors = true
	if _, err := BartMachine(background, x, y, o); err == nil || !strings.Contains(err.Error(), "nonparametric_errors") {
		t.Error(err)
	}
	var other, model ExtendedModel
	if err := other.UnmarshalBinary(referenceFile(t, "extended", "heteroskedastic.bart")); err != nil {
		t.Fatal(err)
	}
	if _, err := other.GetErrorDensity(background, nil, 0.95); other.HasNonparametricErrors() || err == nil || !strings.Contains(err.Error(), "not built with nonparametric_errors") {
		t.Error(err)
	}
	if err := model.UnmarshalBinary(referenceFile(t, "dpm", "plain.bart")); err != nil {
		t.Fatal(err)
	}
	if _, err := model.GetErrorDensity(background, []float64{}, 0.95); err == nil || !strings.Contains(err.Error(), "grid") {
		t.Error(err)
	}
	if _, err := model.GetErrorDensity(background, nil, 1); err == nil || !strings.Contains(err.Error(), "conf_level") {
		t.Error(err)
	}
}
