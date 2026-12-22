package bartmachine

// Multiclass classification against bindings/reference/multiclass: fitted, the bytes of <method>.bart and the fit results of
// <method>_predictions.txt; loaded, the probabilities, their draws and intervals, exactly

import (
	"bytes"
	"errors"
	"math"
	"path/filepath"
	"regexp"
	"slices"
	"strconv"
	"strings"
	"testing"
)

var multiclassMethods = []string{"sequential", "probit_independent", "probit"}

func multiclassTable(t *testing.T, d map[string][]string, to int) *Table {
	return NewTable().Numbers("x1", floats(t, d["x1"][:to])).Numbers("x2", floats(t, d["x2"][:to])).Factor("g", d["g"][:to])
}

// multiclassOptions reads options.txt: the settings, and the class order and reference class of the methods.
func multiclassOptions(t *testing.T, threads int, method string) (*Options, *MulticlassOptions) {
	opts := DefaultOptions()
	opts.NumThreads = threads
	m := DefaultMulticlassOptions()
	for _, line := range strings.Split(strings.TrimSpace(string(referenceFile(t, "multiclass", "options.txt"))), "\n") {
		if key, text, ok := strings.Cut(line, "="); ok {
			value, err := strconv.Atoi(text)
			if err != nil {
				t.Fatal(err)
			}
			switch key {
			case "num_trees":
				opts.NumTrees = value
			case "num_burn_in":
				opts.NumBurnIn = value
			case "num_samples":
				opts.NumSamples = value
			case "num_chains":
				opts.NumChains = value
			case "seed":
				opts.Seed = Seed(int32(value))
			case "sparse":
				opts.Sparse = value != 0
			case "sample_k":
				opts.SampleK = nil
				if value >= 0 {
					opts.SampleK = Bool(value != 0)
				}
			default:
				t.Fatalf("unknown option %s", key)
			}
		} else if rest, ok := strings.CutPrefix(line, "sequential: class_order "); ok && method == "sequential" {
			m.Method, m.ClassOrder = Sequential, strings.Split(rest, ", ")
		} else if rest, ok := strings.CutPrefix(line, "probit: reference_class "); ok && method == "probit" {
			m.Method, m.ReferenceClass = Probit, rest
		}
	}
	return opts, m
}

func expectedMulticlass(t *testing.T, method string) map[string][]float64 {
	out := map[string][]float64{}
	for _, line := range strings.Split(strings.TrimSpace(string(referenceFile(t, "multiclass", method+"_predictions.txt"))), "\n") {
		fields := strings.Fields(line)
		out[fields[0]] = floats(t, fields[1:])
	}
	return out
}

func TestMulticlassFitsGiveTheReference(t *testing.T) {
	buildTime := regexp.MustCompile(`built in [0-9.]+ (secs|mins)`)
	mask := func(text string) string { return buildTime.ReplaceAllString(text, "built in TIME") }
	_, d := readColumns(t, "multiclass", "data.csv")
	x := multiclassTable(t, d, len(d["x1"]))
	for _, method := range multiclassMethods {
		want := expectedMulticlass(t, method)
		for _, threads := range []int{1, 4} {
			opts, m := multiclassOptions(t, threads, method)
			model := must(FitMulticlass(background, x, d["y"], opts, m))(t)
			if !bytes.Equal(must(model.MarshalBinary())(t), referenceFile(t, "multiclass", method+".bart")) {
				t.Errorf("%s with %d threads: the bytes of the saved model differ", method, threads)
			}
			if text := must(model.Summary())(t); mask(text) != mask(string(referenceFile(t, "multiclass", "summary_"+method+"_fit.txt"))) {
				t.Errorf("%s: the summary is not R's:\n%s", method, text)
			}
			fit := must(model.FitResults())(t)
			for _, key := range []string{"p_hat_train", "counts", "misclassified", "brier", "log_loss"} {
				if !slices.Equal(fit.Values(key), want["fit."+key]) {
					t.Errorf("%s fit.%s differs", method, key)
				}
			}
			errs := must(model.Errors(d["y"], fit.Get("p_hat_train").Matrix()))(t)
			if !slices.Equal(errs.Values("brier"), want["fit.brier"]) {
				t.Errorf("%s: Errors", method)
			}
		}
	}
	opts, _ := multiclassOptions(t, 1, "probit_independent")
	any := must(FitClasses(background, x, d["y"], opts))(t)
	if m, ok := any.(*MulticlassModel); !ok || m.Method() != ProbitIndependent ||
		!bytes.Equal(must(m.MarshalBinary())(t), referenceFile(t, "multiclass", "probit_independent.bart")) {
		t.Errorf("FitClasses of three classes: %T", any)
	}
}

func TestMulticlassFilesPredictTheReference(t *testing.T) {
	_, d := readColumns(t, "multiclass", "data.csv")
	first := multiclassTable(t, d, 10)
	for _, method := range multiclassMethods {
		path := filepath.Join("..", "bindings", "reference", "multiclass", method+".bart")
		referenceFile(t, "multiclass", method+".bart")
		if k := must(KindOfFile(path))(t); k.String() != "multiclass_"+method {
			t.Errorf("kind %v", k)
		}
		model, ok := must(LoadAny(path))(t).(*MulticlassModel)
		if !ok {
			t.Fatalf("%s: not a *MulticlassModel", method)
		}
		want := expectedMulticlass(t, method)
		if p := must(model.Probabilities(background, first))(t); !slices.Equal(p.Data, want["probabilities.mean"]) || p.Rows != 10 || p.Cols != 3 {
			t.Errorf("%s: probabilities", method)
		}
		draws := must(model.ProbabilityDraws(background, first))(t)
		if !slices.Equal(draws.Values, want["probabilities.draws"]) || !slices.Equal(draws.Dims, []int{10, 100, 3}) {
			t.Errorf("%s: draws", method)
		}
		if ci := must(model.CredibleIntervals(background, first, 0.95))(t); !slices.Equal(ci.Values, want["credible_intervals"]) {
			t.Errorf("%s: intervals", method)
		}
		if !slices.Equal(model.ClassLabels(), []string{"hi", "lo", "mid"}) || model.NumSamples() != 100 || model.NumTrees() != 10 ||
			!slices.Equal(model.FeatureNames(), []string{"x1", "x2", "g_a", "g_b", "g_c"}) || model.TrainingColumns()[2].Name != "g" {
			t.Errorf("%s: what is in it", method)
		}
		if len(must(model.FitResults())(t)) != 0 || len(must(model.PredictClasses(background, first))(t)) != 10 {
			t.Errorf("%s: fit results or classes", method)
		}
		if !bytes.Equal(must(model.MarshalBinary())(t), referenceFile(t, "multiclass", method+".bart")) {
			t.Errorf("%s: saving the loaded model", method)
		}
		switch method {
		case "sequential":
			if !slices.Equal(model.ClassOrder(), []string{"lo", "mid", "hi"}) {
				t.Errorf("order %v", model.ClassOrder())
			}
		case "probit":
			if model.ReferenceClass() != "lo" || !slices.Equal(must(model.Covariances())(t).Dims, []int{2, 2, 100}) {
				t.Errorf("reference %q", model.ReferenceClass())
			}
		default:
			if model.ReferenceClass() != "" {
				t.Error("a reference class")
			}
		}
		if text := must(model.Summary())(t); text != string(referenceFile(t, "multiclass", "summary_"+method+"_loaded.txt")) {
			t.Errorf("%s: the summary of the loaded model is not R's:\n%s", method, text)
		}
		model.Close()
		if _, err := model.Summary(); !errors.Is(err, ErrClosed) {
			t.Errorf("after Close: %v", err)
		}
		if _, err := model.Probabilities(background, first); !errors.Is(err, ErrClosed) || model.Kind() != 0 {
			t.Errorf("after Close: %v", err)
		}
	}
}

func TestMulticlassRefusals(t *testing.T) {
	_, d := readColumns(t, "multiclass", "data.csv")
	x := multiclassTable(t, d, len(d["x1"]))
	opts, _ := multiclassOptions(t, 1, "")
	isInvalid := func(what string, err error) {
		t.Helper()
		var e *Error
		if !errors.As(err, &e) || !e.Invalid {
			t.Errorf("%s: %v", what, err)
		}
	}
	_, err := FitMulticlass(background, x, d["y"][:10], opts, nil)
	isInvalid("a short response", err)
	_, err = FitMulticlass(background, x, d["y"], opts, &MulticlassOptions{Method: Probit, ReferenceClass: "nope", GammaVariance: 0.25, PhiDF: math.NaN(), PhiScale: math.NaN(), NumMC: 500})
	isInvalid("an unknown class", err)
	bad := *opts
	bad.NumTrees = 0
	_, err = FitMulticlass(background, x, d["y"], &bad, nil)
	isInvalid("no trees", err)
	x1 := floats(t, d["x1"])
	x1[0] = math.NaN()
	_, err = FitMulticlass(background, NewTable().Numbers("x1", x1).Numbers("x2", floats(t, d["x2"])).Factor("g", d["g"]), d["y"], opts, nil)
	isInvalid("a missing value", err)
	two := make([]string, len(d["y"]))
	for i, y := range d["y"] {
		two[i] = map[bool]string{true: "hi", false: "other"}[y == "hi"]
	}
	if m, err := FitClasses(background, x, two, opts); err != nil || m.Kind() != KindClassification {
		t.Errorf("two classes: %v", err)
	}
	loaded := must(LoadMulticlass(filepath.Join("..", "bindings", "reference", "multiclass", "sequential.bart")))(t)
	_, err = loaded.Covariances()
	isInvalid("covariances of a sequential model", err)
	_, err = loaded.Probabilities(background, NewTable().Numbers("x1", []float64{0.5}))
	isInvalid("the wrong columns", err)
	if _, err := LoadMulticlass(filepath.Join("..", "bindings", "reference", "regression", "model.bart")); err == nil {
		t.Error("LoadMulticlass read a regression model")
	}
	stop := errors.New("stop")
	stopping := *opts
	stopping.Progress = func(float64) error { return stop }
	if _, err := FitMulticlass(background, x, d["y"], &stopping, nil); !errors.Is(err, stop) {
		t.Errorf("stopped: %v", err)
	}
}
