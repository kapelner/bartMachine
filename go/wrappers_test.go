package bartmachine

// The models built on the fits against bindings/reference/wrappers: fitted, the bytes of <kind>.bart; loaded, every number of
// <kind>_predictions.txt, exactly

import (
	"bytes"
	"errors"
	"fmt"
	"math"
	"os"
	"path/filepath"
	"slices"
	"strconv"
	"strings"
	"testing"
)

var wrapperKinds = []string{"causal", "survival", "competing_risks", "recurrent", "hurdle"}

type wrapperData struct {
	columns   map[string][]string
	histories [][]float64
}

func readWrapperData(t *testing.T) *wrapperData {
	t.Helper()
	_, columns := readColumns(t, "wrappers", "data.csv")
	d := &wrapperData{columns: columns, histories: make([][]float64, len(columns["x1"]))}
	_, events := readColumns(t, "wrappers", "event_times.csv")
	for i, subject := range events["subject"] {
		s, err := strconv.Atoi(subject)
		if err != nil {
			t.Fatal(err)
		}
		d.histories[s-1] = append(d.histories[s-1], floats(t, events["time"][i:i+1])[0])
	}
	return d
}

func (d *wrapperData) n() int { return len(d.columns["x1"]) }

func (d *wrapperData) table(t *testing.T, from, to int) *Table {
	return NewTable().Numbers("x1", floats(t, d.columns["x1"][from:to])).Numbers("x2", floats(t, d.columns["x2"][from:to])).
		Factor("g", d.columns["g"][from:to])
}

func codesOf(t *testing.T, texts []string) []int32 {
	out := make([]int32, len(texts))
	for i, s := range texts {
		v, err := strconv.Atoi(s)
		if err != nil {
			t.Fatal(err)
		}
		out[i] = int32(v)
	}
	return out
}

// wrapperOptions reads options.txt: the settings of bart_options, and num_time_points for survival and competing risks.
func wrapperOptions(t *testing.T, threads int) (*Options, int) {
	opts := DefaultOptions()
	opts.NumThreads = threads
	timePoints := 0
	for _, line := range strings.Split(strings.TrimSpace(string(referenceFile(t, "wrappers", "options.txt"))), "\n") {
		key, text, _ := strings.Cut(line, "=")
		value, err := strconv.Atoi(strings.Fields(text)[0])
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
			opts.Sparse = Bool(value != 0)
		case "sample_k":
			opts.SampleK = nil
			if value >= 0 {
				opts.SampleK = Bool(value != 0)
			}
		case "num_time_points":
			timePoints = value
		default:
			t.Fatalf("unknown option %s", key)
		}
	}
	return opts, timePoints
}

func fitWrapperReference(t *testing.T, d *wrapperData, kind string, threads int) *WrapperModel {
	t.Helper()
	opts, timePoints := wrapperOptions(t, threads)
	x := d.table(t, 0, d.n())
	w := DefaultWrapperOptions()
	events := DefaultWrapperOptions()
	events.NumTimePoints = timePoints
	time := floats(t, d.columns["time"])
	var m *WrapperModel
	var err error
	switch kind {
	case "causal":
		m, err = BartMachineCausal(background, x, floats(t, d.columns["treatment"]), floats(t, d.columns["y"]), opts, w)
	case "survival":
		m, err = BartMachineSurvival(background, x, time, codesOf(t, d.columns["event"]), opts, events)
	case "competing_risks":
		m, err = BartMachineCompetingRisks(background, x, time, codesOf(t, d.columns["cause"]), opts, events)
	case "recurrent":
		m, err = BartMachineRecurrent(background, x, d.histories, floats(t, d.columns["end_time"]), opts, w)
	case "hurdle":
		m, err = BartMachineHurdle(background, x, floats(t, d.columns["y_hurdle"]), opts, nil)
	}
	if err != nil {
		t.Fatalf("%s: %v", kind, err)
	}
	return m
}

type line struct {
	name   string
	values []float64
}

// wrapperPredictions computes what <kind>_predictions.txt holds.
func wrapperPredictions(t *testing.T, d *wrapperData, kind string, m *WrapperModel) []line {
	t.Helper()
	first := d.table(t, 0, 10)
	type part struct {
		what string
		r    Results
	}
	var parts []part
	switch kind {
	case "causal":
		parts = append(parts, part{"effects", must(m.PredictCausal(background, first, nil, 0.95))(t)})
	case "survival", "competing_risks":
		parts = append(parts, part{"curves", must(m.PredictSurvival(background, first, math.NaN(), 0.95))(t)})
		parts = append(parts, part{"hazard_ratio", must(m.BartMachineHazardRatio(background, first, d.table(t, 10, 20), 1, 0.95))(t)})
	case "recurrent":
		parts = append(parts, part{"recurrent", must(m.PredictRecurrent(background, first, d.histories[:10], floats(t, d.columns["end_time"][:10]), 0.95))(t)})
	case "hurdle":
		parts = append(parts, part{"hurdle", must(m.PredictHurdle(background, first, 0.95, nil, false))(t)})
	}
	var out []line
	for _, p := range parts {
		for _, a := range p.r {
			out = append(out, line{p.what + "." + a.Name, a.Values})
		}
	}
	return out
}

func expectedWrapperPredictions(t *testing.T, kind string) []line {
	var out []line
	for _, text := range strings.Split(strings.TrimSpace(string(referenceFile(t, "wrappers", kind+"_predictions.txt"))), "\n") {
		fields := strings.Fields(text)
		l := line{name: fields[0], values: []float64{}}
		for _, f := range fields[1:] {
			v, err := strconv.ParseFloat(f, 64) // exact, and reads "inf"
			if err != nil {
				t.Fatal(err)
			}
			if strings.HasSuffix(l.name, ".record_time") {
				v-- // the reference files hold record_time as the C interface gives it, from 1; the package gives it from 0
			}
			l.values = append(l.values, v)
		}
		out = append(out, l)
	}
	return out
}

func sameLines(t *testing.T, kind string, got, want []line) {
	t.Helper()
	if len(got) != len(want) {
		t.Fatalf("%s: %d results, and not %d", kind, len(got), len(want))
	}
	for i := range got {
		if got[i].name != want[i].name || !slices.Equal(got[i].values, want[i].values) {
			t.Errorf("%s %s: %v, and not %s %v", kind, got[i].name, got[i].values, want[i].name, want[i].values)
		}
	}
}

func TestWrapperFitsGiveTheReferenceBytes(t *testing.T) {
	d := readWrapperData(t)
	for _, kind := range wrapperKinds {
		want := referenceFile(t, "wrappers", kind+".bart")
		threads := []int{1}
		if kind != "survival" && kind != "hurdle" {
			threads = append(threads, 4)
		}
		for _, n := range threads {
			m := fitWrapperReference(t, d, kind, n)
			if m.Kind().String() != kind {
				t.Errorf("kind %v, and not %s", m.Kind(), kind)
			}
			if !bytes.Equal(must(m.MarshalBinary())(t), want) {
				t.Errorf("%s with %d threads: the bytes of the saved model differ", kind, n)
			}
			if text := must(m.Summary())(t); text != string(referenceFile(t, "wrappers", "summary_"+kind+"_fit.txt")) {
				t.Errorf("%s: the printed summary is not R's:\n%s", kind, text)
			}
			fitted := must(m.FitResults())(t)
			if (len(fitted) == 0) != (kind == "hurdle") {
				t.Errorf("%s: fit results %v", kind, fitted.Names())
			}
			if a := fitted.Get("record_time"); kind != "causal" && kind != "hurdle" && (a == nil || a.Values[0] != 0) {
				t.Errorf("%s: the first record is not at times[0]: %v", kind, a)
			}
			if n == 4 {
				sameLines(t, kind+" with 4 threads", wrapperPredictions(t, d, kind, m), expectedWrapperPredictions(t, kind))
			}
		}
	}
}

func TestWrapperFilesPredictTheReference(t *testing.T) {
	d := readWrapperData(t)
	roles := map[string][]string{"causal": {"outcome", "propensity"}, "survival": {"event_1"}, "competing_risks": {"event_1", "event_2"},
		"recurrent": {"intensity"}, "hurdle": {"zero", "positive"}}
	for _, kind := range wrapperKinds {
		path := filepath.Join("..", "bindings", "reference", "wrappers", kind+".bart")
		referenceFile(t, "wrappers", kind+".bart")
		if k := must(KindOfFile(path))(t); k.String() != kind {
			t.Errorf("KindOfFile: %v", k)
		}
		any := must(BartMachineLoad(path))(t)
		m, ok := any.(*WrapperModel)
		if !ok {
			t.Fatalf("%s: BartMachineLoad gave %T", kind, any)
		}
		sameLines(t, kind, wrapperPredictions(t, d, kind, m), expectedWrapperPredictions(t, kind))
		if !bytes.Equal(must(m.MarshalBinary())(t), referenceFile(t, "wrappers", kind+".bart")) {
			t.Errorf("%s: saving the loaded model gives other bytes", kind)
		}
		if len(must(m.FitResults())(t)) != 0 {
			t.Errorf("%s: a loaded model has fit results", kind)
		}
		var names []string
		for _, r := range m.Roles() {
			names = append(names, r.Name)
			if r.NumTrees != 10 {
				t.Errorf("%s: %v", kind, r)
			}
		}
		if !slices.Equal(names, roles[kind]) {
			t.Errorf("%s: roles %v", kind, names)
		}
		columns := m.TrainingColumns()
		if len(columns) != 3 || columns[2].Name != "g" || !slices.Equal(columns[2].Levels, []string{"a", "b", "c"}) {
			t.Errorf("%s: columns %v", kind, columns)
		}
		if !slices.Equal(m.FeatureNames(), []string{"x1", "x2", "g_a", "g_b", "g_c"}) || m.NumSamples() != 100 || m.UseMissingData() {
			t.Errorf("%s: features %v", kind, m.FeatureNames())
		}
		summary := must(m.SummaryValues())(t)
		if summary.Get("conf_level") == nil {
			t.Errorf("%s: summary %v", kind, summary.Names())
		}
		if kind == "causal" {
			if e := summary.Get("estimates"); !slices.Equal(e.Dims, []int{3, 4}) || e.Matrix().Cols != 4 {
				t.Errorf("estimates %v", e.Dims)
			}
		}
		if text := must(m.Summary())(t); text != string(referenceFile(t, "wrappers", "summary_"+kind+"_loaded.txt")) {
			t.Errorf("%s: the printed summary of the loaded model is not R's:\n%s", kind, text)
		}
		// using a model after it is closed
		m.Close()
		if _, err := m.Summary(); !errors.Is(err, ErrClosed) {
			t.Errorf("after Close: %v", err)
		}
		if _, err := m.SummaryValues(); !errors.Is(err, ErrClosed) {
			t.Errorf("after Close: %v", err)
		}
		if m.Kind() != 0 || m.Roles() != nil {
			t.Error("a closed model answers")
		}
		m.Close()
	}
}

func TestLoadedVersionsAndBartMachineLoad(t *testing.T) {
	for _, name := range []string{"regression", "classification"} {
		v1 := referenceFile(t, name, "model_v1.bart")
		v2 := referenceFile(t, name, "model.bart")
		old := must(loadAs[*Model](filepath.Join("..", "bindings", "reference", name, "model_v1.bart")))(t)
		checkReference(t, name, old)
		plain := v2
		if name == "classification" { // versions 1 and 2 have no names of the classes; with them the model is saved as model.bart, version 3
			plain = referenceFile(t, name, "model_v2.bart")
			unnamed := must(UnmarshalAny(plain))(t).(*Model)
			checkReference(t, name, unnamed)
			if _, _, known := unnamed.Classes(); known || !bytes.Equal(must(old.MarshalBinary())(t), plain) || !bytes.Equal(must(unnamed.MarshalBinary())(t), plain) {
				t.Error("a model without names is saved with other bytes")
			}
			if err := old.SetClasses("0", "1"); err != nil {
				t.Error(err)
			}
		}
		if !bytes.Equal(must(old.MarshalBinary())(t), v2) || !bytes.Equal(must(old.MarshalBinaryVersion(2))(t), plain) {
			t.Errorf("%s: version 1 does not save as the version of the reference", name)
		}
		path := filepath.Join(t.TempDir(), "v1.bart")
		if err := old.SaveVersion(path, 1); err != nil {
			t.Fatal(err)
		}
		if b, _ := os.ReadFile(path); !bytes.Equal(b, v1) {
			t.Errorf("%s: SaveVersion(1)", name)
		}
		if _, err := old.MarshalBinaryVersion(7); err == nil {
			t.Error("version 7 was written")
		}
		any := must(UnmarshalAny(v1))(t)
		if m, ok := any.(*Model); !ok || m.Kind().String() != name {
			t.Errorf("UnmarshalAny: %T %v", any, any.Kind())
		}
	}
	// BartMachineLoad gives every kind the type of its own; the types refuse the files of the others
	for path, want := range map[string]string{"regression/model.bart": "*bartmachine.Model", "classification/model.bart": "*bartmachine.Model",
		"multiclass/probit.bart": "*bartmachine.MulticlassModel", "wrappers/hurdle.bart": "*bartmachine.WrapperModel", "wrappers/survival.bart": "*bartmachine.WrapperModel"} {
		if m := must(BartMachineLoad(filepath.Join("..", "bindings", "reference", filepath.FromSlash(path))))(t); fmt.Sprintf("%T", m) != want {
			t.Errorf("%s: %T", path, m)
		}
	}
	if err := new(WrapperModel).UnmarshalBinary(referenceFile(t, "regression", "model.bart")); err == nil {
		t.Error("a WrapperModel read a regression model")
	}
	if err := new(Model).UnmarshalBinary(referenceFile(t, "wrappers", "hurdle.bart")); err == nil {
		t.Error("a Model read a hurdle model")
	}
	if _, err := KindOf([]byte("something else")); err == nil {
		t.Error("KindOf of nothing")
	}
}

func TestWrapperRefusals(t *testing.T) {
	d := readWrapperData(t)
	opts, _ := wrapperOptions(t, 1)
	x := d.table(t, 0, d.n())
	first := d.table(t, 0, 10)
	time := floats(t, d.columns["time"])
	yh := floats(t, d.columns["y_hurdle"])
	hurdle := must(loadAs[*WrapperModel](filepath.Join("..", "bindings", "reference", "wrappers", "hurdle.bart")))(t)
	survival := must(loadAs[*WrapperModel](filepath.Join("..", "bindings", "reference", "wrappers", "survival.bart")))(t)
	isInvalid := func(what string, err error) {
		t.Helper()
		var e *Error
		if !errors.As(err, &e) || !e.Invalid {
			t.Errorf("%s: %v", what, err)
		}
	}
	_, err := hurdle.PredictSurvival(background, first, math.NaN(), 0.95)
	isInvalid("event curves of a hurdle model", err)
	_, err = survival.PredictHurdle(background, first, 0.95, nil, false)
	isInvalid("hurdle of a survival model", err)
	_, err = survival.PredictCausal(background, first, nil, 0.95)
	isInvalid("effects of a survival model", err)
	x1 := floats(t, d.columns["x1"])
	x1[3] = math.NaN()
	missing := NewTable().Numbers("x1", x1).Numbers("x2", floats(t, d.columns["x2"])).Factor("g", d.columns["g"])
	_, err = BartMachineHurdle(background, missing, yh, opts, nil)
	isInvalid("a missing value", err)
	w := DefaultWrapperOptions()
	w.ConfLevel = 1.5
	_, err = BartMachineHurdle(background, x, yh, opts, w)
	isInvalid("coverage 1.5", err)
	bad := *opts
	bad.NumTrees = 0
	_, err = BartMachineHurdle(background, x, yh, &bad, nil)
	isInvalid("no trees", err)
	_, err = BartMachineSurvival(background, x, time, codesOf(t, d.columns["cause"]), opts, nil)
	isInvalid("survival with two causes", err)
	_, err = BartMachineCompetingRisks(background, x, time, codesOf(t, d.columns["event"]), opts, nil)
	isInvalid("competing risks with one cause", err)
	_, err = BartMachineHurdle(background, x, yh[:10], opts, nil)
	isInvalid("a short response", err)
	_, err = BartMachineCausal(background, x, floats(t, d.columns["y"]), floats(t, d.columns["y"]), opts, nil)
	isInvalid("a treatment that is not 0/1", err)
	w = DefaultWrapperOptions()
	w.AddedWeights = []float64{1}
	_, err = BartMachineHurdle(background, x, yh, opts, w)
	isInvalid("added weights without CovPriorVec", err)
	_, err = hurdle.PredictHurdle(background, NewTable().Numbers("x1", []float64{0.5}), 0.95, nil, false)
	isInvalid("the wrong columns", err)
	_, err = survival.BartMachineHazardRatio(background, first, first, 2, 0.95)
	isInvalid("an event that is not in the model", err)
	// stopping a fit
	stopping := *opts
	stop := errors.New("stop")
	stopping.Progress = func(float64) error { return stop }
	if _, err := BartMachineHurdle(background, x, yh, &stopping, nil); !errors.Is(err, stop) {
		t.Errorf("stopped: %v", err)
	}
}

func TestWrapperOptionsReachTheEngine(t *testing.T) {
	d := readWrapperData(t)
	opts, _ := wrapperOptions(t, 1)
	x := d.table(t, 0, d.n())
	yh := floats(t, d.columns["y_hurdle"])
	usual := must(BartMachineHurdle(background, x, yh, opts, nil))(t)
	w := DefaultWrapperOptions()
	w.LogTransform = false
	raw := must(BartMachineHurdle(background, x, yh, opts, w))(t)
	if bytes.Equal(must(usual.MarshalBinary())(t), must(raw.MarshalBinary())(t)) {
		t.Error("LogTransform changes nothing")
	}
	weighted := *opts
	weighted.CovPriorVec = []float64{1, 1, 2}
	weighted.InteractionConstraints = [][]string{{"x1", "time"}, {"x2", "g"}}
	w = DefaultWrapperOptions()
	w.AddedWeights, w.NumTimePoints = []float64{3}, 5
	survival := must(BartMachineSurvival(background, x, floats(t, d.columns["time"]), codesOf(t, d.columns["event"]), &weighted, w))(t)
	if n := len(must(survival.SummaryValues())(t).Values("times")); n != 5 {
		t.Errorf("%d times", n)
	}
	w = DefaultWrapperOptions()
	w.Propensity, w.OverlapRule, w.ExcludeFlagged = PropensityNone, OverlapChisq, true
	causal := must(BartMachineCausal(background, x, floats(t, d.columns["treatment"]), floats(t, d.columns["y"]), opts, w))(t)
	if len(causal.Roles()) != 1 {
		t.Errorf("roles %v", causal.Roles())
	}
	calls := 0
	counting := *opts
	counting.Progress = func(float64) error { calls++; return nil }
	must(BartMachineHurdle(background, x, yh, &counting, nil))(t)
	if calls == 0 {
		t.Error("no progress")
	}
	draws := must(usual.PredictHurdle(background, d.table(t, 0, 5), 0.9, Seed(3), true))(t)
	if !slices.Equal(draws.Get("predictive_draws").Dims, []int{5, 100}) {
		t.Errorf("draws %v", draws.Get("predictive_draws").Dims)
	}
}

func TestSparsePriorForTheCovariatesOnly(t *testing.T) {
	d := readWrapperData(t)
	fit := func(threads int, change func(*Options, *WrapperOptions)) (*WrapperModel, error) {
		opts, _ := wrapperOptions(t, threads)
		w := DefaultWrapperOptions()
		if w.SparseCovariatesOnly {
			t.Error("SparseCovariatesOnly is set by default")
		}
		w.SparseCovariatesOnly = true
		change(opts, w)
		return BartMachineCausal(background, d.table(t, 0, d.n()), floats(t, d.columns["treatment"]), floats(t, d.columns["y"]), opts, w)
	}
	want := referenceFile(t, "wrappers", "causal_sparse_x.bart")
	predicted := expectedWrapperPredictions(t, "causal_sparse_x")
	for _, threads := range []int{1, 4} {
		m := must(fit(threads, func(*Options, *WrapperOptions) {}))(t)
		if !bytes.Equal(must(m.MarshalBinary())(t), want) {
			t.Errorf("%d threads: the bytes of the saved model differ", threads)
		}
		sameLines(t, "causal_sparse_x", wrapperPredictions(t, d, "causal", m), predicted)
	}
	unset := must(fit(1, func(o *Options, _ *WrapperOptions) { o.Sparse = nil }))(t) // Sparse need not be given
	if !bytes.Equal(must(unset.MarshalBinary())(t), want) {
		t.Error("without Sparse: the bytes of the saved model differ")
	}
	if _, err := fit(1, func(o *Options, _ *WrapperOptions) { o.Sparse = Bool(false) }); err == nil || !strings.Contains(err.Error(), "cannot be combined with sparse = FALSE") {
		t.Errorf("Sparse false: %v", err)
	}
	_, err := fit(1, func(o *Options, w *WrapperOptions) {
		o.CovPriorVec, w.AddedWeights = []float64{1, 1, 1}, []float64{1, 1}
	})
	if err == nil || !strings.Contains(err.Error(), "of the covariates only") {
		t.Errorf("AddedWeights: %v", err)
	}
}

func TestSparseIsOffByDefaultForCausalEffectsOnly(t *testing.T) {
	d := readWrapperData(t)
	if DefaultOptions().Sparse != nil {
		t.Error("Sparse is set by default")
	}
	fit := func(kind string, sparse *bool) []byte {
		opts, _ := wrapperOptions(t, 1)
		opts.Sparse = sparse
		x := d.table(t, 0, d.n())
		if kind == "causal" {
			m := must(BartMachineCausal(background, x, floats(t, d.columns["treatment"]), floats(t, d.columns["y"]), opts, nil))(t)
			return must(m.MarshalBinary())(t)
		}
		return must(must(BartMachineHurdle(background, x, floats(t, d.columns["y_hurdle"]), opts, nil))(t).MarshalBinary())(t)
	}
	for kind, byDefault := range map[string]bool{"causal": false, "hurdle": true} {
		unset := fit(kind, nil)
		if !slices.Equal(fit(kind, Bool(true)), referenceFile(t, "wrappers", kind+".bart")) {
			t.Errorf("%s: Bool(true) does not give the reference", kind)
		}
		if !slices.Equal(unset, fit(kind, Bool(byDefault))) || slices.Equal(unset, fit(kind, Bool(!byDefault))) {
			t.Errorf("%s: the default of Sparse is not %v", kind, byDefault)
		}
	}
}

func TestACovariateWithTheNameOfAnAddedColumn(t *testing.T) {
	d := readWrapperData(t)
	x1, x2, n := floats(t, d.columns["x1"]), floats(t, d.columns["x2"]), d.n()
	y, treatment, time, end := floats(t, d.columns["y"]), floats(t, d.columns["treatment"]), floats(t, d.columns["time"]), floats(t, d.columns["end_time"])
	event := codesOf(t, d.columns["event"])
	type fitted interface {
		AnyModel
		FitWarning() (string, error)
	}
	opts := func(constraints [][]string) *Options {
		o, _ := wrapperOptions(t, 1)
		o.NumBurnIn, o.NumSamples, o.InteractionConstraints = 20, 20, constraints
		return o
	}
	x := func(name string, rows int) *Table {
		return NewTable().Numbers(name, x1[:rows]).Numbers("x2", x2[:rows])
	}
	// of the kind that adds a column of the name
	fit := func(of, name string, constraints ...[]string) (fitted, error) {
		switch of {
		case "time":
			return BartMachineSurvival(background, x(name, n), time, event, opts(constraints), nil)
		case "num_previous":
			return BartMachineRecurrent(background, x(name, n), d.histories, end, opts(constraints), nil)
		case "treatment":
			build, err := BartMachineCausalNoWait(x(name, n), treatment, y, opts(constraints), nil)
			if err != nil {
				return nil, err
			}
			return build.BartMachineWait(background)
		}
		return BartMachineBcf(background, x(name, n), treatment, y, opts(constraints), nil)
	}
	predicted := func(m AnyModel, name string) string {
		var r Results
		switch m := m.(type) {
		case *BCFModel:
			r = must(m.BcfEffects(background, x(name, 9), nil, 0.95))(t)
		case *WrapperModel:
			switch m.Kind() {
			case KindSurvival:
				r = must(m.PredictSurvival(background, x(name, 9), math.NaN(), 0.95))(t)
			case KindRecurrent:
				r = must(m.PredictRecurrent(background, x(name, 9), d.histories[:9], end[:9], 0.95))(t)
			default:
				r = must(m.PredictCausal(background, x(name, 9), nil, 0.95))(t)
			}
		}
		return fmt.Sprint(r)
	}
	for _, name := range []string{"time", "num_previous", "treatment", "propensity"} {
		var m, plain fitted
		out, warned := said(t, func() (err error) { m, err = fit(name, name); return err })
		if text := fmt.Sprintf("%q is called %q", name, "x_"+name); out != "" || strings.Count(warned, text) != 1 || warned != must(m.FitWarning())(t)+"\n" {
			t.Error(name, out, warned)
		}
		out, warned = said(t, func() (err error) { plain, err = fit(name, "x1"); return err })
		if out != "" || warned != "" {
			t.Error(name, out, warned)
		}
		if predicted(m, name) != predicted(plain, "x1") {
			t.Error(name, "changes more than the name")
		}
		_, warned = said(t, func() error {
			loaded, err := UnmarshalAny(must(m.MarshalBinary())(t))
			if err == nil && predicted(loaded, name) != predicted(m, name) {
				t.Error(name, "of the loaded model")
			}
			return err
		})
		if warned != "" {
			t.Error(name, warned)
		}
	}
	// in a constraint the name is the covariate, and the number 2, after the covariates 0 and 1, the column that the model adds
	named, plain := must(fit("time", "time", []string{"time", "2"}, []string{"x2"}))(t), must(fit("time", "x1", []string{"x1", "time"}, []string{"x2"}))(t)
	if predicted(named, "time") != predicted(plain, "x1") {
		t.Error("the constraint is another")
	}
}
