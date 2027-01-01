package bartmachine

// Every function at least once, and what must be an error

import (
	"bytes"
	"context"
	"encoding"
	"encoding/binary"
	"errors"
	"fmt"
	"io/fs"
	"math"
	"math/rand/v2"
	"path/filepath"
	"runtime"
	"slices"
	"strings"
	"sync"
	"testing"
	"time"
)

const n = 120

var (
	_ encoding.BinaryMarshaler   = (*Model)(nil)
	_ encoding.BinaryUnmarshaler = (*Model)(nil)
)

type testData struct {
	x1, x2, y     []float64
	group, labels []string
}

func newData() *testData {
	r := rand.New(rand.NewPCG(1, 2))
	d := new(testData)
	for i := range n {
		d.x1, d.x2 = append(d.x1, r.Float64()), append(d.x2, r.Float64())
		d.group = append(d.group, []string{"a", "b", "c"}[r.IntN(3)])
		y := 5*d.x1[i] + 0.2*(r.Float64()-0.5)
		if d.group[i] == "b" {
			y += 3
		}
		d.y = append(d.y, y)
		label := "low"
		if y > 4 {
			label = "high"
		}
		d.labels = append(d.labels, label)
	}
	return d
}

func (d *testData) table() *Table {
	return NewTable().Numbers("x1", d.x1).Numbers("x2", d.x2).Factor("group", d.group)
}

func small(changes ...func(o *Options)) *Options {
	o := DefaultOptions()
	o.NumTrees, o.NumBurnIn, o.NumSamples, o.NumChains, o.Seed, o.NumThreads = 10, 50, 60, 2, Seed(3), 1
	for _, change := range changes {
		change(o)
	}
	return o
}

// loadAs loads a model file as the type of its kind.
func loadAs[M AnyModel](path string) (m M, err error) {
	loaded, err := BartMachineLoad(path)
	if err != nil {
		return m, err
	}
	m, ok := loaded.(M)
	if !ok {
		return m, fmt.Errorf("%s holds a %T", path, loaded)
	}
	return m, nil
}

func wantError(t *testing.T, err error, part string) {
	t.Helper()
	var e *Error
	if !errors.As(err, &e) || !e.Invalid || !strings.Contains(err.Error(), part) {
		t.Errorf("the error is %v, and should have %q", err, part)
	}
}

func sum[T int32 | float64](x []T) (s float64) {
	for _, v := range x {
		s += float64(v)
	}
	return s
}

func TestDefaults(t *testing.T) {
	o := DefaultOptions()
	if o.NumTrees != 50 || !math.IsNaN(o.K) || !math.IsNaN(o.Quantile) || o.Alpha != 0.95 || o.Seed != nil || !math.IsNaN(o.SigSqEst) || o.NumThreads != runtime.GOMAXPROCS(0) {
		t.Errorf("%+v", o)
	}
	if strings.Count(EngineVersion(), ".") < 2 {
		t.Error(EngineVersion())
	}
}

func TestModel(t *testing.T) {
	d := newData()
	x := d.table()
	m := must(BartMachine(background, x, Values(d.y), small()))(t)
	if m.NumTrees() != 10 || m.NumSamples() != 60 || m.NumFeatures() != 5 || m.IsClassification() {
		t.Error("the model has other sizes")
	}
	if !slices.Equal(m.FeatureNames(), []string{"x1", "x2", "group_a", "group_b", "group_c"}) {
		t.Error(m.FeatureNames())
	}
	mean := must(m.Predict(background, x))(t)
	sse := 0.0
	for i := range mean {
		sse += (mean[i] - d.y[i]) * (mean[i] - d.y[i])
	}
	if rmse := math.Sqrt(sse / n); rmse > 0.5 {
		t.Error(rmse)
	}
	draws := must(m.BartMachineGetPosterior(background, x))(t)
	if rows, cols := draws.Dims(); rows != n || cols != 60 || math.Abs(sum(draws.Row(7))/60-mean[7]) > 1e-9 || draws.At(7, 3) != draws.Col(3)[7] {
		t.Error("the draws do not fit the mean")
	}
	for i, c := range must(m.CalcCredibleIntervals(background, x, 0.9))(t) {
		if c.Lower > mean[i] || mean[i] > c.Upper {
			t.Error(i, c, mean[i])
		}
	}
	simulated := must(m.CalcPredictionIntervals(background, x, 0.9, 5000))(t)
	for i, e := range must(m.CalcPredictionIntervals(background, x, 0.9, 0))(t) {
		if e == simulated[i] || math.Abs(e.Lower-simulated[i].Lower) > 0.3 || math.Abs(e.Upper-simulated[i].Upper) > 0.3 {
			t.Error(i, e, simulated[i])
		}
	}
	_, err := m.CalcPredictionIntervals(background, x, 0.9, -1)
	wantError(t, err, "negative")
	_, err = m.CalcCredibleIntervals(background, x, 1.5)
	wantError(t, err, "conf_level")

	shares := must(m.GetVarPropsOverChain(CountSplits))(t)
	if math.Abs(sum(shares)-1) > 1e-12 || shares[0] < shares[1] {
		t.Error(shares)
	}
	pairs := must(m.InteractionCounts())(t)
	if pairs.Rows != 5 || pairs.At(1, 0) != 0 || sum(pairs.Data) == 0 {
		t.Error(pairs)
	}
	if c := must(m.Convergence())(t); c.RHat < 0.9 || c.ESSBulk <= 0 || c.ESSTail <= 0 {
		t.Error(c)
	}
	pd := must(m.PdPlot(background, x, "x1", []float64{0.1, 0.9}, 0.9, false))(t).Averages
	if change := (sum(pd.Row(1)) - sum(pd.Row(0))) / 60; change < 3 || change > 5 {
		t.Error(change)
	}
	_, err = m.PdPlot(background, x, "x3", []float64{0.1}, 0.95, true)
	wantError(t, err, "x3")
	_, err = m.PdPlot(background, x, "x1", nil, 0.95, true)
	wantError(t, err, "values")
}

func TestEveryOptionReachesTheEngine(t *testing.T) {
	d := newData()
	fit := func(change func(o *Options)) *Model {
		t.Helper()
		return must(BartMachine(background, d.table(), Values(d.y), small(change)))(t)
	}
	marshal := func(m *Model) []byte { return must(m.MarshalBinary())(t) }
	usual := marshal(fit(func(*Options) {}))
	if !bytes.Equal(usual, marshal(fit(func(*Options) {}))) {
		t.Error("the same seed gives another model")
	}
	groups := [][]string{{"x1"}, {"x2", "group"}}
	for name, change := range map[string]func(o *Options){
		"NumTrees":               func(o *Options) { o.NumTrees = 11 },
		"NumBurnIn":              func(o *Options) { o.NumBurnIn = 51 },
		"NumSamples":             func(o *Options) { o.NumSamples = 62 },
		"Alpha":                  func(o *Options) { o.Alpha = 0.5 },
		"Beta":                   func(o *Options) { o.Beta = 1 },
		"K":                      func(o *Options) { o.K = 3 },
		"Q":                      func(o *Options) { o.Q = 0.99 },
		"Nu":                     func(o *Options) { o.Nu = 10 },
		"MHProbSteps":            func(o *Options) { o.MHProbSteps = [3]float64{0.2, 0.2, 0.6} },
		"NumChains":              func(o *Options) { o.NumChains = 3 },
		"Thin":                   func(o *Options) { o.Thin = 2 },
		"NumCuts":                func(o *Options) { o.NumCuts = 10 },
		"DispersedStarts":        func(o *Options) { o.DispersedStarts = true },
		"ChangeAnyNode":          func(o *Options) { o.ChangeAnyNode = true },
		"SampleK":                func(o *Options) { o.SampleK = Bool(true) },
		"Sparse":                 func(o *Options) { o.Sparse = Bool(false) },
		"NumWarmStart":           func(o *Options) { o.NumWarmStart = 3 },
		"FactorOrders":           func(o *Options) { o.FactorOrders = 4 },
		"SSqY":                   func(o *Options) { o.SSqY = Variance },
		"SSqY of OLSDf":          func(o *Options) { o.SSqY = OLSDf },
		"SigSqEst":               func(o *Options) { o.SigSqEst = 2 },
		"Seed":                   func(o *Options) { o.Seed = Seed(4) },
		"UseMissingData":         func(o *Options) { o.UseMissingData = true },
		"CovPriorVec":            func(o *Options) { o.CovPriorVec = []float64{5, 1, 1} },
		"InteractionConstraints": func(o *Options) { o.InteractionConstraints = groups },
	} {
		if bytes.Equal(usual, marshal(fit(change))) {
			t.Errorf("%s changes nothing", name)
		}
	}
	// KeepLeafYAvg changes no draw, and the file never holds the averages
	if DefaultOptions().KeepLeafYAvg || !bytes.Equal(usual, marshal(fit(func(o *Options) { o.KeepLeafYAvg = true }))) {
		t.Error("KeepLeafYAvg is on by default or changed the model")
	}
	pairs := must(fit(func(o *Options) { o.InteractionConstraints = groups }).InteractionCounts())(t)
	if sum(pairs.Row(0)[1:]) != 0 {
		t.Error("x1 interacts, against the constraints")
	}
	holes := slices.Clone(d.x1)
	holes[0] = math.NaN()
	m := must(BartMachine(background, NewTable().Numbers("x1", holes), Values(d.y), small(func(o *Options) { o.UseMissingData, o.MissingIndicators = true, true })))(t)
	if !slices.Equal(m.FeatureNames(), []string{"x1", "M_x1"}) {
		t.Error(m.FeatureNames())
	}
}

func TestClasses(t *testing.T) {
	d := newData()
	x := d.table()
	m := must(BartMachine(background, x, Classes(d.labels), small()))(t)
	if other, target, known := m.Classes(); !m.IsClassification() || other != "high" || target != "low" || !known {
		t.Error(other, target, known)
	}
	labels := must(m.PredictClass(background, x, 0.5))(t)
	right := 0
	for i := range labels {
		if labels[i] == d.labels[i] {
			right++
		}
	}
	if right < 100 {
		t.Error(right)
	}
	high := must(BartMachine(background, x, ClassesOf(d.labels, "high"), small()))(t)
	if _, target, _ := high.Classes(); target != "high" {
		t.Error(target)
	}
	p, q := must(m.Predict(background, x))(t), must(high.Predict(background, x))(t)
	turned := 0
	for i := range p {
		if p[i] < 0 || p[i] > 1 {
			t.Error(p[i])
		}
		if (p[i] > 0.5) != (q[i] > 0.5) {
			turned++
		}
	}
	if turned < 100 {
		t.Error(turned)
	}
	_, err := m.GetSigsqs()
	wantError(t, err, "sigma")
	_, err = m.CalcPredictionIntervals(background, x, 0.9, 0)
	wantError(t, err, "classification")

	// the file has the names; others, or these in the other order, are an error
	saved := must(m.MarshalBinary())(t)
	load := func(data []byte) *Model {
		t.Helper()
		loaded := new(Model)
		if err := loaded.UnmarshalBinary(data); err != nil {
			t.Fatal(err)
		}
		return loaded
	}
	loaded := load(saved)
	if other, target, known := loaded.Classes(); other != "high" || target != "low" || !known {
		t.Error(other, target, known)
	}
	if !slices.Equal(must(loaded.PredictClass(background, x, 0.5))(t), labels) || !bytes.Equal(must(loaded.MarshalBinary())(t), saved) {
		t.Error("the loaded model gives other classes")
	}
	if err := loaded.SetClasses("high", "low"); err != nil {
		t.Error(err)
	}
	wantError(t, loaded.SetClasses("low", "high"), "in the other order")
	wantError(t, loaded.SetClasses("a", "b"), `the classes of the model are "low"`)
	if _, target, _ := load(must(high.MarshalBinary())(t)).Classes(); target != "high" {
		t.Error(target)
	}
	odd := make([]string, len(d.labels))
	for i, l := range d.labels {
		if l == "low" {
			odd[i] = "是 🌳"
		}
	}
	if other, target, _ := load(must(must(BartMachine(background, x, Classes(odd), small()))(t).MarshalBinary())(t)).Classes(); other != "" || target != "是 🌳" {
		t.Errorf("%q %q", other, target)
	}
	// files of versions 1 and 2 have no names
	for version := 1; version <= 2; version++ {
		plain := must(m.MarshalBinaryVersion(version))(t)
		unnamed := load(plain)
		_, err = unnamed.PredictClass(background, x, 0.5)
		wantError(t, err, "SetClasses")
		if !bytes.Equal(must(unnamed.MarshalBinaryVersion(version))(t), plain) || !bytes.Equal(must(unnamed.MarshalBinary())(t), must(m.MarshalBinaryVersion(2))(t)) {
			t.Error("a model without names is saved with other bytes")
		}
		if err := unnamed.SetClasses("high", "low"); err != nil {
			t.Error(err)
		}
		if !slices.Equal(must(unnamed.PredictClass(background, x, 0.5))(t), labels) || !bytes.Equal(must(unnamed.MarshalBinary())(t), saved) {
			t.Error("the named model gives other classes")
		}
	}
	// damaged names: "low" and "high" end the file
	damaged := func(names ...string) error {
		data := binary.LittleEndian.AppendUint64(slices.Clone(saved[:len(saved)-31]), uint64(len(names)))
		for _, name := range names {
			data = append(binary.LittleEndian.AppendUint64(data, uint64(len(name))), name...)
		}
		return new(Model).UnmarshalBinary(data)
	}
	if err := damaged("b", "a"); err != nil {
		t.Error(err)
	}
	for _, names := range [][]string{{}, {"a"}, {"a", "b", "c"}, {"a", "a"}, {"a", "\xff"}, {"a\x00b", "a"}} {
		wantError(t, damaged(names...), "label")
	}
	_, err = BartMachine(background, x, Classes([]string{"a", "b", "c"}), nil)
	wantError(t, err, "has 3")
	_, err = BartMachine(background, x, ClassesOf(d.labels, "z"), nil)
	wantError(t, err, `"z"`)
	regression := must(BartMachine(background, x, Values(d.y), small()))(t)
	wantError(t, regression.SetClasses("a", "b"), "classification")
}

func TestPredictionsForTestData(t *testing.T) {
	d := newData()
	x := d.table()
	m := must(BartMachine(background, x, Values(d.y), small()))(t)
	defer m.Close()
	p := must(m.BartPredictForTestData(background, x, Values(d.y), 0.5))(t)
	errs := must(ErrorsOfRegression(d.y, p.YHat))(t)
	if !slices.Equal(p.YHat, must(m.Predict(background, x))(t)) || *p.RegressionErrors != errs || p.E[3] != d.y[3]-p.YHat[3] || p.YHatLabels != nil || p.PHat != nil ||
		p.ClassificationErrors != nil {
		t.Error(p)
	}
	_, err := m.BartPredictForTestData(background, x, Classes(d.labels), 0.5)
	wantError(t, err, "regression")
	_, err = m.BartPredictForTestData(background, x, Values(d.y[1:]), 0.5)
	wantError(t, err, "newY")

	c := must(BartMachine(background, x, ClassesOf(d.labels, "high"), small()))(t)
	defer c.Close()
	for _, probRuleClass := range []float64{0.5, 0.3} {
		p := must(c.BartPredictForTestData(background, x, Classes(d.labels), probRuleClass))(t)
		if !slices.Equal(p.PHat, must(c.Predict(background, x))(t)) || !slices.Equal(p.YHatLabels, must(c.PredictClass(background, x, probRuleClass))(t)) || p.YHat != nil {
			t.Error(p)
		}
		var counts [2][2]int // the class whose probability is predicted first
		for i, label := range d.labels {
			counts[strings.Index("hl", label[:1])][strings.Index("hl", p.YHatLabels[i][:1])]++
		}
		if p.ClassificationErrors.Counts != counts || p.RegressionErrors != nil {
			t.Error(p.ClassificationErrors, counts)
		}
	}
	// the rows may be of one class only, but not of an unknown one
	one := NewTable().Numbers("x1", d.x1[:1]).Numbers("x2", d.x2[:1]).Factor("group", d.group[:1])
	if p := must(c.BartPredictForTestData(background, one, Classes(d.labels[:1]), 0.5))(t); len(p.YHatLabels) != 1 {
		t.Error(p)
	}
	_, err = c.BartPredictForTestData(background, one, Classes([]string{"medium"}), 0.5)
	wantError(t, err, "medium")
	_, err = c.BartPredictForTestData(background, x, Values(d.y), 0.5)
	wantError(t, err, "classification")
	c.Close()
	if _, err := c.BartPredictForTestData(background, x, Classes(d.labels), 0.5); err == nil {
		t.Error("a closed model predicts")
	}
}

func TestFiles(t *testing.T) {
	d := newData()
	m := must(BartMachine(background, d.table(), Values(d.y), small()))(t)
	path := filepath.Join(t.TempDir(), "a model with a é.bart")
	if err := m.BartMachineSave(path); err != nil {
		t.Fatal(err)
	}
	loaded := must(loadAs[*Model](path))(t)
	m.SetNumThreads(1)
	if !slices.Equal(must(loaded.BartMachineGetPosterior(background, d.table()))(t).Data, must(m.BartMachineGetPosterior(background, d.table()))(t).Data) {
		t.Error("the loaded model predicts something else")
	}
	if _, err := BartMachineLoad(path + "x"); !errors.Is(err, fs.ErrNotExist) {
		t.Error(err)
	}
	data := must(m.MarshalBinary())(t)
	wantError(t, loaded.UnmarshalBinary(data[:len(data)-1]), "cut short")
	wantError(t, loaded.UnmarshalBinary([]byte("something else")), "not a file")
	wantError(t, loaded.UnmarshalBinary(nil), "not a file")
	if loaded.NumTrees() != 10 {
		t.Error("a failed UnmarshalBinary changed the model")
	}
}

func TestNewData(t *testing.T) {
	d := newData()
	m := must(BartMachine(background, d.table(), Values(d.y), small()))(t)
	mean := must(m.Predict(background, d.table()))(t)
	other := NewTable().Factor("group", d.group).Numbers("z", d.y).Numbers("x2", d.x2).Numbers("x1", d.x1)
	if !slices.Equal(must(m.Predict(background, other))(t), mean) {
		t.Error("the order of the columns matters")
	}
	for part, x := range map[string]*Table{
		"no column":        NewTable().Numbers("x1", d.x1),
		"factor":           NewTable().Numbers("x1", d.x1).Numbers("x2", d.x2).Numbers("group", d.x2),
		"use_missing_data": NewTable().Numbers("x1", []float64{math.NaN()}).Numbers("x2", []float64{1}).Factor("group", []string{"a"}),
		"rows":             NewTable(),
	} {
		_, err := m.Predict(background, x)
		wantError(t, err, part)
	}
	if _, err := m.Predict(background, nil); err == nil {
		t.Error("no table is no error")
	}
}

func TestMissingAndUnseenLevels(t *testing.T) {
	d := newData()
	group := slices.Clone(d.group)
	for i := 0; i < n; i += 7 {
		group[i] = "NA"
	}
	x := NewTable().Numbers("x1", d.x1).Factor("group", group, "", "NA")
	_, err := BartMachine(background, x, Values(d.y), small())
	wantError(t, err, "use_missing_data")
	for _, indicators := range []bool{false, true} {
		m := must(BartMachine(background, x, Values(d.y), small(func(o *Options) { o.UseMissingData, o.MissingIndicators = true, indicators })))(t)
		at := func(table *Table) []float64 {
			t.Helper()
			return must(m.BartMachineGetPosterior(background, table.Numbers("x1", []float64{0.1, 0.3, 0.5, 0.7})))(t).Data
		}
		none := []int32{-1, -1, -1, -1}
		missing := at(NewTable().FactorCodes("group", none, []string{"a", "b", "c"}))
		for _, levels := range [][]string{nil, {"c"}, {"z", "b"}} {
			if !slices.Equal(at(NewTable().FactorCodes("group", none, levels)), missing) {
				t.Errorf("missing values differ if the levels are %v", levels)
			}
		}
		if !slices.Equal(at(NewTable().Factor("group", make([]string, 4), "")), missing) {
			t.Error("missing values differ if all values are missing")
		}
		unseen := at(NewTable().Factor("group", []string{"z", "z", "z", "z"}))
		if slices.Equal(unseen, missing) {
			t.Error("an unseen level is taken for a missing value")
		}
		if !slices.Equal(unseen, at(NewTable().Factor("group", []string{"v", "w", "v", "w"}))) {
			t.Error("two unseen levels differ")
		}
		if slices.Equal(unseen, at(NewTable().Factor("group", []string{"b", "b", "b", "b"}))) {
			t.Error("an unseen level is taken for a known one")
		}
	}
}

func TestManyModels(t *testing.T) {
	d := newData()
	x, y := d.table(), Values(d.y)
	fold := make([]int32, n)
	for i := range fold {
		fold[i] = int32(i % 4) // folds 0 to 3, from 0 as Go indexes
	}
	given := Folds{FoldsVec: fold}
	grid := must(KFoldCv(background, x, y, small(), []GridPoint{{}, {K: 5, NumTrees: 5}, {Q: 0.99}, {Nu: 10}, {Alpha: 0.5}}, given))(t)
	if grid.Rows != n || grid.Cols != 5 {
		t.Fatal(grid.Dims())
	}
	alone := must(KFoldCv(background, x, y, small(), nil, given))(t)
	set := must(KFoldCv(background, x, y, small(func(o *Options) { o.K, o.NumTrees = 5, 5 }), nil, given))(t)
	if !slices.Equal(grid.Col(0), alone.Data) || !slices.Equal(grid.Col(1), set.Data) {
		t.Error("a point of the grid is not the same as the options")
	}
	for j := 1; j < 5; j++ {
		if slices.Equal(grid.Col(0), grid.Col(j)) {
			t.Error("point", j, "is the same as the first")
		}
	}
	for _, p := range must(KFoldCv(background, x, Classes(d.labels), small(), nil, Folds{KFolds: 3}))(t).Data {
		if p < 0 || p > 1 {
			t.Error(p)
		}
	}
	_, err := KFoldCv(background, x, y, small(), nil, Folds{KFolds: 1})
	wantError(t, err, "num_folds")
	_, err = KFoldCv(background, x, y, small(), nil, Folds{FoldsVec: []int32{0, 1}})
	wantError(t, err, "fold")
	fold[0] = -1
	_, err = KFoldCv(background, x, y, small(), nil, Folds{FoldsVec: fold})
	wantError(t, err, "from 0")
	fold[0] = 0

	test := must(CovImportanceTest(background, x, y, small(), []string{"x1"}, 19, 0))(t)
	if math.Abs(test.PValue-0.05) > 1e-12 || test.Fit < 0.9 || len(test.PermutedFits) != 19 {
		t.Error(test)
	}
	test = must(CovImportanceTest(background, x, Classes(d.labels), small(), nil, 19, 0))(t)
	if math.Abs(test.PValue-0.05) > 1e-12 || test.Fit > 0.2 {
		t.Error(test)
	}
	_, err = CovImportanceTest(background, x, y, small(), []string{"x9"}, 19, 0)
	wantError(t, err, "x9")
	_, err = CovImportanceTest(background, x, y, small(), nil, -1, 0)
	wantError(t, err, "permutation")

	selection := Selection{NumReplicates: 2, NumPermutations: 19, NumTrees: 10, Alpha: 0.05}
	chosen := must(VarSelectionByPermute(background, x, y, small(), selection))(t)
	if !slices.Equal(chosen.Features, []string{"x1", "x2", "group_a", "group_b", "group_c"}) || math.Abs(sum(chosen.Inclusion)-1) > 1e-9 ||
		!slices.Contains(chosen.Local, "x1") || slices.Contains(chosen.GlobalMax, "x2") {
		t.Errorf("%+v", chosen)
	}
	if d := DefaultSelection(); d.NumPermutations < 19 {
		t.Error(d)
	}
}

func TestWrongArguments(t *testing.T) {
	d := newData()
	for part, change := range map[string]func(o *Options){
		"num_trees":                func(o *Options) { o.NumTrees = 0 },
		"alpha":                    func(o *Options) { o.Alpha = 2 },
		"num_samples":              func(o *Options) { o.NumSamples = -1 },
		"CovPriorVec":              func(o *Options) { o.CovPriorVec = []float64{1} },
		"x7":                       func(o *Options) { o.InteractionConstraints = [][]string{{"x7"}} },
		"NumBurnIn is out of rang": func(o *Options) { o.NumBurnIn = 1 << 40 },
		"s_sq_y":                   func(o *Options) { o.SSqY = 7 },
	} {
		_, err := BartMachine(background, d.table(), Values(d.y), small(change))
		wantError(t, err, part)
	}
	for part, x := range map[string]*Table{
		"two columns": d.table().Numbers("x1", d.x1),
		"1 rows":      d.table().Numbers("x3", []float64{1}),
		"beyond":      NewTable().FactorCodes("g", []int32{0, 3}, []string{"a", "b"}),
		"twice":       NewTable().FactorCodes("g", []int32{0, 1}, []string{"a", "a"}),
		"zero byte":   NewTable().Numbers("a\x00b", d.x1),
	} {
		wantError(t, x.Err(), part)
		_, err := BartMachine(background, x, Values(d.y), small())
		wantError(t, err, part)
	}
	_, err := BartMachine(background, d.table(), Values(d.y[1:]), small())
	wantError(t, err, "119 rows")
	y := slices.Clone(d.y)
	y[0] = math.NaN()
	_, err = BartMachine(background, d.table(), Values(y), small())
	wantError(t, err, "missing")
}

func TestProgress(t *testing.T) {
	d := newData()
	x, y := d.table(), Values(d.y)
	m := must(BartMachine(background, x, y, small()))(t)
	calls := 0
	with := must(BartMachine(background, x, y, small(func(o *Options) {
		o.Progress = func(share float64) error {
			calls++
			if share < 0 || share > 1 {
				t.Error(share)
			}
			// the engine can be used from here, also with a context of its own
			ctx, cancel := context.WithCancel(background)
			defer cancel()
			_, err := m.Predict(ctx, x)
			return err
		}
	})))(t)
	if calls == 0 || !bytes.Equal(must(with.MarshalBinary())(t), must(m.MarshalBinary())(t)) {
		t.Error("the progress function changes the model or is not called", calls)
	}
	enough := errors.New("enough")
	stop := small(func(o *Options) { o.Progress = func(float64) error { return enough } })
	_, err := BartMachine(background, x, y, stop)
	_, err2 := KFoldCv(background, x, y, stop, nil, Folds{KFolds: 3})
	_, err3 := CovImportanceTest(background, x, y, stop, nil, 5, 0)
	_, err4 := VarSelectionByPermute(background, x, y, stop, DefaultSelection())
	for i, err := range []error{err, err2, err3, err4} {
		if !errors.Is(err, enough) {
			t.Error(i, err)
		}
	}
	func() {
		defer func() {
			if value := recover(); value != "in the progress function" {
				t.Error(value)
			}
		}()
		BartMachine(background, x, y, small(func(o *Options) { o.Progress = func(float64) error { panic("in the progress function") } }))
		t.Error("the panic is lost")
	}()
	must(BartMachine(background, x, y, small()))(t)
}

func TestContext(t *testing.T) {
	d := newData()
	x, y := d.table(), Values(d.y)
	m := must(BartMachine(background, x, y, small()))(t)
	long := small(func(o *Options) { o.NumSamples = 1_000_000 })
	ctx, cancel := context.WithTimeout(background, 200*time.Millisecond)
	defer cancel()
	start := time.Now()
	if _, err := BartMachine(ctx, x, y, long); !errors.Is(err, context.DeadlineExceeded) {
		t.Error(err)
	}
	if took := time.Since(start); took > 5*time.Second {
		t.Error(took)
	}
	if _, err := m.Predict(ctx, x); !errors.Is(err, context.DeadlineExceeded) {
		t.Error(err)
	}
	must(m.Predict(background, x))(t) // the flag is gone

	// the flag of the fit is back after a progress function used the engine with a context of its own
	ctx, cancel = context.WithCancel(background)
	defer cancel()
	calls := 0
	long.Progress = func(float64) error {
		inner, cancelInner := context.WithCancel(background)
		defer cancelInner()
		_, err := m.Predict(inner, x)
		if calls++; calls == 2 {
			cancel()
		}
		return err
	}
	if _, err := BartMachine(ctx, x, y, long); !errors.Is(err, context.Canceled) {
		t.Error(err)
	}
}

func TestGoroutines(t *testing.T) {
	d := newData()
	x := d.table()
	m := must(BartMachine(background, x, Values(d.y), small()))(t)
	want := must(m.Predict(background, x))(t)
	var group sync.WaitGroup
	for g := range 4 {
		group.Add(1)
		go func() {
			defer group.Done()
			for range 20 {
				ctx, cancel := context.WithCancel(background)
				got, err := m.Predict(ctx, x)
				cancel()
				if err != nil || !slices.Equal(got, want) {
					t.Error("goroutine", g, err)
				}
				// each call reads the error of its own thread
				if g%2 == 0 {
					_, err = BartMachine(background, x, Values(d.y), small(func(o *Options) { o.NumTrees = 0 }))
					wantError(t, err, "num_trees")
				} else {
					_, err = BartMachine(background, x, Values(d.y), small(func(o *Options) { o.Alpha = 2 }))
					wantError(t, err, "alpha")
				}
				runtime.GC()
			}
		}()
	}
	group.Wait()
}

func TestClose(t *testing.T) {
	d := newData()
	x := d.table()
	m := must(BartMachine(background, x, Classes(d.labels), small()))(t)
	for range 2 {
		if err := m.Close(); err != nil {
			t.Error(err)
		}
	}
	calls := map[string]func() error{
		"Predict":                 func() error { _, err := m.Predict(background, x); return err },
		"PredictClass":            func() error { _, err := m.PredictClass(background, x, 0.5); return err },
		"BartMachineGetPosterior": func() error { _, err := m.BartMachineGetPosterior(background, x); return err },
		"CalcCredibleIntervals":   func() error { _, err := m.CalcCredibleIntervals(background, x, 0.9); return err },
		"CalcPredictionIntervals": func() error { _, err := m.CalcPredictionIntervals(background, x, 0.9, 0); return err },
		"PdPlot":                  func() error { _, err := m.PdPlot(background, x, "x1", []float64{1}, 0.95, true); return err },
		"GetSigsqs":               func() error { _, err := m.GetSigsqs(); return err },
		"GetVarCountsOverChain":   func() error { _, err := m.GetVarCountsOverChain(CountSplits); return err },
		"GetVarPropsOverChain":    func() error { _, err := m.GetVarPropsOverChain(CountSplits); return err },
		"InteractionCounts":       func() error { _, err := m.InteractionCounts(); return err },
		"Convergence":             func() error { _, err := m.Convergence(); return err },
		"MarshalBinary":           func() error { _, err := m.MarshalBinary(); return err },
		"BartMachineSave":         func() error { return m.BartMachineSave(filepath.Join(t.TempDir(), "x")) },
	}
	for name, call := range calls {
		if err := call(); !errors.Is(err, ErrClosed) {
			t.Errorf("%s of a closed model: %v", name, err)
		}
	}
	if m.NumTrees() != 0 || len(m.FeatureNames()) != 0 || len(m.TrainingColumns()) != 0 || m.IsClassification() {
		t.Error("a closed model has properties")
	}
	// models that nobody closes are freed by the garbage collector: this must not crash, also while one is in use
	for range 50 {
		m := must(BartMachine(background, x, Values(d.y), small(func(o *Options) { o.NumTrees, o.NumBurnIn, o.NumSamples = 2, 1, 2 })))(t)
		runtime.GC()
		must(m.Predict(background, x))(t)
	}
}

func TestMatrix(t *testing.T) {
	m := &Matrix[float64]{Rows: 2, Cols: 3, Data: []float64{1, 2, 3, 4, 5, 6}}
	if m.At(1, 0) != 2 || m.At(0, 2) != 5 || !slices.Equal(m.Row(1), []float64{2, 4, 6}) || !slices.Equal(m.Col(1), []float64{3, 4}) {
		t.Error(m)
	}
	for _, at := range [][2]int{{2, 0}, {-1, 0}, {0, 3}, {0, -1}} {
		func() {
			defer func() {
				if value := fmt.Sprint(recover()); !strings.Contains(value, "bartmachine") {
					t.Error(at, value)
				}
			}()
			m.At(at[0], at[1])
		}()
	}
}
