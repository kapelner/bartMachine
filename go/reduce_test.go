package bartmachine

// The engine's reduction, which gives R's sums and means bit for bit, and the averages of the package that use it

import (
	"errors"
	"math"
	"slices"
	"testing"
)

func TestReduce(t *testing.T) {
	nan := math.NaN()
	// 3 x 3, column-major; the last column is all NaN
	x := &Matrix[float64]{Rows: 3, Cols: 3, Data: []float64{1, nan, 2.5, 0.1, 0.2, 0.3, nan, nan, nan}}
	// variables, so that Go computes in float64 and not exactly at compile time
	a, b, c := 0.1, 0.2, 0.3
	means := must(Reduce(x, false, true, true))(t)
	if means[0] != (1+2.5)/2 || means[1] != (a+b+c)/3 || !math.IsNaN(means[2]) {
		t.Errorf("column means %v", means)
	}
	sums := must(Reduce(x, true, false, true))(t)
	one, twoAndHalf := 1.0, 2.5
	if !slices.Equal(sums, []float64{one + a, b, twoAndHalf + c}) {
		t.Errorf("row sums %v", sums)
	}
	for _, s := range must(Reduce(x, true, false, false))(t) {
		if !math.IsNaN(s) {
			t.Errorf("without skipNaN, NaN propagates: %v", s)
		}
	}
	if Mean([]float64{a, b, c}) != (a+b+c)/3 || !math.IsNaN(Mean(nil)) {
		t.Error("Mean")
	}
	if _, err := Reduce(&Matrix[float64]{Rows: 2, Cols: 2, Data: []float64{1}}, false, true, false); err == nil {
		t.Error("a matrix of the wrong size")
	}
}

func TestAveragesAreTheReduction(t *testing.T) {
	x, z, y := make([]float64, 60), make([]float64, 60), make([]float64, 60)
	for i := range x {
		x[i], z[i] = float64(i)/60, float64((i*7)%11)/11
		y[i] = 3*x[i] + z[i]
	}
	opts := DefaultOptions()
	opts.NumTrees, opts.NumBurnIn, opts.NumSamples, opts.NumChains, opts.Seed, opts.NumThreads = 10, 20, 50, 1, Seed(1), 1
	r := must(InvestigateVarImportance(background, NewTable().Numbers("x", x).Numbers("z", z), Values(y), opts, 3, opts.NumTrees, CountSplits))(t)
	mean, _ := r.MeanSD()
	if !slices.Equal(mean, must(Reduce(r.Shares, false, true, false))(t)) {
		t.Errorf("the means of ReplicateInclusion are not the reduction: %v", mean)
	}
}

// The engine's errors (cgo is not allowed in tests, so they are checked against the engine's formulas: sums in index order, divided once;
// bart_regression_errors and bart_classification_errors in bartMachine/src/bart_diagnostics.cpp)
func TestErrorsAreTheEngines(t *testing.T) {
	y, p := []float64{1, 2, 4, 3.5}, []float64{1.5, 2, 3, 3}
	e := must(ErrorsOfRegression(y, p))(t)
	mean := (((y[0] + y[1]) + y[2]) + y[3]) / 4
	var l1, l2, total float64
	for i := range y {
		// float64(...) rounds the product: without it Go may fuse x*x + s into one FMA (arm64 does), which the engine never does
		l1 += math.Abs(y[i] - p[i])
		l2 += float64((y[i] - p[i]) * (y[i] - p[i]))
		total += float64((y[i] - mean) * (y[i] - mean))
	}
	if e != (RegressionErrors{L1: l1, L2: l2, RMSE: math.Sqrt(l2 / 4), PseudoRsq: 1 - l2/total}) || e.L1 != 2 || e.L2 != 1.5 {
		t.Errorf("regression errors %+v", e)
	}
	y, prob := []float64{1, 0, 1, 0, 1}, []float64{0.9, 0.2, 0.4, 0.7, 0.6}
	c := must(ErrorsOfClassification(y, prob, 0.5))(t)
	var squares float64
	for i := range y {
		squares += float64((prob[i] - y[i]) * (prob[i] - y[i]))
	}
	if c.Counts != [2][2]int{{2, 1}, {1, 1}} || c.Misclassified != 2.0/5 || c.Brier != squares/5 || !(c.LogLoss > 0) {
		t.Errorf("classification errors %+v", c)
	}
	if _, err := ErrorsOfRegression(y, prob[:2]); err == nil {
		t.Error("different lengths")
	}
}

func TestAveragePrediction(t *testing.T) {
	x, z, y := make([]float64, 60), make([]float64, 60), make([]float64, 60)
	labels := make([]string, 60)
	for i := range x {
		x[i], z[i] = float64(i)/60, float64((i*7)%11)/11
		y[i] = 3*x[i] + z[i]
		labels[i] = map[bool]string{true: "high", false: "low"}[y[i] > 2]
	}
	table := NewTable().Numbers("x", x).Numbers("z", z)
	opts := func(seed int32) *Options {
		o := DefaultOptions()
		o.NumTrees, o.NumBurnIn, o.NumSamples, o.NumChains, o.Seed, o.NumThreads = 10, 20, 50, 1, Seed(seed), 1
		return o
	}
	a := must(BartMachine(background, table, Values(y), opts(1)))(t)
	b := must(BartMachine(background, table, Values(y), opts(2)))(t)
	pa, pb := must(a.Predict(background, table))(t), must(b.Predict(background, table))(t)
	if !slices.Equal(must(PredictBartMachineArr(background, []*Model{a, a}, table))(t), pa) {
		t.Error("the average of [m, m] is not predict(m)")
	}
	// the engine's average (bart_summaries.cpp): the predictions added in the order of the models, from 0, divided once by their number
	want := make([]float64, len(pa))
	for i := range pa {
		zero := 0.0
		want[i] = (zero + pa[i] + pb[i]) / 2
	}
	if !slices.Equal(must(PredictBartMachineArr(background, []*Model{a, b}, table))(t), want) {
		t.Error("the average of two models is not the engine's")
	}
	isInvalid := func(what string, err error) {
		t.Helper()
		var e *Error
		if !errors.As(err, &e) || !e.Invalid {
			t.Errorf("%s: %v", what, err)
		}
	}
	other := must(BartMachine(background, NewTable().Numbers("x", x), Values(y), opts(1)))(t)
	_, err := PredictBartMachineArr(background, []*Model{a, other}, table)
	isInvalid("other columns", err)
	classifier := must(BartMachine(background, table, Classes(labels), opts(1)))(t)
	_, err = PredictBartMachineArr(background, []*Model{a, classifier}, table)
	isInvalid("a classification beside a regression", err)
	_, err = PredictBartMachineArr(background, nil, table)
	isInvalid("no models", err)
	b.Close()
	if _, err := PredictBartMachineArr(background, []*Model{a, b}, table); !errors.Is(err, ErrClosed) {
		t.Errorf("a closed model: %v", err)
	}
}
