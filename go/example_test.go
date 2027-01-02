package bartmachine_test

import (
	"context"
	"errors"
	"fmt"
	"math"
	"os"
	"path/filepath"
	"slices"
	"time"

	bartmachine "github.com/kapelner/bartMachine/go/v2"
)

// The data of the examples: 200 rows without a random number generator. They are multiples of irrational numbers, of which only the part after the
// point is kept. The response depends on x1, x2, x3 and the region, and not on x4.
type data struct {
	x1, x2, x3, x4, y []float64
	region            []string
}

func exampleData() *data {
	part := func(i int, by float64) float64 {
		_, fraction := math.Modf(float64(i) * by)
		return fraction
	}
	d := new(data)
	for i := 1; i <= 200; i++ {
		x1, x2, x3 := part(i, 0.6180339887), part(i, 0.7548776662), part(i, 0.5698402910)
		region := []string{"north", "south", "east"}[i%3]
		noise := 0.6 * (part(i, 0.3247179572) + part(i, 0.2207440846) + part(i, 0.8191725134) - 1.5)
		y := 10*x1*x2 + 20*(x3-0.5)*(x3-0.5) + noise
		if region == "south" {
			y += 2
		}
		d.x1, d.x2, d.x3, d.x4 = append(d.x1, x1), append(d.x2, x2), append(d.x3, x3), append(d.x4, part(i, 0.4142135623))
		d.region, d.y = append(d.region, region), append(d.y, y)
	}
	return d
}

func (d *data) table() *bartmachine.Table {
	return bartmachine.NewTable().Numbers("x1", d.x1).Numbers("x2", d.x2).Numbers("x3", d.x3).Numbers("x4", d.x4).Factor("region", d.region)
}

// Two new rows to predict at
func newRows() *bartmachine.Table {
	return bartmachine.NewTable().Numbers("x1", []float64{0.5, 0.9}).Numbers("x2", []float64{0.5, 0.9}).Numbers("x3", []float64{0.5, 0.1}).
		Numbers("x4", []float64{0.5, 0.5}).Factor("region", []string{"south", "east"})
}

// With a seed and a number of chains, a model is the same on every machine and for every number of threads.
func exampleOptions() *bartmachine.Options {
	opts := bartmachine.DefaultOptions()
	opts.NumChains, opts.Seed, opts.NumThreads = 4, bartmachine.Seed(1), 1
	return opts
}

// rmse is the RMSE of a prediction for the response y, as R computes it.
func rmse(prediction, y []float64) float64 {
	e, err := bartmachine.ErrorsOfRegression(y, prediction)
	if err != nil {
		return math.NaN()
	}
	return e.RMSE
}

// A regression: predictions with credible intervals for the mean and prediction intervals for new responses, and a look at whether the chains
// have converged.
func Example() {
	ctx := context.Background()
	d := exampleData()
	x := d.table()
	model, err := bartmachine.BartMachine(ctx, x, bartmachine.Values(d.y), exampleOptions())
	if err != nil {
		fmt.Println(err)
		return
	}
	defer model.Close()
	fmt.Println(model.NumTrees(), "trees,", model.NumSamples(), "draws, features", model.FeatureNames())

	inSample, _ := model.Predict(ctx, x)
	fmt.Printf("RMSE on the training data: %.3f\n", rmse(inSample, d.y))

	mean, _ := model.Predict(ctx, newRows())
	credible, _ := model.CalcCredibleIntervals(ctx, newRows(), 0.95)
	future, _ := model.CalcPredictionIntervals(ctx, newRows(), 0.95, 0)
	for i := range mean {
		fmt.Printf("row %d: %.2f, mean in [%.2f, %.2f], a new response in [%.2f, %.2f]\n", i+1, mean[i], credible[i].Lower, credible[i].Upper,
			future[i].Lower, future[i].Upper)
	}

	// any question about the two rows can be answered from the draws
	draws, _ := model.BartMachineGetPosterior(ctx, newRows())
	larger := 0
	for g := range draws.Cols {
		if draws.At(0, g) > draws.At(1, g) {
			larger++
		}
	}
	fmt.Printf("P(f(row 1) > f(row 2)) = %.3f\n", float64(larger)/float64(draws.Cols))

	convergence, _ := model.Convergence()
	sigsqs, _ := model.GetSigsqs()
	fmt.Printf("R-hat %.3f, effective sample sizes %.0f and %.0f, sigma about %.2f\n", convergence.RHat, convergence.ESSBulk, convergence.ESSTail,
		math.Sqrt(bartmachine.Mean(sigsqs))) // the mean as R computes it

	// This is the R-hat of sigma^2, which is often large in BART, and no reason by itself for a longer burn-in, which can predict better or worse. With these data, whose
	// little noise makes the chains of sigma^2 slow, it stays above 1.05 even with a longer burn-in and thinning, while the predictions hardly move. Compare
	// settings by their error on held-out data: Summary with HeldOutData, or KFoldCv.
	opts := exampleOptions()
	opts.NumBurnIn, opts.Thin = 3000, 5
	longer, err := bartmachine.BartMachine(ctx, x, bartmachine.Values(d.y), opts)
	if err != nil {
		fmt.Println(err)
		return
	}
	defer longer.Close()
	convergence, _ = longer.Convergence()
	mean, _ = longer.Predict(ctx, newRows())
	fmt.Printf("with a burn-in of 3000 and every 5th draw: R-hat %.3f, effective sample sizes %.0f and %.0f, means %.2f\n", convergence.RHat,
		convergence.ESSBulk, convergence.ESSTail, mean)
	// Output:
	// 50 trees, 1000 draws, features [x1 x2 x3 x4 region_east region_north region_south]
	// RMSE on the training data: 0.161
	// row 1: 4.51, mean in [3.96, 5.10], a new response in [3.66, 5.38]
	// row 2: 11.25, mean in [10.65, 12.01], a new response in [10.35, 12.24]
	// P(f(row 1) > f(row 2)) = 0.000
	// R-hat 1.080, effective sample sizes 33 and 424, sigma about 0.32
	// with a burn-in of 3000 and every 5th draw: R-hat 1.199, effective sample sizes 15 and 81, means [4.64 11.26]
}

// A classification: the response has two classes, and the model predicts the probability of one of them.
func ExampleClassesOf() {
	ctx := context.Background()
	d := exampleData()
	labels := make([]string, len(d.y))
	for i, y := range d.y {
		labels[i] = "low"
		if y > 6 {
			labels[i] = "high"
		}
	}
	// Classes(labels) would predict the probability of "low", the second class in the order of their bytes
	model, err := bartmachine.BartMachine(ctx, d.table(), bartmachine.ClassesOf(labels, "high"), exampleOptions())
	if err != nil {
		fmt.Println(err)
		return
	}
	defer model.Close()
	probability, _ := model.Predict(ctx, newRows())
	credible, _ := model.CalcCredibleIntervals(ctx, newRows(), 0.95)
	class, _ := model.PredictClass(ctx, newRows(), 0.5)
	for i := range class {
		fmt.Printf("row %d: P(high) = %.3f, in [%.3f, %.3f], so %s\n", i+1, probability[i], credible[i].Lower, credible[i].Upper, class[i])
	}
	// the confusion matrix as R's summary computes it: 1 for the class whose probability the model predicts
	isHigh := make([]float64, len(labels))
	for i, label := range labels {
		if label == "high" {
			isHigh[i] = 1
		}
	}
	inSample, _ := model.Predict(ctx, d.table())
	errors, _ := bartmachine.ErrorsOfClassification(isHigh, inSample, 0.5)
	fmt.Println(errors.Counts[0][0]+errors.Counts[1][1], "of 200 training rows are classified correctly")
	// Output:
	// row 1: P(high) = 0.034, in [0.000, 0.279], so low
	// row 2: P(high) = 0.999, in [0.990, 1.000], so high
	// 199 of 200 training rows are classified correctly
}

// Missing values need no imputation: the trees send them to the left or the right, and can split on whether a value is missing.
func ExampleOptions_missingValues() {
	ctx := context.Background()
	d := exampleData()
	x3 := slices.Clone(d.x3)
	for i := 0; i < len(x3); i += 10 {
		x3[i] = math.NaN()
	}
	x := bartmachine.NewTable().Numbers("x1", d.x1).Numbers("x2", d.x2).Numbers("x3", x3).Factor("region", d.region)

	opts := exampleOptions()
	_, err := bartmachine.BartMachine(ctx, x, bartmachine.Values(d.y), opts)
	fmt.Println(err)

	opts.UseMissingData, opts.MissingIndicators = true, true
	model, err := bartmachine.BartMachine(ctx, x, bartmachine.Values(d.y), opts)
	if err != nil {
		fmt.Println(err)
		return
	}
	defer model.Close()
	fmt.Println(model.FeatureNames())

	// new data may have missing values too: a NaN, and for a factor the values named as missing, here ""
	unknown := bartmachine.NewTable().Numbers("x1", []float64{0.5}).Numbers("x2", []float64{0.5}).Numbers("x3", []float64{math.NaN()}).
		Factor("region", []string{""}, "")
	mean, err := model.Predict(ctx, unknown)
	fmt.Printf("%.2f %v\n", mean, err)
	// Output:
	// bartmachine: the data have missing values: set use_missing_data
	// [x1 x2 x3 region_east region_north region_south M_x3]
	// [5.01] <nil>
}

// Which variables matter: how often the trees split on each, which pairs they use together, and a permutation test of a column.
func ExampleCovImportanceTest() {
	ctx := context.Background()
	d := exampleData()
	x, y := d.table(), bartmachine.Values(d.y)
	model, err := bartmachine.BartMachine(ctx, x, y, exampleOptions())
	if err != nil {
		fmt.Println(err)
		return
	}
	defer model.Close()
	shares, _ := model.GetVarPropsOverChain(bartmachine.CountSplits)
	for j, name := range model.FeatureNames() {
		fmt.Printf("%-13s %.3f\n", name, shares[j])
	}
	pairs, _ := model.InteractionCounts()
	fmt.Println("trees with x1 and x2 on a path:", pairs.At(0, 1), "; with x1 and x4:", pairs.At(0, 3))

	// does the model fit worse when a column is permuted? 19 permutations can give p = 0.05 at best
	opts := exampleOptions()
	opts.NumTrees, opts.NumSamples = 20, 200
	for _, column := range []string{"x3", "x4"} {
		test, err := bartmachine.CovImportanceTest(ctx, x, y, opts, []string{column}, 19, 0)
		if err != nil {
			fmt.Println(err)
			return
		}
		fmt.Printf("%s: pseudo R^2 %.3f, with the column permuted at most %.3f, p = %.2f\n", column, test.Fit, slices.Max(test.PermutedFits), test.PValue)
	}
	// Output:
	// x1            0.315
	// x2            0.297
	// x3            0.331
	// x4            0.005
	// region_east   0.011
	// region_north  0.007
	// region_south  0.034
	// trees with x1 and x2 on a path: 10408 ; with x1 and x4: 97
	// x3: pseudo R^2 0.991, with the column permuted at most 0.967, p = 0.05
	// x4: pseudo R^2 0.991, with the column permuted at most 0.993, p = 0.70
}

// Variable selection compares how often the trees use each feature with how often they do when the response is permuted. With as few as 39
// permutations and the sparse prior (on by default since bartMachine 2.3.0) no rule chooses a feature here: use more permutations and a larger
// NumReplicates for a real selection.
func ExampleVarSelectionByPermute() {
	d := exampleData()
	opts := exampleOptions()
	opts.NumSamples = 200
	selection := bartmachine.Selection{NumReplicates: 5, NumPermutations: 39, NumTrees: 20, Alpha: 0.05}
	chosen, err := bartmachine.VarSelectionByPermute(context.Background(), d.table(), bartmachine.Values(d.y), opts, selection)
	if err != nil {
		fmt.Println(err)
		return
	}
	fmt.Println("local:     ", chosen.Local)
	fmt.Println("global SE: ", chosen.GlobalSE)
	fmt.Println("global max:", chosen.GlobalMax)
	// Output:
	// local:      [x1 x2 x3]
	// global SE:  [x1 x2 x3]
	// global max: [x1 x2 x3]
}

// Cross-validation gives predictions for rows that the models have not seen, for every model of a grid. What to compute from them is up to you;
// here it is the root mean squared error.
func ExampleKFoldCv() {
	d := exampleData()
	opts := exampleOptions()
	opts.NumSamples = 200
	grid := []bartmachine.GridPoint{{K: 2, NumTrees: 20}, {K: 2, NumTrees: 50}, {K: 3, NumTrees: 20}, {K: 3, NumTrees: 50}}
	out, err := bartmachine.KFoldCv(context.Background(), d.table(), bartmachine.Values(d.y), opts, grid, bartmachine.Folds{KFolds: 5})
	if err != nil {
		fmt.Println(err)
		return
	}
	for j, point := range grid {
		fmt.Printf("k = %v, %d trees: RMSE %.3f\n", point.K, point.NumTrees, rmse(out.Col(j), d.y))
	}
	// Output:
	// k = 2, 20 trees: RMSE 0.504
	// k = 2, 50 trees: RMSE 0.486
	// k = 3, 20 trees: RMSE 0.526
	// k = 3, 50 trees: RMSE 0.455
}

// Partial dependence: the average prediction when one feature is set to a value in all rows, with its uncertainty.
func ExampleModel_PdPlot() {
	ctx := context.Background()
	d := exampleData()
	model, err := bartmachine.BartMachine(ctx, d.table(), bartmachine.Values(d.y), exampleOptions())
	if err != nil {
		fmt.Println(err)
		return
	}
	defer model.Close()
	values := []float64{0.1, 0.3, 0.5, 0.7, 0.9}
	dependence, err := model.PdPlot(ctx, d.table(), "x3", values, 0.95, false) // true for the figure too
	if err != nil {
		fmt.Println(err)
		return
	}
	for i, v := range values {
		draws := dependence.Averages.Row(i)
		mean := bartmachine.Mean(draws) // as R's pd_plot() averages them, in the order of the draws
		slices.Sort(draws)
		// the 25th and the 975th of 1000 draws
		fmt.Printf("x3 = %.1f: %.2f (%.2f to %.2f)\n", v, mean, draws[24], draws[974])
	}
	// Output:
	// x3 = 0.1: 6.32 (5.66 to 7.03)
	// x3 = 0.3: 4.07 (3.60 to 4.43)
	// x3 = 0.5: 3.20 (3.00 to 3.37)
	// x3 = 0.7: 3.87 (3.50 to 4.22)
	// x3 = 0.9: 6.56 (5.87 to 7.12)
}

// A saved model is a file that bartMachine's packages for all languages read. It predicts the same everywhere.
func ExampleModel_BartMachineSave() {
	ctx := context.Background()
	d := exampleData()
	model, err := bartmachine.BartMachine(ctx, d.table(), bartmachine.Values(d.y), exampleOptions())
	if err != nil {
		fmt.Println(err)
		return
	}
	defer model.Close()
	path := filepath.Join(os.TempDir(), "example.bart")
	defer os.Remove(path)
	if err := model.BartMachineSave(path); err != nil {
		fmt.Println(err)
		return
	}
	loaded, err := bartmachine.BartMachineLoad(path) // a model of any kind
	if err != nil {
		fmt.Println(err)
		return
	}
	defer loaded.Close()
	same := loaded.(*bartmachine.Model)
	before, _ := model.Predict(ctx, newRows())
	after, _ := same.Predict(ctx, newRows())
	fmt.Println(slices.Equal(before, after), same.TrainingColumns())
	// Output:
	// true [{x1 []} {x2 []} {x3 []} {x4 []} {region [east north south]}]
}

// A context ends any call, here a fit that would take very long.
func ExampleBartMachine_context() {
	d := exampleData()
	opts := exampleOptions()
	opts.NumSamples = 1_000_000 // minutes of work; more would first allocate GBs of per-iteration records, which no cancel cuts short
	ctx, cancel := context.WithTimeout(context.Background(), 300*time.Millisecond)
	defer cancel()
	_, err := bartmachine.BartMachine(ctx, d.table(), bartmachine.Values(d.y), opts)
	fmt.Println(errors.Is(err, context.DeadlineExceeded))
	// Output: true
}

// The progress function gets the share of the work that is done. Its error ends the call.
func ExampleOptions_progress() {
	d := exampleData()
	opts := exampleOptions()
	tooLong := errors.New("that takes too long")
	opts.Progress = func(share float64) error {
		if share > 0.25 {
			return tooLong
		}
		return nil
	}
	_, err := bartmachine.BartMachine(context.Background(), d.table(), bartmachine.Values(d.y), opts)
	fmt.Println(err)
	// Output: that takes too long
}

// The models built on the fits: causal effects. A treatment that adds 2 to the response; the summary holds R's estimates of the average effects
// (ATE, ATT, ATC by mean, sd, lower, upper) and PredictCausal gives the individual effects at new rows.
func ExampleBartMachineCausal() {
	d := exampleData()
	treatment, y := make([]float64, 200), make([]float64, 200)
	for i := range y {
		if d.x4[i] > 0.5 {
			treatment[i] = 1
		}
		y[i] = d.y[i] + 2*treatment[i]
	}
	opts := exampleOptions()
	opts.NumChains = 2
	model, err := bartmachine.BartMachineCausal(context.Background(), d.table(), treatment, y, opts, nil)
	if err != nil {
		panic(err)
	}
	defer model.Close()
	summary, _ := model.SummaryValues()
	estimates := summary.Get("estimates").Matrix() // rows ATE, ATT, ATC; columns mean, sd, lower, upper
	ate := estimates.Row(0)
	fmt.Println("estimates:", estimates.Rows, "x", estimates.Cols)
	fmt.Println("ATE near 2:", math.Abs(ate[0]-2) < 0.5, "and inside its interval:", ate[2] < ate[0] && ate[0] < ate[3])
	effects, _ := model.PredictCausal(context.Background(), newRows(), nil, 0.95)
	fmt.Println("draws of the effects:", effects.Get("cate_draws").Dims)
	// Output:
	// estimates: 3 x 4
	// ATE near 2: true and inside its interval: true
	// draws of the effects: [2 1000]
}

// Survival: the hazard grows with x1. PredictSurvival gives the survival curves on a grid of 8 times, a column per new row, and the restricted mean
// survival time; BartMachineHazardRatio compares two groups of rows. BartMachineCompetingRisks and BartMachineRecurrent work in the same way.
func ExampleBartMachineSurvival() {
	d := exampleData()
	part := func(i int, by float64) float64 {
		_, fraction := math.Modf(float64(i+1) * by)
		return fraction
	}
	time, event := make([]float64, 200), make([]int32, 200)
	for i := range time {
		time[i] = -math.Log(1-part(i, 0.3247179572))/math.Exp(2*d.x1[i]) + 0.01
		if part(i, 0.2207440846) < 0.8 {
			event[i] = 1
		}
	}
	opts := exampleOptions()
	opts.NumChains = 2
	w := bartmachine.DefaultWrapperOptions()
	w.NumTimePoints = 8
	model, err := bartmachine.BartMachineSurvival(context.Background(), d.table(), time, event, opts, w)
	if err != nil {
		panic(err)
	}
	defer model.Close()
	curves, _ := model.PredictSurvival(context.Background(), newRows(), math.NaN(), 0.95)
	fmt.Println("times:", len(curves.Values("times")), "survival_mean:", curves.Get("survival_mean").Dims)
	s := curves.Get("survival_mean").Matrix().Col(0)
	fmt.Println("decreasing:", slices.IsSortedFunc(s, func(a, b float64) int { return -cmpFloat(a, b) }))
	ratio, _ := model.BartMachineHazardRatio(context.Background(), newRows(), newRows(), 1, 0.95)
	fmt.Println("hazard ratios:", len(ratio.Values("mean")))
	// Output:
	// times: 8 survival_mean: [8 2]
	// decreasing: true
	// hazard ratios: 9
}

func cmpFloat(a, b float64) int {
	switch {
	case a < b:
		return -1
	case a > b:
		return 1
	}
	return 0
}

// Poisson regression of counts that were collected over different numbers of years; the prediction interval is of a new count over 10 years.
func ExampleBartMachineCount() {
	d := exampleData()
	claims, w := make([]float64, 200), bartmachine.DefaultWrapperOptions()
	w.Exposure = make([]float64, 200)
	for i := range claims {
		w.Exposure[i] = 1 + d.x3[i]
		claims[i] = math.Floor(w.Exposure[i] * math.Exp(2*d.x1[i]))
	}
	opts := exampleOptions()
	opts.NumChains = 2
	model, err := bartmachine.BartMachineCount(context.Background(), d.table(), claims, opts, w)
	if err != nil {
		panic(err)
	}
	newRows := bartmachine.NewTable().Numbers("x1", []float64{0.1, 0.9}).Numbers("x2", []float64{0.5, 0.5}).Numbers("x3", []float64{0.5, 0.5}).
		Numbers("x4", []float64{0.5, 0.5}).Factor("region", []string{"south", "south"})
	p, _ := model.PredictCount(context.Background(), newRows, []float64{10}, 0.95, false)
	mean, lower, upper := p.Values("mean"), p.Values("pi_lower"), p.Values("pi_upper")
	fmt.Println("more claims at x1 = 0.9:", mean[1] > mean[0])
	fmt.Println("whole numbers around the mean:", lower[0] <= mean[0] && mean[0] <= upper[0] && upper[0] == math.Trunc(upper[0]))
	// Output:
	// more claims at x1 = 0.9: true
	// whole numbers around the mean: true
}

// A hurdle model of a response with many zeros, saved and read back with BartMachineLoad, which reads a model file of any kind.
func ExampleBartMachineHurdle() {
	d := exampleData()
	spend := make([]float64, 200)
	for i := range spend {
		if d.x1[i] >= 0.4 {
			spend[i] = math.Exp(d.x2[i] + 0.5)
		}
	}
	opts := exampleOptions()
	opts.NumChains = 2
	model, err := bartmachine.BartMachineHurdle(context.Background(), d.table(), spend, opts, nil)
	if err != nil {
		panic(err)
	}
	newRows := bartmachine.NewTable().Numbers("x1", []float64{0.1, 0.9}).Numbers("x2", []float64{0.5, 0.5}).Numbers("x3", []float64{0.5, 0.5}).
		Numbers("x4", []float64{0.5, 0.5}).Factor("region", []string{"south", "south"})
	p, _ := model.PredictHurdle(context.Background(), newRows, 0.95, nil, false)
	zero := p.Values("prob_zero")
	fmt.Println("more zeros at x1 = 0.1:", zero[0] > zero[1])

	path := filepath.Join(os.TempDir(), "example_hurdle.bart")
	defer os.Remove(path)
	if err := model.BartMachineSave(path); err != nil {
		panic(err)
	}
	loaded, err := bartmachine.BartMachineLoad(path)
	if err != nil {
		panic(err)
	}
	defer loaded.Close()
	fmt.Println("kind:", loaded.Kind())
	_, isWrapper := loaded.(*bartmachine.WrapperModel)
	fmt.Println("a *WrapperModel:", isWrapper)
	// Output:
	// more zeros at x1 = 0.1: true
	// kind: hurdle
	// a *WrapperModel: true
}

// Three or more classes: BartMachineClasses makes a multiclass model, as R's bartMachine() does (the multinomial probit with independent utilities by
// default); BartMachineMulticlass takes MulticlassOptions for the other methods. The file holds the class labels.
func ExampleBartMachineMulticlass() {
	d := exampleData()
	level := make([]string, len(d.y))
	for i, y := range d.y {
		switch {
		case y < 3:
			level[i] = "low"
		case y < 6:
			level[i] = "middle"
		default:
			level[i] = "high"
		}
	}
	opts := exampleOptions()
	opts.NumChains = 2
	any, err := bartmachine.BartMachineClasses(context.Background(), d.table(), level, opts)
	if err != nil {
		panic(err)
	}
	model := any.(*bartmachine.MulticlassModel)
	defer model.Close()
	fmt.Println("kind:", model.Kind(), "classes:", model.ClassLabels())
	p, _ := model.Predict(context.Background(), newRows()) // a row per row, a column per class
	fmt.Println("rows sum to 1:", math.Abs(p.Row(0)[0]+p.Row(0)[1]+p.Row(0)[2]-1) < 1e-9)
	classes, _ := model.PredictClass(context.Background(), newRows())
	fmt.Println("the second row:", classes[1])

	m := bartmachine.DefaultMulticlassOptions()
	m.MulticlassMethod, m.ClassOrder = bartmachine.Sequential, []string{"low", "middle", "high"}
	sequential, err := bartmachine.BartMachineMulticlass(context.Background(), d.table(), level, opts, m)
	if err != nil {
		panic(err)
	}
	defer sequential.Close()
	fmt.Println("order:", sequential.ClassOrder())
	// Output:
	// kind: multiclass_probit_independent classes: [high low middle]
	// rows sum to 1: true
	// the second row: high
	// order: [low middle high]
}

// R's bart_machine_convergence_diagnostics(): R-hat, the effective sample sizes and Geweke's z-scores of sigma^2, of the number of leaves and of f(x)
// at rows of the training data, numbers equal to R's. A model does not keep its training data, so they are given again. The text is R's print().
func ExampleModel_BartMachineConvergenceDiagnostics() {
	ctx := context.Background()
	d := exampleData()
	x := d.table()
	model, err := bartmachine.BartMachine(ctx, x, bartmachine.Values(d.y), exampleOptions())
	if err != nil {
		fmt.Println(err)
		return
	}
	defer model.Close()
	opts := bartmachine.DefaultConvergenceOptions()
	opts.NumRows, opts.MaxRowsShown = 20, 3
	diagnostics, err := model.BartMachineConvergenceDiagnostics(ctx, x, opts)
	if err != nil {
		fmt.Println(err)
		return
	}
	fmt.Print(diagnostics)
	converged, _ := diagnostics.Converged()
	fmt.Printf("converged: %v; largest R-hat of f(x): %.3f\n", converged, slices.Max(diagnostics.Results.Values("rhat")[2:]))
	// Output:
	// bartMachine convergence diagnostics (rank-normalised split R-hat, bulk / tail ESS; Vehtari et al. 2021)
	// 4 chains of 250 post burn-in draws each, all started from stumps
	//   sigsq        R-hat   1.080  ESS bulk      33  ESS tail     424  Geweke max|z|  9.24  <-- R-hat > 1.01  <-- Geweke |z| > 1.96
	//   num_leaves   R-hat   1.242  ESS bulk      13  ESS tail      35  Geweke max|z|  2.27  <-- R-hat > 1.01  <-- Geweke |z| > 1.96
	//   f(x) at 20 training rows (response scale; 4 chains of 250 draws):
	//     R-hat: median 1.277, max 1.814;  ESS bulk: min 6;  ESS tail: min 13
	//     20 of 20 rows with R-hat > 1.01: 64 (1.814), 11 (1.765), 43 (1.580), ...
	//     Geweke max|z|: median 5.43, max 10.19;  20 of 20 rows with |z| > 1.96
	// Geweke z (within each chain, mean of the first 10% vs the last 50% of the draws): 22 of 22 quantities with max|z| > 1.96 (with many chains and quantities some flags occur by chance).
	// WARNING: R-hat > 1.01: the chains do not agree. BART chains mix slowly, and a longer burn-in can predict better or worse:
	//   compare settings by their held-out error (k_fold_cv() or test data), not by R-hat.
	// converged: false; largest R-hat of f(x): 1.814
}

// Is the model any good? The tests of its calibration (a small p-value speaks against it), a posterior predictive check with a function of one's own, and rows
// that are unlike the training data.
func ExampleModel_CheckCalibration() {
	ctx := context.Background()
	d := exampleData()
	x := d.table()
	model, err := bartmachine.BartMachine(ctx, x, bartmachine.Values(d.y), exampleOptions())
	if err != nil {
		fmt.Println(err)
		return
	}
	defer model.Close()
	opts := bartmachine.DefaultCalibrationOptions() // each fold of the training data is predicted by a model of the others; or NewData and NewY
	opts.KFolds, opts.Seed = 3, bartmachine.Seed(1)
	calibration, err := model.CheckCalibration(ctx, x, opts)
	if err != nil {
		fmt.Println(err)
		return
	}
	fmt.Println(calibration.Table.Test, len(calibration.Coverage.Level)) // fmt.Println(calibration) prints what R prints

	own := bartmachine.DefaultPosteriorPredictiveOptions()
	own.Statistics = []bartmachine.Statistic{{Statistic: "mean"}, {Name: "largest", Function: func(y []float64) float64 { return slices.Max(y) }}}
	simulated, _ := model.CheckPosteriorPredictive(ctx, x, own)
	fmt.Println(simulated.Table.Statistic, simulated.Table.NumDraws)

	far := bartmachine.NewTable().Numbers("x1", []float64{0.5, 9}).Numbers("x2", []float64{0.5, 0.5}).Numbers("x3", []float64{0.5, 0.5}).
		Numbers("x4", []float64{0.5, 0.5}).Factor("region", []string{"south", "south"})
	unlike, _ := model.CheckExtrapolation(ctx, x, far, nil)
	fmt.Printf("%q\n", unlike.Table.Outside)
	// Output:
	// [location spread skewness omnibus coverage] 99
	// [mean largest] [1000 1000]
	// ["" "x1"]
}

// A permutation test can stop early, as R's stop_alpha lets it: once so many permuted models fit at least as well as the model that its p-value
// must be above stop_alpha. LinearityTest is R's linearity_test(): a model of the residuals of a linear model, whose fit is better than that of
// its null draws (sign flips of the residuals, not permutations) if the response is not linear in the data.
func ExampleLinearityTest() {
	ctx := context.Background()
	d := exampleData()
	x := d.table()
	opts := exampleOptions()
	opts.NumTrees, opts.NumSamples = 20, 200
	x4, err := bartmachine.CovImportanceTest(ctx, x, bartmachine.Values(d.y), opts, []string{"x4"}, 19, 0.2)
	if err != nil {
		fmt.Println(err)
		return
	}
	fmt.Printf("x4: %d permutations, p = %.2f\n", len(x4.PermutedFits), x4.PValue)
	linearity, err := bartmachine.LinearityTest(ctx, x, d.y, opts, 19, 0)
	if err != nil {
		fmt.Println(err)
		return
	}
	fmt.Printf("linearity: pseudo R^2 of the residuals %.3f, permuted at most %.3f, p = %.2f\n", linearity.Fit, slices.Max(linearity.PermutedFits),
		linearity.PValue)
	// Output:
	// x4: 6 permutations, p = 0.71
	// linearity: pseudo R^2 of the residuals 0.974, permuted at most 0.209, p = 0.05
}

// The functions of R on the nodes of the trees take the training data again, as a model does not keep them: ExtractRawNodeData (R's
// extract_raw_node_data()), GetProjectionWeights (R's get_projection_weights()), Leaves and NodePredictionTrainingDataIndices (R's node_prediction_training_data_indices()).
// DummifyData is R's dummify_data().
func ExampleModel_ExtractRawNodeData() {
	ctx := context.Background()
	d := exampleData()
	x := d.table()
	opts := exampleOptions()
	opts.NumTrees, opts.NumSamples, opts.NumChains = 20, 200, 1
	model, err := bartmachine.BartMachine(ctx, x, bartmachine.Values(d.y), opts)
	if err != nil {
		fmt.Println(err)
		return
	}
	defer model.Close()
	nodes, err := model.ExtractRawNodeData(x, 0)
	if err != nil {
		fmt.Println(err)
		return
	}
	leaves, records := 0, 0.0
	for i, leaf := range nodes.Values("is_leaf") {
		if leaf == 1 {
			leaves++
			records += nodes.Values("num_records")[i]
		}
	}
	fmt.Printf("%v\nthe first sample: %d nodes, %d leaves, which hold the 200 training rows %.0f times\n", nodes.Names(), len(nodes.Values("tree")),
		leaves, records)
	weights, err := model.GetProjectionWeights(ctx, x, nil, newRows())
	if err != nil {
		fmt.Println(err)
		return
	}
	sum := 0.0
	for j := range weights.Cols {
		sum += weights.At(0, j)
	}
	fmt.Printf("weights of the training rows in the prediction at row 1 of the new data: %d, adding up to %.6f\n", weights.Cols, sum)
	names, matrix, err := bartmachine.DummifyData(x, nil)
	if err != nil {
		fmt.Println(err)
		return
	}
	fmt.Println(names, matrix.Rows)
	// Output:
	// [tree node depth is_leaf left split_feature split_value missing_right leaf_value num_records y_avg posterior_mean posterior_variance]
	// the first sample: 92 nodes, 56 leaves, which hold the 200 training rows 4000 times
	// weights of the training rows in the prediction at row 1 of the new data: 200, adding up to 1.000000
	// [x1 x2 x3 x4 region_east region_north region_south] 200
}
