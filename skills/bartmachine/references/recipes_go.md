# bartMachine recipes in Go (the module `github.com/kapelner/bartMachine/go/v2`, 2.4.0)

The module runs the engine of R's bartMachine: for the same data, options and seed it gives R's numbers bit for bit, and its model files are
those of R's `bart_machine_save()`. Names follow `bindings/LANGUAGES.md`: R's statistical names as fields of `Options`, and `NumThreads` there
instead of `set_bart_machine_num_cores()`. Every index is from 0. Functions that take long take a `context.Context`, which can stop them. Every block
below is run, in order, by `scripts/dev/run test-lang go`, as one program: the first block stands before `func main()`, and the others are in it.

## 0. Setup and example data

```go
package main

import (
	"context"
	"fmt"
	"log"
	"math"
	"math/rand/v2"
	"os"
	"path/filepath"
	"slices"
	"time"

	"github.com/kapelner/bartMachine/go/v2"
)

// must ends the program at an error, to keep the recipes short.
func must[T any](value T, err error) T {
	if err != nil {
		log.Fatal(err)
	}
	return value
}

func check(ok bool) {
	if !ok {
		log.Fatal("a recipe is wrong")
	}
}
```

```go
ctx, rng, n := context.Background(), rand.New(rand.NewPCG(1, 1)), 200
x1, x2, x3, g, y := make([]float64, n), make([]float64, n), make([]float64, n), make([]string, n), make([]float64, n)
for i := range n {
	x1[i], x2[i], x3[i], g[i] = rng.Float64(), rng.Float64(), rng.Float64(), []string{"a", "b", "c"}[rng.IntN(3)]
	y[i] = 10*math.Sin(math.Pi*x1[i]*x2[i]) + 20*(x3[i]-0.5)*(x3[i]-0.5) + rng.NormFloat64()
}
table := func(from, to int) *bartmachine.Table {
	return bartmachine.NewTable().Numbers("x1", x1[from:to]).Numbers("x2", x2[from:to]).Numbers("x3", x3[from:to]).Factor("g", g[from:to])
}
all, train, test, yTrain, yTest := table(0, n), table(0, 150), table(150, n), bartmachine.Values(y[:150]), y[150:]
```

## 1. Regression: fit, predict, intervals

```go
opts := bartmachine.DefaultOptions() // 50 trees, 250 burn-in, 1000 samples
opts.Seed, opts.NumChains = bartmachine.Seed(1), 2
fit := must(bartmachine.BartMachine(ctx, train, yTrain, opts))
fmt.Println(must(fit.Summary())) // R's print(), line for line
yHat := must(fit.Predict(ctx, test))
ci := must(fit.CalcCredibleIntervals(ctx, test, 0.95))   // the interval of f(x) per row
pi := must(fit.CalcPredictionIntervals(ctx, test, 0.95, 0)) // the interval of a new y
for i := range ci {
	check(pi[i].Lower <= ci[i].Lower && ci[i].Upper <= pi[i].Upper)
}
tested := must(fit.BartPredictForTestData(ctx, test, bartmachine.Values(yTest), 0.5)) // the predictions with their errors
fmt.Println("test RMSE", tested.RegressionErrors.RMSE)
check(slices.Equal(tested.YHat, yHat))
```

## 2. Classification

```go
label, level := make([]string, n), make([]string, n)
for i := range n {
	label[i] = "low"
	if x1[i]+0.2*rng.NormFloat64() > 0.5 {
		label[i] = "high"
	}
	level[i] = []string{"low", "mid", "high"}[int(3*x1[i])]
}
classifier := must(bartmachine.BartMachine(ctx, train, bartmachine.ClassesOf(label[:150], "high"), opts)) // predicts the probability of "high"
for _, p := range must(classifier.Predict(ctx, test)) {
	check(0 <= p && p <= 1)
}
fmt.Println(must(classifier.PredictClass(ctx, test, 0.5)))
// more than two classes: a multiclass model, rows x classes of probabilities, probit (Logit in MulticlassOptions: logistic)
multi := must(bartmachine.BartMachineMulticlass(ctx, train, level[:150], opts, nil))
fmt.Println(multi.ClassLabels(), must(multi.Predict(ctx, test)).Row(0))
used := must(multi.InvestigateVarImportance(bartmachine.CountSplits)) // used.Mean: the share of the splits by feature, used.ByForest: by forest (class) and feature
levels := []float64{0.2, 0.5, 0.8}
dependence := must(multi.PdPlot(ctx, train, "x1", levels, 0.95, true)) // Averages: values x draws x classes; Figure: a panel per class
check(len(must(dependence.Figure.PNG(700, 900, 1))) > 0 && len(used.Mean) == len(used.Features))
ofX1 := must(bartmachine.CovImportanceTestMulticlass(ctx, train, level[:150], opts, nil, []string{"x1"}, 9)) // the fits are Brier scores
check(ofX1.PValue <= 1)
```

## 3. Tuning by cross-validation

```go
grid := []bartmachine.GridPoint{{NumTrees: 20, K: 2}, {NumTrees: 20, K: 3}, {NumTrees: 50, K: 2}, {NumTrees: 50, K: 3}}
cv := must(bartmachine.KFoldCv(ctx, train, yTrain, opts, grid, bartmachine.Folds{KFolds: 5}))
best := cv.Points[cv.Best] // the smallest RMSE of the out-of-fold predictions
fmt.Println(cv.OOSError, "best", best)
bestOpts := *opts
bestOpts.NumTrees, bestOpts.K = best.NumTrees, best.K
fmt.Println(must(bartmachine.BartMachine(ctx, train, yTrain, &bestOpts)))
```

R's `bartMachineCV()` does both steps, and can search between the values instead of trying them all:

```go
settings := bartmachine.DefaultCVOptions()
settings.NumTreesCVs, settings.KCVs, settings.NuQCVs, settings.Folds.KFolds = []int{20, 50}, []float64{2, 3}, [][2]float64{{3, 0.9}}, 3
tuned := must(bartmachine.BartMachineCV(ctx, train, yTrain, opts, settings))
fmt.Println(tuned.CVStats) // the settings tried, best first
check(float64(tuned.Model.NumTrees()) == tuned.CVStats.Values("num_trees")[0]) // tuned.Model is a model of all rows, like any other
settings.Search, settings.SearchBudget = bartmachine.RandomSearch, 4            // also HalvingSearch and BayesoptSearch
fmt.Println(must(bartmachine.BartMachineCV(ctx, train, yTrain, opts, settings)).CVTrials)
```

## 4. Which predictors matter

```go
few := *opts
few.NumTrees = 20
importance := must(bartmachine.InvestigateVarImportance(ctx, train, yTrain, &few, 5, 20, bartmachine.CountSplits)) // R's investigate_var_importance
mean, _ := importance.MeanSD()
fmt.Println(importance.Features, mean)
selection := bartmachine.DefaultSelection()
selection.NumPermutations, selection.NumReplicates = 20, 5
fmt.Println("selected (local rule):", must(bartmachine.VarSelectionByPermute(ctx, train, yTrain, opts, selection)).Local)
fmt.Println("p-value for x3:", must(bartmachine.CovImportanceTest(ctx, train, yTrain, opts, []string{"x3"}, 20, 0)).PValue) // R's cov_importance_test
```

Which of the three rules to trust, by cross-validation; the share of trees (not splits) that use a feature; the sparse prior's split probabilities:

```go
selectionCV := bartmachine.DefaultSelectionCV()
selectionCV.Folds.KFolds, selectionCV.NumReplicates, selectionCV.NumPermutations = 3, 2, 20
chosen := must(bartmachine.VarSelectionByPermuteCv(ctx, train, yTrain, opts, selectionCV))
fmt.Println(chosen.BestMethod, chosen.ImportantVarsCV) // R's var_selection_by_permute_cv
fmt.Println(fit.FeatureNames(), must(fit.GetVarPropsOverChain(bartmachine.CountTrees)), must(fit.SplitProbabilities()))
```

## 5. Convergence

```go
chains := *opts
chains.NumChains = 4
fitChains := must(bartmachine.BartMachine(ctx, train, yTrain, &chains))
// R's summary(): the largest R-hat of f(x), often above 1.01, and the held-out error, which decides
fmt.Println(must(fitChains.Summary(bartmachine.HeldOutData{NewData: test, NewY: yTest})))
fmt.Println(must(fitChains.BartMachineConvergenceDiagnostics(ctx, train, nil))) // R's text; a model of three or more classes has it too
check(must(fitChains.PlotConvergenceDiagnostics()).Sigsqs != nil) // and MhAcceptance, NumNodes, TreeDepths
fmt.Printf("%+v\n", *must(fitChains.Glance())) // size, fit and convergence; SummaryValues has R's summary() list
constant := bartmachine.DefaultHomoskedasticityOptions()
constant.NumPermutations, constant.Seed = 19, bartmachine.Seed(1)
fmt.Println(must(fitChains.CheckAssumptionHomoskedasticity(ctx, train, constant)).Tests) // small p-values: ExtendedOptions.Heteroskedastic
along := bartmachine.DefaultIndependenceOptions()
along.Order, along.Tests = make([]float64, train.NumRows()), []string{"ljung_box", "durbin_watson"} // rows in time; also Groups and Coordinates
for i := range along.Order {
	along.Order[i] = float64(i)
}
fmt.Println(must(fitChains.CheckAssumptionIndependence(ctx, along)).Tests)
check(must(fitChains.CheckAssumptionErrorNormality(nil)).Test("shapiro_wilk").PValue <= 1)
```

## 6. Partial dependence

```go
values := []float64{0.1, 0.3, 0.5, 0.7, 0.9}
dependenceOnX1 := must(fit.PdPlot(ctx, train, "x1", values, 0.95, true)) // Averages: values x NumSamples; Figure: R's plot
means := must(bartmachine.Reduce(dependenceOnX1.Averages, true, true, false))    // the mean of every row
check(len(means) == len(values) && len(must(dependenceOnX1.Figure.PNG(600, 450, 1))) > 0)
```

## 7. R's messages and warnings

```go
few.Verbose = true
talking := must(bartmachine.BartMachine(ctx, train, yTrain, &few)) // prints what R prints before the sampler starts
extra := table(150, n).Numbers("extra", make([]float64, 50))
must(talking.Predict(ctx, extra)) // warns: "extra" was not in the training data and is ignored
talking.SetVerbose(false)
check(must(talking.NewDataWarning(extra)) != "") // the warning as a text
```

## 8. Saving and loading (the file R and every other language reads)

```go
path := filepath.Join(os.TempDir(), fmt.Sprintf("recipes_%d.bart", os.Getpid()))
defer os.Remove(path)
if err := fit.BartMachineSave(path); err != nil { // in R: bart_machine_load(path)
	log.Fatal(err)
}
check(slices.Equal(must(must(bartmachine.BartMachineLoad(path)).(*bartmachine.Model).Predict(ctx, test)), yHat))
fit.Close() // frees the memory now; else the garbage collector does
```

## 9. Causal effects of a binary treatment

```go
z, yObs := make([]float64, n), slices.Clone(y)
for i := range n {
	if rng.Float64() < 1/(1+math.Exp(-3*(x1[i]-0.5))) { // treatment, more likely when x1 is large
		z[i] = 1
		yObs[i] += 1 + 2*x2[i] // the effect, on average 2
	}
}
causal := must(bartmachine.BartMachineCausal(ctx, all, z, yObs, opts, nil))
fmt.Println(must(causal.SummaryValues()).Get("estimates").Matrix()) // ATE, ATT, ATC by mean, sd, lower, upper
check(len(must(causal.PredictCausal(ctx, test, nil, 0.95)).Values("cate_mean")) == 50)
```

## 10. Survival, competing risks and recurrent events

```go
obsTime, event, cause := make([]float64, n), make([]int32, n), make([]int32, n)
endTime, eventTimes := make([]float64, n), make([][]float64, n)
for i := range n {
	time, censor := max(1, math.Ceil(rng.ExpFloat64()/math.Exp(x1[i]-2)*10)), float64(5+rng.IntN(55))
	obsTime[i] = min(time, censor)
	if time <= censor {
		event[i], cause[i] = 1, 1
		if x2[i] <= 0.5 {
			cause[i] = 2
		}
	}
	endTime[i] = float64(10 + rng.IntN(20))
	for t := 1.0; t <= endTime[i]; t++ {
		if rng.Float64() < 0.05+0.2*x1[i] {
			eventTimes[i] = append(eventTimes[i], t)
		}
	}
}
times := bartmachine.DefaultWrapperOptions()
times.NumTimePoints = 15
survival := must(bartmachine.BartMachineSurvival(ctx, all, obsTime, event, opts, times))
fmt.Println(must(survival.PredictSurvival(ctx, test, math.NaN(), 0.95)).Names()) // survival_mean (times x rows), rmst_mean, median_estimate, ...
ratio := must(survival.BartMachineHazardRatio(ctx, table(150, 175), table(175, 200), 1, 0.95)).Values("mean")
fmt.Println("hazard ratio of two groups of rows:", ratio[len(ratio)-1])
risks := must(bartmachine.BartMachineCompetingRisks(ctx, all, obsTime, cause, opts, times))
check(risks.Kind() == bartmachine.KindCompetingRisks)
recurrent := must(bartmachine.BartMachineRecurrent(ctx, all, eventTimes, endTime, opts, nil))
expected := must(recurrent.PredictRecurrent(ctx, test, eventTimes[150:], endTime[150:], 0.95)) // new rows need their histories
check(len(expected.Values("expected_mean")) == 50)
```

## 11. Zeros and positive values: hurdle models

```go
amount := make([]float64, n)
for i := range n {
	if rng.Float64() < 1/(1+math.Exp(2-4*x1[i])) {
		amount[i] = math.Exp(1 + x2[i] + 0.5*rng.NormFloat64())
	}
}
hurdle := must(bartmachine.BartMachineHurdle(ctx, train, amount[:150], opts, nil))
prediction := must(hurdle.PredictHurdle(ctx, test, 0.95, nil, false)) // E(y | x) with intervals, prob_zero, the positive mean
check(len(prediction.Values("prob_zero")) == 50)
```

## 12. Linear parts, groups, censored and ordinal responses, unequal noise

```go
parts := bartmachine.DefaultExtendedOptions() // R's arguments linear_covariates, random_intercepts, ...
parts.LinearCovariates, parts.RandomIntercepts = []string{"x3"}, "g"
mixed := must(bartmachine.BartMachineExtended(ctx, train, yTrain, opts, parts))
check(len(must(mixed.Predict(ctx, test, 0.95, false)).Values("mean")) == 50) // also lower, upper, prediction_lower, prediction_upper, sd_mean
fmt.Println("the draws of the slope of x3:", must(mixed.GetLinearPart()).Values("beta")[:5])
logTime, lost := make([]float64, n), bartmachine.DefaultExtendedOptions() // censored responses: an accelerated failure time model
lost.Censored = make([]bool, n)
for i := range n {
	logTime[i], lost.Censored[i] = math.Log(obsTime[i]), event[i] == 0
}
aft := must(bartmachine.BartMachineExtended(ctx, all, bartmachine.Values(logTime), opts, lost))
fmt.Println(must(aft.BartMachineAftSurvival(ctx, test, []float64{1, 5, 10}, nil)).Values("average_survival_mean"))
ordinal := must(bartmachine.BartMachineOrdinal(ctx, train, level[:150], []string{"low", "mid", "high"}, opts, nil)) // the levels from the lowest
fmt.Println(must(ordinal.PredictClass(ctx, test, 0.5)))
unequal := bartmachine.DefaultExtendedOptions() // noise whose standard deviation depends on the predictors
unequal.Heteroskedastic = true
sd := must(must(bartmachine.BartMachineExtended(ctx, train, yTrain, opts, unequal)).BartMachineGetSdPosterior(ctx, test)) // rows x draws
check(sd.Rows == 50)
ofQuantile := *opts // the 0.9 quantile of y instead of its mean; K is 5 by default here
ofQuantile.Quantile = 0.9
q90 := must(bartmachine.BartMachineExtended(ctx, train, yTrain, &ofQuantile, nil))
check(must(q90.BartPredictForTestData(ctx, test, bartmachine.Values(yTest))).CheckLoss > 0) // instead of the RMSE; no prediction intervals
free := *opts // errors of any distribution, the same at every x
free.NonparametricErrors = true
density := must(must(bartmachine.BartMachineExtended(ctx, train, yTrain, &free, nil)).GetErrorDensity(ctx, nil, 0.95))
check(len(density.Values("density")) == 201) // at Values("grid"); the prediction intervals are of the same mixture
```

## 13. Bayesian causal forests

```go
mu := bartmachine.DefaultBCFModelOptions() // more trees and a longer burn-in than DefaultOptions; the effect has trees of its own
mu.NumTrees, mu.NumBurnIn, mu.Seed = 50, 250, bartmachine.Seed(1)
forest := must(bartmachine.BartMachineBcf(ctx, all, z, yObs, mu, nil)) // R's bart_machine_bcf
fmt.Println(must(forest.Summary()), must(forest.SummaryValues()).Get("estimates").Matrix()) // ATE, ATT, ATC by mean, sd, lower, upper
check(len(must(forest.BcfEffects(ctx, test, nil, 0.95)).Values("cate_mean")) == 50)
```

## 14. Counts: Poisson and negative binomial models

```go
years, claims := make([]float64, n), make([]float64, n) // the exposure of each row: the time, or the population, that its count is of
for i := range n {
	years[i] = 1 + 3*rng.Float64()
	claims[i] = math.Floor(years[i]*math.Exp(x1[i]+x2[i]) + rng.Float64())
}
own := bartmachine.DefaultWrapperOptions()
own.Family, own.Exposure = bartmachine.NegativeBinomial, years[:150]
counts := must(bartmachine.BartMachineCount(ctx, train, claims[:150], opts, own))
ofTen := must(counts.PredictCount(ctx, test, []float64{10}, 0.95, false)) // of a new count over 10 years: mean, lower, upper, pi_lower, ...
check(ofTen.Values("mean")[0] <= ofTen.Values("pi_upper")[0])
```

## 15. Is the model any good? R's checks of a fitted model

```go
ofNew := bartmachine.DefaultCalibrationOptions() // without new data: cross-validation
ofNew.NewData, ofNew.NewY = test, yTest
calibration := must(fitChains.CheckCalibration(ctx, train, ofNew)) // a model that is open: section 5
fmt.Println(calibration) // R's text; small p-values: the prediction intervals are wrong
densityOfNew := bartmachine.DefaultLogPredictiveDensityOptions()
densityOfNew.NewData, densityOfNew.NewY = test, yTest
fmt.Println(must(fitChains.LogPredictiveDensity(ctx, train, densityOfNew))) // to compare models: larger is better
ownStatistics := bartmachine.DefaultPosteriorPredictiveOptions()
ownStatistics.Statistics = []bartmachine.Statistic{{Statistic: "mean"}, {Name: "largest", Function: func(y []float64) float64 { return slices.Max(y) }}}
fmt.Println(must(fitChains.CheckPosteriorPredictive(ctx, train, ownStatistics)))
where := bartmachine.DefaultSystematicErrorRegionsOptions()
where.NewData, where.NewY = test, yTest
fmt.Println(must(fitChains.CheckSystematicErrorRegions(ctx, train, where)))
fmt.Println(must(fitChains.CheckExtrapolation(ctx, train, test, nil)).Table.Dissimilarity) // Flagged: rows unlike the training data
events := bartmachine.DefaultSurvivalPredictionsOptions()
events.NewData, events.NewTime, events.NewEvent = all, obsTime, event // better: data not used for the fit
fmt.Println(must(survival.CheckSurvivalPredictions(ctx, all, events)))
assumptions := bartmachine.DefaultCausalAssumptionsOptions()
assumptions.Propensity = "model"
ofEffects := must(causal.CheckCausalAssumptions(ctx, all, assumptions))
fmt.Println(ofEffects) // overlap, balance, sensitivity to an unobserved confounder
check(calibration.Figure != nil && ofEffects.Figures.Balance != nil) // R's plots, as Figure
```

## 16. Building in the background: progress, and stopping early

For a fit of minutes or hours: `BartMachineNoWait` gives a build at once, threads of the engine work on it, and your program goes on. The model is the one that waiting
gives. After `BartMachineStop` it has the draws made until then, as a shorter run with the same seed; stopped in the burn-in there is none, and `BartMachineWait` fails.
The other functions that build a model have such a function too. Here 1,000,000 draws are asked for, and the build is stopped once there are 1,000.

```go
many := *opts
many.NumSamples = 1_000_000
build := must(bartmachine.BartMachineNoWait(train, yTrain, &many))
for must(build.BartMachineProgressWith(false)).NumSamplesCompleted < 1000 { // false: without the convergence, which takes longer
	time.Sleep(10 * time.Millisecond) // or other work
}
fmt.Println(build) // how far it is, as text
soFar := must(build.BartMachineProgress()) // also TimeRemainingEstimate (minutes), Convergence (R-hat so far), Done
fmt.Println(soFar.Progress, soFar.SamplingError)
if err := build.BartMachineStop(); err != nil { // enough; leave it out for all draws
	log.Fatal(err)
}
early := must(build.BartMachineWait(ctx)) // waits for the end, and gives the model
check(early.NumSamples() > 0 && early.NumSamples() < many.NumSamples && len(must(early.Predict(ctx, test))) == len(yTest))
```
