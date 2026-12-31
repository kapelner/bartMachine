// Package bartmachine fits Bayesian additive regression trees (BART): regression and classification with a sum of many small trees, whose
// posterior distribution gives predictions with intervals, the importance of variables and more. It is a thin layer over the C++ engine of the R
// package bartMachine (https://github.com/kapelner/bartMachine); a model with a seed is the same, bit for bit, in every language that the engine
// has a package for.
//
// # What BART is
//
// BART (Chipman, George and McCulloch 2010) models a response as a sum of many small regression trees plus noise. A prior keeps each tree small, and a
// Markov chain Monte Carlo sampler draws sums of trees from their posterior distribution. Each draw is a whole model: their average is the
// prediction and their spread its uncertainty. So BART gives credible intervals for the mean response and prediction intervals for new responses
// without further work, finds interactions and nonlinear effects by itself, and needs little tuning. For two classes the same sum of trees models
// the probability through a probit link.
//
// # Installing
//
//	go get github.com/kapelner/bartMachine/go/v2
//
//	import bartmachine "github.com/kapelner/bartMachine/go/v2"
//
// The package uses cgo and compiles the engine with it, once, which takes a few minutes: you need a C++17 compiler (g++ or clang++) and
// CGO_ENABLED=1, and nothing else. See README.md for linking a library of your own instead (the build tag bart_system).
//
// # The guide
//
// The examples of this package are the guide, and tests: their output is what the code gives. They use 200 rows made without a random number
// generator, whose response depends on x1 and x2 together, on x3 in a curve and on the region, and not on x4.
//
//   - A regression with intervals, and whether the sampler has converged: the package example; R's convergence diagnostics:
//     [Model.BartMachineConvergenceDiagnostics].
//   - Classification: [ClassesOf].
//   - Missing values: Options (MissingValues).
//   - Which variables matter, and tests of them: [CovImportanceTest], [VarSelectionByPermute]; the early stop and the linearity test: [LinearityTest].
//   - The trees and their nodes, and the model matrix: [Model.ExtractRawNodeData].
//   - Cross-validation over a grid: [KFoldCv], [KFoldCvExtended]; tuning by it, on a grid or by a search: [BartMachineCV], [BartMachineMulticlassCV].
//   - R's messages and warnings: Options (Verbose), [FitMessages].
//   - The assumptions about the noise: [Model.CheckAssumptionHomoskedasticity], [Model.CheckAssumptionIndependence], [Model.CheckAssumptionErrorNormality].
//   - The checks of a fitted model: [Model.CheckCalibration], [Model.LogPredictiveDensity], [Model.CheckPosteriorPredictive], [Model.CheckSystematicErrorRegions],
//     [Model.CheckExtrapolation], [WrapperModel.CheckSurvivalPredictions], [WrapperModel.CheckCausalAssumptions].
//   - A model as numbers: [Model.SummaryValues], [Model.Glance], [Model.Tidy]; the effects of a causal model: [WrapperModel.Tidy], [WrapperModel.Augment].
//   - Partial dependence: [Model.PdPlot].
//   - Saving, and sharing models with other languages: [Model.BartMachineSave].
//   - Stopping and progress: BartMachine (Context), Options (Progress).
//   - Building in the background: [BartMachineNoWait], [BartMachineCVNoWait] and the other functions that end in NoWait, [BartMachineBuild], [BuildProgress].
//   - Causal effects, survival, competing risks, recurrent events, hurdle models and counts: [BartMachineCausal], [BartMachineSurvival], [BartMachineHurdle], [BartMachineCount].
//   - A linear part, random intercepts, censored and ordinal responses, unequal noise: [BartMachineExtended], [BartMachineOrdinal].
//   - Bayesian causal forests: [BartMachineBcf].
//   - Three or more classes: [BartMachineMulticlass]; what the features do: [MulticlassModel.PdPlot], [MulticlassModel.InvestigateVarImportance],
//     [CovImportanceTestMulticlass].
//   - Tuning, tests, importance and selection for ordinal responses: [KFoldCvOrdinal], [BartMachineOrdinalCV], [CovImportanceTestOrdinal],
//     [InvestigateVarImportanceOrdinal], [InteractionInvestigatorOrdinal], [VarSelectionByPermuteOrdinal], [VarSelectionByPermuteCvOrdinal],
//     [ExtendedModel.PdPlot].
//
// # The vignette
//
// The counterpart of R's vignette, with its sections, data, settings and seeds and the same numbers, is docs/vignette.md in the module
// (https://github.com/kapelner/bartMachine/blob/master/go/docs/vignette.md), which GitHub shows with its mathematics. Its code is the test
// vignette_test.go, which compares every number it prints with R's: go test -tags vignette -run Vignette -timeout 0 .
//
// # Data
//
// A [Table] has columns with names: numbers, of which NaN is a missing value, and factors, whose levels are the different values in the order of
// their bytes. The numbers are not copied. New data are matched to the training data by the names of the columns, in any order; other columns are
// ignored. A level that the training data did not have is none of the known levels; it is not a missing value.
//
// A [Response] is numbers ([Values]) for regression or one of two classes per row ([Classes], [ClassesOf]) for classification.
//
// # Options
//
// [DefaultOptions] asks the engine for its defaults; change the fields you need. With a Seed and NumChains a model is the same on every machine and
// for every number of threads; without NumChains there is a chain per thread.
//
// # Contexts, goroutines and memory
//
// Every function that can take long has a context. When it is done, the call returns its error within about 0.1 seconds. A [Model] may be used by
// several goroutines at once. Its memory belongs to C: Close frees it, and so does the garbage collector some time after the last use. A call into the
// engine stays on its operating-system thread until it has read the engine's error, so errors of different goroutines do not mix.
//
// The engine has threads of its own (OpenMP), Options.NumThreads of them; they are not goroutines and GOMAXPROCS does not limit them.
//
// # Saving
//
// [Model.BartMachineSave] writes the engine's own format, which the packages for all languages read (R: bart_machine_import()). The file has the names of the
// two classes of a classification model, but neither the training data nor the record of the sampler, which PlotConvergenceDiagnostics needs. A Model is also an encoding.BinaryMarshaler.
//
// [Model.BartMachineSave] writes version 2 of the model file (compact trees), or for a classification version 3; [Model.SaveVersion] with version 1 writes the layout
// of bartMachine 2.2, for programs that read only that, without names of classes (give them to [Model.SetClasses]). [BartMachineLoad] reads all of them; it reads a model file of any kind, as [KindOfFile] tells it, and returns a *Model or a
// *WrapperModel.
//
// # Indexing
//
// Every index the package takes or returns counts from 0, as Go does: samples, trees, nodes (0 is the root), features, leaves, the folds of
// [Folds], the rows and chains of [Model.BartMachineConvergenceDiagnostics], and record_time of the person-time records of [WrapperModel.FitResults] and
// [WrapperModel.PredictRecurrent] (the position in the grid of times). The depth of a node is a count, 0 at the root. R's printed text of the
// convergence diagnostics numbers rows from 1, as R does.
//
// # Models built on the fits
//
// The models of R's bart_machine_causal(), bart_machine_survival(), bart_machine_competing_risks(), bart_machine_recurrent(),
// bart_machine_hurdle() and bart_machine_count() are [BartMachineCausal], [BartMachineSurvival], [BartMachineCompetingRisks], [BartMachineRecurrent], [BartMachineHurdle] and [BartMachineCount]. Each takes the covariates as a
// [Table], its responses, the [Options] of every forest it builds and [WrapperOptions] for what is its own, and gives a [WrapperModel]. Its
// results are [Results]: named arrays, column-major, with their dimensions, by R's names (SummaryValues for what R's print() and $estimates show,
// FitResults for what only fitting gives, PredictCausal, PredictSurvival, BartMachineHazardRatio, PredictRecurrent, PredictHurdle and PredictCount for predictions). A WrapperModel is saved as
// version 3 of the model file, which R's bart_machine_save() also writes and bart_machine_load() reads.
//
// # Three or more classes
//
// [BartMachineClasses] makes a classification [Model] of two class labels and a [MulticlassModel] of more, as R's bartMachine() does; [BartMachineMulticlass]
// takes [MulticlassOptions]: the method (the multinomial probit with independent utilities by default, as in R; with correlated utilities; or
// sequential binary models) and its settings. Probabilities, their draws and intervals, the in-sample errors and, for the probit, the covariances
// come from the engine. The file (version 3) holds the class labels, so a loaded model has them; [BartMachineLoad] gives a *MulticlassModel for it.
//
// # Plots
//
// Go has no screen to plot on, so the plots of the R package come as images: the Plot functions return a [Figure], whose Image method gives an
// *image.NRGBA to save with image/png or to draw on.
//
// # Citing
//
// Kapelner, A. and Bleich, J. (2016). bartMachine: Machine Learning with Bayesian Additive Regression Trees. Journal of Statistical Software, 70(4),
// 1-40. doi:10.18637/jss.v070.i04
package bartmachine
