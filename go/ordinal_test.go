package bartmachine

// What is done with many models of an ordinal response, and the partial dependence of one, against bindings/reference/ordinal (what R gives,
// make_ordinal_reference.R): every number with ==, whatever the number of threads

import (
	"context"
	"errors"
	"slices"
	"strings"
	"testing"
)

var ordinalLevels = []string{"low", "mid", "high"}

func ordinalResponse(y []float64) []string {
	labels := make([]string, len(y))
	for i, v := range y {
		labels[i] = "high"
		if v <= 0.8 {
			labels[i] = "low"
		} else if v <= 1.6 {
			labels[i] = "mid"
		}
	}
	return labels
}

func ordinalAdditions(name string) *ExtendedOptions {
	e := DefaultExtendedOptions()
	switch name {
	case "mixed":
		e.LinearCovariates, e.RandomIntercepts = []string{"x2"}, "g"
	case "cloglog":
		e.OrdinalLink = CloglogLink
	}
	return e
}

// ordinalTuning are the settings of the reference cv, cv_more, random, halving, bayesopt, cv_flags or cv_random (that of the messages).
func ordinalTuning(name, what string) *CVOptions {
	cv := DefaultCVOptions()
	cv.NumTreesCVs, cv.Folds = []int{5, 10}, Folds{KFolds: 3}
	if name != "cloglog" {
		cv.KCVs = []float64{1, 2}
	}
	if what == "cv_more" || what == "cv_random" {
		cv.AlphaCVs, cv.NumCutsCVs = []float64{0.95, 0.5}, []int{0, 20}
	}
	switch what {
	case "cv_more":
		cv.CVChainShare, cv.LossFunction = 0.5, LogLoss
	case "cv_random":
		cv.Search, cv.SearchBudget = RandomSearch, 3
	case "cv_flags":
		cv.SparseCVs = []bool{true, false}
		if name != "cloglog" {
			cv.SampleKCVs = []bool{false, true}
		}
	case "random":
		cv.Search, cv.SearchBudget = RandomSearch, 4
	case "halving":
		cv.Search, cv.SearchBudget = HalvingSearch, 4
	case "bayesopt":
		cv.Search, cv.SearchBudget = BayesoptSearch, 4
	}
	return cv
}

func TestOrdinalFunctionsAreRs(t *testing.T) {
	_, d := readColumns(t, "wrappers", "data.csv")
	x, nine, y := firstOf(t, d, len(d["y"])), firstOf(t, d, 9), ordinalResponse(floats(t, d["y"]))
	levels := ordinalLevels
	must := func(err error) {
		t.Helper()
		if err != nil {
			t.Fatal(err)
		}
	}
	from1 := func(folds []int32) []float64 {
		out := make([]float64, len(folds))
		for i, f := range folds {
			out[i] = float64(f) + 1
		}
		return out
	}
	for _, name := range []string{"plain", "mixed", "cloglog"} {
		t.Run(name, func(t *testing.T) {
			names, values := referenceLines(t, "ordinal", name+".txt")
			want := &studyReference{t: t, names: names, values: values, compared: map[string]bool{}}
			e := ordinalAdditions(name)

			for _, threads := range []int{1, 2} {
				r, err := KFoldCvOrdinal(background, x, y, levels, smallExtended(threads), e, nil, Folds{KFolds: 3}, DefaultLoss)
				must(err)
				want.same("k_fold.phat", r.Probabilities[0].Data...)
				predicted := make([]float64, len(y))
				for i, level := range r.Predicted.Data {
					predicted[i] = float64(level)
				}
				want.same("k_fold.y_hat", predicted...)
				want.same("k_fold.folds", from1(r.Folds)...)
				want.same("k_fold.confusion_matrix", r.ConfusionMatrices[0].Data...)
				want.same("k_fold.misclassification_error", r.MisclassificationError...)
				want.same("k_fold.ranked_probability_score", r.RankedProbabilityScore...)
				want.same("k_fold.brier_score", r.BrierScore...)
				want.same("k_fold.log_loss", r.LogLoss...)
				if !slices.Equal(r.OOSError, r.RankedProbabilityScore) || r.Best != 0 {
					t.Error(r.OOSError, r.Best)
				}
			}
			r, err := KFoldCvOrdinal(background, x, y, levels, smallExtended(2), e, []GridPoint{{NumTrees: 5}, {NumTrees: 10}}, Folds{KFolds: 3}, LogLoss)
			must(err)
			want.same("k_fold.phat", r.Probabilities[1].Data...)
			if !slices.Equal(r.OOSError, r.LogLoss) {
				t.Error(r.OOSError, r.LogLoss)
			}

			for _, what := range []string{"cv", "cv_more", "random", "halving", "bayesopt", "cv_flags"} {
				fit, err := BartMachineOrdinalCV(background, x, y, levels, smallExtended(2), e, ordinalTuning(name, what))
				must(err)
				p, err := fit.Model.Predict(background, nine, 0.95, false)
				must(err)
				want.same(what+".prediction", p.Values("class_probs")...)
				want.same(what+".folds", from1(fit.Folds)...)
				want.sameResults(what+".", fit.CVStats)
				want.sameResults(what+".trial_", fit.CVTrials)
				if fit.Model.Kind() != KindOrdinal || (fit.CVTrials == nil) != strings.HasPrefix(what, "cv") {
					t.Error(what, fit.Model.Kind(), fit.CVTrials.Names())
				}
			}
			for _, what := range []string{"cv", "cv_random", "cv_flags"} {
				out, warnings := said(t, func() error {
					o := smallExtended(2)
					o.Verbose = true
					_, err := BartMachineOrdinalCV(background, x, y, levels, o, e, ordinalTuning(name, what))
					return err
				})
				var lines []string
				for line := range strings.Lines(out) {
					if strings.HasPrefix(line, "  bartMachine CV") {
						lines = append(lines, line)
					}
				}
				if text := strings.Join(lines, ""); strings.TrimRight(text, "\n") != ordinalTexts(t)[name+"."+what] || warnings != "" {
					t.Errorf("%s: %s%s", what, text, warnings)
				}
			}

			type covariateTest struct {
				what         string
				covariates   []string
				permutations int
				stopAlpha    float64
			}
			tests := []covariateTest{{"x1", []string{"x1"}, 5, 0}, {"all", nil, 5, 0}, {"stop", []string{"x1", "x2"}, 19, 0.15}}
			if name == "mixed" {
				tests[2].covariates = []string{"x1"}
				tests = append(tests, covariateTest{"linear", []string{"x2"}, 5, 0}, covariateTest{"groups", []string{"g"}, 5, 0})
			}
			for _, c := range tests {
				for _, threads := range []int{1, 2} {
					test, err := CovImportanceTestOrdinal(background, x, y, levels, smallExtended(threads), e, c.covariates, c.permutations, c.stopAlpha)
					must(err)
					want.same("test_"+c.what+".fit", test.Fit)
					want.same("test_"+c.what+".permuted_fits", test.PermutedFits...)
					want.same("test_"+c.what+".p_value", test.PValue)
					_, err = test.PlotOrdinal("bartMachine test for covariate importance")
					must(err)
				}
			}

			model, err := BartMachineOrdinal(background, x, y, levels, smallExtended(2), e)
			must(err)
			for what, j := range map[string]string{"pd": "x1", "pd_linear": "x2"} {
				at, known := want.values[what+".values"]
				if !known {
					continue
				}
				pd, err := model.PdPlot(background, x, j, at, 0.95, true)
				must(err)
				want.same(what+".values", pd.Values...)
				want.same(what+".averages", pd.Averages.Values...)
				want.same(what+".latent", pd.Latent.Data...)
				if !slices.Equal(pd.Averages.Dims, []int{len(at), 100, 3}) || pd.Figure == nil {
					t.Error(pd.Averages.Dims, pd.Figure)
				}
				if pd, err = model.PdPlot(background, x, j, at[:1], 0.95, false); err != nil || pd.Figure != nil {
					t.Error(pd, err)
				}
			}
			_, err = model.PdPlot(background, x, "g", []float64{0.5}, 0.95, false)
			wantError(t, err, "no feature")
			model.Close()
			if _, err = model.PdPlot(background, x, "x1", []float64{0.5}, 0.95, false); !errors.Is(err, ErrClosed) {
				t.Error(err)
			}

			features := []string{"x1", "x2", "g_a", "g_b", "g_c"}
			if name == "mixed" {
				features = features[:1]
			}
			for what, countType := range map[string]CountType{"inclusion": CountSplits, "inclusion_trees": CountTrees} {
				r, err := InvestigateVarImportanceOrdinal(background, x, y, levels, smallExtended(2), e, 3, 5, countType)
				must(err)
				want.same(what, r.Shares.Data...)
				if !slices.Equal(r.Features, features) {
					t.Error(r.Features)
				}
			}
			pairs, err := InteractionInvestigatorOrdinal(background, x, y, levels, smallExtended(2), e, 3, 5)
			must(err)
			want.same("interactions.mean", pairs.Mean.Data...)
			want.same("interactions.sd", pairs.SD.Data...)

			selection := DefaultSelection()
			selection.NumReplicates, selection.NumPermutations, selection.NumTrees = 2, 19, 5
			chosen, err := VarSelectionByPermuteOrdinal(background, x, y, levels, smallExtended(2), e, selection)
			must(err)
			want.same("select.inclusion", chosen.Inclusion...)
			var rules []float64
			for _, rule := range [][]string{chosen.Local, chosen.GlobalMax, chosen.GlobalSE} {
				for _, f := range features {
					if slices.Contains(rule, f) {
						rules = append(rules, 1)
					} else {
						rules = append(rules, 0)
					}
				}
			}
			want.same("select.chosen", rules...)
			_, err = chosen.Plot(len(features))
			must(err)
			byCV := DefaultSelectionCV()
			byCV.Folds, byCV.NumReplicates, byCV.NumPermutations, byCV.NumTrees, byCV.NumTreesFinal = Folds{KFolds: 3}, 2, 19, 5, 10
			best, err := VarSelectionByPermuteCvOrdinal(background, x, y, levels, smallExtended(2), e, byCV)
			must(err)
			want.same("selection.error_by_method", best.ErrorByMethod.Data...)
			want.same("selection.best_method", float64(slices.Index([]string{"local", "global_max", "global_se"}, best.BestMethod)))
			important := []float64{}
			for _, f := range best.ImportantVarsCV {
				important = append(important, float64(slices.Index(features, f)))
			}
			want.same("selection.important_vars_cv", important...)

			for _, line := range want.names {
				if !want.compared[line] {
					t.Errorf("%s was not compared", line)
				}
			}
		})
	}
}

func ordinalTexts(t *testing.T) map[string]string {
	texts := map[string]string{}
	for _, part := range strings.Split("\n"+string(referenceFile(t, "ordinal", "messages.txt")), "\n== ")[1:] {
		name, text, _ := strings.Cut(part, "\n")
		texts[name] = strings.TrimRight(text, "\n")
	}
	return texts
}

func TestOrdinalFunctionsRefuseAndStop(t *testing.T) {
	_, d := readColumns(t, "wrappers", "data.csv")
	x, numbers := firstOf(t, d, len(d["y"])), floats(t, d["y"])
	y, folds := ordinalResponse(numbers), Folds{KFolds: 3}
	o := smallExtended(1)
	o.NumTrees, o.NumBurnIn, o.NumSamples, o.NumChains = 5, 5, 10, 1
	_, err := KFoldCvOrdinal(background, x, y, ordinalLevels, o, nil, []GridPoint{{Nu: 3}}, folds, DefaultLoss)
	wantError(t, err, "Nu and Q")
	_, err = KFoldCvOrdinal(background, x, y, []string{"low", "mid", "top"}, o, nil, nil, folds, DefaultLoss)
	wantError(t, err, "not one of the levels")
	_, err = KFoldCvOrdinal(background, x, y[1:], ordinalLevels, o, nil, nil, folds, DefaultLoss)
	wantError(t, err, "rows")
	cv := DefaultCVOptions()
	cv.KCVs = []float64{1, 2}
	_, err = BartMachineOrdinalCV(background, x, y, ordinalLevels, o, ordinalAdditions("cloglog"), cv)
	wantError(t, err, "k has no effect")
	// the ranked probability score is for ordinal responses only
	two := slices.Clone(y)
	for i := range two {
		if two[i] == "mid" {
			two[i] = "low"
		}
	}
	if _, err = KFoldCvWith(background, x, Classes(two), o, nil, folds, RankedProbabilityLoss, 0.5); err == nil {
		t.Error("the ranked probability score of two classes")
	}
	other, err := BartMachineExtended(background, x, Values(numbers), o, ordinalAdditions("mixed"))
	if err != nil {
		t.Fatal(err)
	}
	defer other.Close()
	_, err = other.PdPlot(background, x, "x1", []float64{0.5}, 0.95, false)
	wantError(t, err, "ordinal")

	ctx, cancel := context.WithCancel(background)
	cancel()
	if _, err = CovImportanceTestOrdinal(ctx, x, y, ordinalLevels, o, nil, []string{"x1"}, 19, 0); !errors.Is(err, context.Canceled) {
		t.Error(err)
	}
}
