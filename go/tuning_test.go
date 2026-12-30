package bartmachine

// Messages and warnings, cross-validation, the search for hyperparameters, tree counts, split probabilities and the diagnostics of multiclass models,
// against bindings/reference/studies (what R gives: make_studies_reference.R): numbers with ==, scaled_weights to 1e-10, texts line for line

import (
	"errors"
	"io"
	"math"
	"os"
	"slices"
	"strconv"
	"strings"
	"testing"
)

// A studyReference is what R gives for one kind of model, and which of it was compared.
type studyReference struct {
	t        *testing.T
	names    []string
	values   map[string][]float64
	compared map[string]bool
}

func studiesOf(t *testing.T, kind string) *studyReference {
	names, values := referenceLines(t, "studies", kind+".txt")
	return &studyReference{t: t, names: names, values: values, compared: map[string]bool{}}
}

func (r *studyReference) near(name string, got []float64, tolerance float64) {
	r.t.Helper()
	want, known := r.values[name]
	if !known || len(want) != len(got) {
		r.t.Fatalf("%s: %d numbers, R %d", name, len(got), len(want))
	}
	for i, a := range want {
		if b := got[i]; a != b && !(math.IsNaN(a) && math.IsNaN(b)) && !(math.Abs(a-b) <= tolerance*math.Abs(a)) {
			r.t.Fatalf("%s[%d]: %v, R %v", name, i, b, a)
		}
	}
	r.compared[name] = true
}

func (r *studyReference) same(name string, got ...float64) {
	r.t.Helper()
	r.near(name, got, 0)
}

// of returns the names that start with the prefix and a point, without them.
func (r *studyReference) of(prefix string) (names []string) {
	for _, name := range r.names {
		if rest, ok := strings.CutPrefix(name, prefix+"."); ok {
			names = append(names, rest)
		}
	}
	return names
}

func (r *studyReference) cv(name string, fit CVResults, prediction []float64) {
	r.t.Helper()
	for _, what := range r.of(name) {
		values := fit.CVStats.Values(what)
		if trial, ok := strings.CutPrefix(what, "trial_"); ok {
			values = fit.CVTrials.Values(trial)
		} else if what == "folds" {
			values = from1(fit.Folds)
		} else if what == "prediction" {
			values = prediction
		}
		r.same(name+"."+what, values...)
	}
}

func (r *studyReference) nothingIsLeft() {
	r.t.Helper()
	for _, name := range r.names {
		if !r.compared[name] {
			r.t.Errorf("%s was not compared", name)
		}
	}
}

func from1(folds []int32) []float64 {
	out := make([]float64, len(folds))
	for i, f := range folds {
		out[i] = float64(f) + 1
	}
	return out
}

// studyTexts are the texts of messages.txt by name, without the last end of line.
func studyTexts(t *testing.T) map[string]string {
	texts := map[string]string{}
	for _, part := range strings.Split("\n"+string(referenceFile(t, "studies", "messages.txt")), "\n== ")[1:] {
		name, text, _ := strings.Cut(part, "\n")
		texts[name] = strings.TrimSuffix(text, "\n")
	}
	return texts
}

func sameText(t *testing.T, name, got, want string) {
	t.Helper()
	if strings.TrimSuffix(got, "\n") != want {
		t.Errorf("%s:\n%s\nR:\n%s", name, got, want)
	}
}

// said returns what f prints on the standard output and on the standard error.
func said(t *testing.T, f func() error) (out, err string) {
	t.Helper()
	stdout, stderr := os.Stdout, os.Stderr
	defer func() { os.Stdout, os.Stderr = stdout, stderr }()
	var files [2]*os.File
	for i := range files {
		file, e := os.CreateTemp(t.TempDir(), "said")
		if e != nil {
			t.Fatal(e)
		}
		defer file.Close()
		files[i] = file
	}
	os.Stdout, os.Stderr = files[0], files[1]
	failed := f()
	os.Stdout, os.Stderr = stdout, stderr
	if failed != nil {
		t.Fatal(failed)
	}
	var texts [2]string
	for i, file := range files {
		if _, e := file.Seek(0, io.SeekStart); e != nil {
			t.Fatal(e)
		}
		data, e := io.ReadAll(file)
		if e != nil {
			t.Fatal(e)
		}
		texts[i] = string(data)
	}
	return texts[0], texts[1]
}

func studyGrid(regression bool) *CVOptions {
	cv := DefaultCVOptions()
	cv.NumTreesCVs, cv.KCVs, cv.Folds = []int{5, 10}, []float64{2, 3}, Folds{KFolds: 3}
	if regression {
		cv.NuQCVs = [][2]float64{{3, 0.9}, {10, 0.75}}
	}
	return cv
}

// noiseOfFive are the extended options of a heteroskedastic regression with 5 trees for its variance.
func noiseOfFive() *ExtendedOptions {
	e := DefaultExtendedOptions()
	e.Heteroskedastic, e.NumVarianceTrees = true, 5
	return e
}

// studyNoise compares the cross-validations by the log density and of heteroskedastic models, whose chosen model is of one of two kinds.
func studyNoise(t *testing.T, r *studyReference, x, first *Table, y Response, opts *Options) {
	t.Helper()
	density := must(KFoldCvWith(background, x, y, opts, nil, Folds{KFolds: 5}, LogDensityLoss, 0.5))(t)
	hetero := must(KFoldCvExtended(background, x, y, opts, noiseOfFive(), nil, Folds{KFolds: 5}, LogDensityLoss))(t)
	ofPrior := noiseOfFive()
	ofPrior.VariancePriorSD = 0.5
	prior := must(KFoldCvExtended(background, x, y, opts, ofPrior, nil, Folds{KFolds: 5}, LogDensityLoss))(t)
	for name, cv := range map[string]*CrossValidation{"k_fold_density": density, "k_fold_hetero": hetero, "k_fold_hetero_prior": prior} {
		e := cv.RegressionErrors[0]
		r.same(name+".y_hat", cv.Data...)
		r.same(name+".folds", from1(cv.Folds)...)
		r.same(name+".L1_err", e.L1)
		r.same(name+".L2_err", e.L2)
		r.same(name+".rmse", e.RMSE)
		r.same(name+".PseudoRsq", e.PseudoRsq)
		r.same(name+".log_density", cv.LogDensity...)
		r.same(name+".pointwise_log_density", cv.PointwiseLogDensity.Data...)
		if cv.OOSError[0] != -cv.LogDensity[0] {
			t.Error(name, cv.OOSError, cv.LogDensity)
		}
	}
	plain := must(KFoldCvExtended(background, x, y, opts, nil, nil, Folds{KFolds: 5}, DefaultLoss))(t)
	r.same("k_fold.y_hat", plain.Data...)
	if plain.LogDensity != nil || plain.PointwiseLogDensity != nil {
		t.Error("log densities without their loss")
	}

	both := func(cv *CVOptions) { cv.HeteroskedasticCVs, cv.NumVarianceTrees = []bool{false, true}, 5 }
	for _, c := range []struct {
		name   string
		change func(cv *CVOptions)
	}{
		{"cv_density", func(cv *CVOptions) { cv.LossFunction = LogDensityLoss }},
		{"density_bayesopt", func(cv *CVOptions) { cv.LossFunction, cv.Search, cv.SearchBudget = LogDensityLoss, BayesoptSearch, 6 }},
		{"cv_hetero", both},
		{"hetero_random", func(cv *CVOptions) {
			both(cv)
			cv.LossFunction, cv.Search, cv.SearchBudget = RMSELoss, RandomSearch, 2
		}},
		{"cv_hetero_prior", func(cv *CVOptions) {
			both(cv)
			cv.VariancePriorSD = 0.5
		}},
		{"cv_all_hetero", func(cv *CVOptions) { cv.Heteroskedastic, cv.NumVarianceTrees = true, 5 }},
	} {
		cv := studyGrid(true)
		c.change(cv)
		fit := must(BartMachineCV(background, x, y, opts, cv))(t)
		chosen := fit.CVStats.Values("heteroskedastic")
		heteroskedastic := c.name == "cv_all_hetero" || chosen != nil && chosen[0] == 1
		if (fit.Extended != nil) != heteroskedastic || (fit.Model != nil) == heteroskedastic {
			t.Fatal(c.name, fit.Model, fit.Extended, chosen)
		}
		if heteroskedastic {
			r.cv(c.name, fit.CVResults, must(fit.Extended.Predict(background, first, 0.95, false))(t).Values("mean"))
			fit.Extended.Close()
		} else {
			r.cv(c.name, fit.CVResults, must(fit.Model.Predict(background, first))(t))
			fit.Model.Close()
		}
		if c.name == "cv_all_hetero" {
			all := must(BartMachineExtendedCV(background, x, y, opts, cv))(t)
			r.cv(c.name, all.CVResults, must(all.Model.Predict(background, first, 0.95, false))(t).Values("mean"))
			all.Model.Close()
		}
	}
	cv := studyGrid(true)
	both(cv)
	_, err := BartMachineExtendedCV(background, x, y, opts, cv)
	wantError(t, err, "plain one")

	// the prior of the variance forest: its range, and only with such a forest
	for sd, says := range map[float64]string{0.001: "between 0.01 and 10", 11: "between 0.01 and 10"} {
		e := noiseOfFive()
		e.VariancePriorSD = sd
		_, err = BartMachineExtended(background, x, y, opts, e)
		wantError(t, err, says)
	}
	ofPrior.Heteroskedastic = false
	_, err = KFoldCvExtended(background, x, y, opts, ofPrior, nil, Folds{KFolds: 5}, RMSELoss)
	wantError(t, err, "needs heteroskedastic")
	cv = studyGrid(true)
	cv.VariancePriorSD = 0.5
	_, err = BartMachineCV(background, x, y, opts, cv)
	wantError(t, err, "needs heteroskedastic")
}

func testStudy(t *testing.T, kind string) {
	regression := kind == "regression"
	r, texts := studiesOf(t, kind), studyTexts(t)
	x, first := referenceTable(t, kind), firstRows(t, kind, 9)
	opts, y := referenceProblem(t, kind, 2)
	with := func(change func(o *Options)) *Options {
		o := *opts
		change(&o)
		return &o
	}

	// k_fold_cv()
	for _, c := range []struct {
		name            string
		chains, threads int
	}{{"k_fold", 2, 1}, {"k_fold", 2, 3}, {"k_fold_one_chain", 0, 2}} {
		o := with(func(o *Options) { o.NumChains, o.NumThreads = c.chains, c.threads })
		cv := must(KFoldCv(background, x, y, o, nil, Folds{KFolds: 5}))(t)
		r.same(c.name+".y_hat", cv.Data...)
		r.same(c.name+".folds", from1(cv.Folds)...)
		if regression {
			e := cv.RegressionErrors[0]
			r.same(c.name+".L1_err", e.L1)
			r.same(c.name+".L2_err", e.L2)
			r.same(c.name+".rmse", e.RMSE)
			r.same(c.name+".PseudoRsq", e.PseudoRsq)
			if cv.OOSError[0] != e.RMSE || cv.ClassificationErrors != nil {
				t.Error(cv.OOSError, cv.ClassificationErrors)
			}
		} else {
			e := cv.ClassificationErrors[0]
			var matrix []float64
			for i := range 9 {
				matrix = append(matrix, e.ConfusionMatrix.Values[i%3][i/3])
			}
			r.same(c.name+".confusion_matrix", matrix...)
			r.same(c.name+".misclassification_error", e.MisclassificationError)
			r.same(c.name+".brier_score", e.BrierScore)
			r.same(c.name+".log_loss", e.LogLoss)
			if cv.OOSError[0] != e.BrierScore || cv.RegressionErrors != nil || e.ConfusionMatrix.Classes != [2]string{"1", "0"} {
				t.Error(cv.OOSError, cv.RegressionErrors, e)
			}
		}
		if cv.Best != 0 || len(cv.Points) != 1 {
			t.Error(cv.Best, cv.Points)
		}
	}
	cv := must(KFoldCvWith(background, x, y, opts, []GridPoint{{NumTrees: 1}, {NumTrees: 10}}, Folds{KFolds: 3}, LogLoss, 0.5))(t)
	if smallest := slices.Index(cv.OOSError, slices.Min(cv.OOSError)); cv.Best != smallest {
		t.Error(cv.Best, cv.OOSError)
	}
	if !regression && (cv.OOSError[0] != cv.ClassificationErrors[0].LogLoss || cv.OOSError[1] != cv.ClassificationErrors[1].LogLoss) {
		t.Error(cv.OOSError)
	}

	// bartMachineCV() and its searches
	more := func(cv *CVOptions) { cv.AlphaCVs, cv.NumCutsCVs = []float64{0.95, 0.5}, []int{0, 20} }
	flags := func(cv *CVOptions) { cv.SampleKCVs, cv.SparseCVs = []bool{false, true}, []bool{true, false} }
	search := func(search Search) func(cv *CVOptions) {
		return func(cv *CVOptions) { cv.Search, cv.SearchBudget = search, 6 }
	}
	for name, change := range map[string]func(cv *CVOptions){
		"cv": func(*CVOptions) {},
		"cv_more": func(cv *CVOptions) {
			more(cv)
			cv.CVChainShare = 0.5
			if !regression {
				cv.LossFunction = LogLoss
			}
		},
		"random": search(RandomSearch), "halving": search(HalvingSearch), "bayesopt": search(BayesoptSearch), "cv_flags": flags,
		"flags_random": func(cv *CVOptions) {
			flags(cv)
			cv.Search, cv.SearchBudget = RandomSearch, 2
		},
	} {
		cv := studyGrid(regression)
		change(cv)
		var shares []float64
		o := with(func(o *Options) {
			o.Progress = func(share float64) error { shares = append(shares, share); return nil }
		})
		fit := must(BartMachineCV(background, x, y, o, cv))(t)
		r.cv(name, fit.CVResults, must(fit.Model.Predict(background, first))(t))
		if (fit.CVTrials != nil) != (cv.Search != GridSearch) || float64(fit.Model.NumTrees()) != fit.CVStats.Values("num_trees")[0] {
			t.Error(name, fit.CVTrials, fit.Model)
		}
		if len(shares) == 0 || !slices.IsSorted(shares) || shares[len(shares)-1] > 1 {
			t.Error(name, shares)
		}
		fit.Model.Close()
	}
	if regression {
		studyNoise(t, r, x, first, y, opts)
	}
	refused := func(part string, change func(cv *CVOptions)) {
		t.Helper()
		cv := DefaultCVOptions()
		change(cv)
		_, err := BartMachineCV(background, x, y, opts, cv)
		wantError(t, err, part)
	}
	refused("search_budget", func(cv *CVOptions) { cv.SearchBudget = 3 })
	refused("num_folds", func(cv *CVOptions) { cv.Folds.KFolds = 1 })
	refused("one fold per row", func(cv *CVOptions) { cv.Folds.FoldsVec = []int32{0, 1} })
	if regression {
		refused("not both", func(cv *CVOptions) { cv.HeteroskedasticCVs, cv.Heteroskedastic = []bool{false, true}, true })
	} else {
		refused("regression only", func(cv *CVOptions) { cv.NuQCVs = [][2]float64{{3, 0.9}} })
		refused("for regression", func(cv *CVOptions) { cv.HeteroskedasticCVs = []bool{false, true} })
		refused("for regression", func(cv *CVOptions) { cv.Heteroskedastic = true })
		for _, loss := range []Loss{RMSELoss, LogDensityLoss} {
			refused("for regression", func(cv *CVOptions) { cv.LossFunction = loss })
			_, err := KFoldCvWith(background, x, y, opts, nil, Folds{KFolds: 3}, loss, 0.5)
			wantError(t, err, "for regression")
		}
		_, err := KFoldCvExtended(background, x, y, opts, noiseOfFive(), nil, Folds{KFolds: 3}, DefaultLoss)
		wantError(t, err, "numeric response")
	}
	enough := errors.New("enough")
	stop := with(func(o *Options) { o.Progress = func(float64) error { return enough } })
	if fit, err := BartMachineCV(background, x, y, stop, studyGrid(regression)); !errors.Is(err, enough) || fit != nil {
		t.Error(fit, err)
	}

	// var_selection_by_permute(), whose models have R's chains, not those of the options
	plain := DefaultSelection()
	plain.NumReplicates, plain.NumPermutations, plain.NumTrees = 2, 39, 10
	v := must(VarSelectionByPermute(background, x, y, with(func(o *Options) { o.NumChains = 5 }), plain))(t)
	r.same("select.inclusion", v.Inclusion...)
	var chosen []float64
	for _, rule := range [][]string{v.Local, v.GlobalMax, v.GlobalSE} {
		for _, f := range v.Features {
			if slices.Contains(rule, f) {
				chosen = append(chosen, 1)
			} else {
				chosen = append(chosen, 0)
			}
		}
	}
	r.same("select.chosen", chosen...)
	r.same("select.local_cutoffs", v.LocalCutoffs...)
	r.same("select.global_max_cutoff", v.GlobalMaxCutoff)
	r.same("select.global_se_cutoffs", v.GlobalSECutoffs...)

	// var_selection_by_permute_cv()
	selection := DefaultSelectionCV()
	selection.Folds.KFolds, selection.NumReplicates, selection.NumPermutations, selection.NumTrees, selection.NumTreesFinal = 3, 2, 39, 10, 10
	s := must(VarSelectionByPermuteCv(background, x, y, opts, selection))(t)
	r.same("selection.error_by_method", s.ErrorByMethod.Data...)
	rule := slices.Index([]string{"local", "global_max", "global_se"}, s.BestMethod)
	r.same("selection.best_method", float64(rule))
	var important []float64
	for _, name := range s.ImportantVarsCV {
		important = append(important, float64(slices.Index(s.Features, name)))
	}
	r.same("selection.important_vars_cv", important...)
	if len([][]string{s.Local, s.GlobalMax, s.GlobalSE}[rule]) != len(important) || len(s.Folds) != x.NumRows() || len(s.Inclusion) != len(s.Features) {
		t.Error(s)
	}

	// what is in the model
	m := must(BartMachine(background, x, y, opts))(t)
	defer m.Close()
	var counts []float64
	for _, c := range must(m.GetVarCountsOverChain(CountTrees))(t).Data {
		counts = append(counts, float64(c))
	}
	r.same("tree_counts", counts...)
	r.same("tree_shares", must(m.GetVarPropsOverChain(CountTrees))(t)...)
	r.same("split_shares", must(m.GetVarPropsOverChain(CountSplits))(t)...)
	r.same("split_probs", must(m.SplitProbabilities())(t)...)
	concentrations := must(m.SplitConcentrations())(t)
	r.same("split_concentrations", concentrations.Data...)
	if concentrations.Rows != m.NumIterations()+1 || concentrations.Cols != 2 {
		t.Error(concentrations.Dims())
	}
	weights, err := m.GetProjectionWeights(background, x, y.y, first)
	if regression {
		r.near("scaled_weights", must(weights, err)(t).Data, 1e-10)
		_, err = m.GetProjectionWeights(background, x, y.y[1:], nil)
		wantError(t, err, "rows")
	} else {
		wantError(t, err, "regression")
	}
	loaded := new(Model)
	if err := loaded.UnmarshalBinary(must(m.MarshalBinary())(t)); err != nil {
		t.Fatal(err)
	}
	defer loaded.Close()
	_, err = loaded.SplitProbabilities()
	wantError(t, err, "loaded")
	_, err = loaded.SplitConcentrations()
	wantError(t, err, "loaded")
	uniform := must(BartMachine(background, x, y, with(func(o *Options) { o.Sparse = Bool(false) })))(t)
	defer uniform.Close()
	_, err = uniform.SplitProbabilities()
	wantError(t, err, "sparse")

	// messages and warnings: what verbose prints, and nothing without it
	quiet := func(what string, f func() error) {
		t.Helper()
		if out, err := said(t, f); out+err != "" {
			t.Errorf("%s prints %q and %q", what, out, err)
		}
	}
	fit := func(change func(o *Options)) func() error {
		return func() error {
			m, err := BartMachine(background, x, y, with(change))
			if err == nil {
				m.Close()
			}
			return err
		}
	}
	out, _ := said(t, fit(func(o *Options) { o.Verbose = true }))
	sameText(t, "fit", out, texts[kind+".fit"])
	sameText(t, "fit", must(FitMessages(x, y, opts))(t), texts[kind+".fit"])
	quiet("fit", fit(func(*Options) {}))
	out, _ = said(t, fit(func(o *Options) {
		o.Verbose, o.NumTrees, o.DispersedStarts, o.Thin, o.NumCuts = true, 7, true, 2, 20
		if regression {
			o.SigSqEst = 2
		}
	}))
	sameText(t, "fit_all", out, texts[kind+".fit_all"])
	var chosenCV Results
	// after the lines of the cross-validation, those of the model that is built with the chosen setting
	withFit := func(text string) string {
		return text + "\n" + strings.TrimSuffix(must(FitMessages(x, y, with(func(o *Options) {
			o.NumTrees = int(chosenCV.Values("num_trees")[0])
			if cuts := chosenCV.Values("num_cuts")[0]; !math.IsNaN(cuts) {
				o.NumCuts = int(cuts)
			}
		})))(t), "\n")
	}
	tune := func(verbose bool, change func(cv *CVOptions)) func() error {
		return func() error {
			cv := studyGrid(regression)
			change(cv)
			fit, err := BartMachineCV(background, x, y, with(func(o *Options) { o.Verbose = verbose }), cv)
			if err == nil {
				chosenCV = fit.CVStats
				if fit.Extended != nil {
					return fit.Extended.Close()
				}
				fit.Model.Close()
			}
			return err
		}
	}
	out, _ = said(t, tune(true, func(*CVOptions) {}))
	sameText(t, "cv", out, withFit(texts[kind+".cv"]))
	quiet("cv", tune(false, func(*CVOptions) {}))
	out, _ = said(t, tune(true, func(cv *CVOptions) {
		more(cv)
		cv.Search, cv.SearchBudget = RandomSearch, 3
	}))
	sameText(t, "cv_random", out, withFit(texts[kind+".cv_random"]))
	if regression {
		noise := func(cv *CVOptions) { cv.HeteroskedasticCVs, cv.NumVarianceTrees = []bool{false, true}, 5 }
		out, _ = said(t, tune(true, noise))
		sameText(t, "cv_hetero", out, withFit(texts[kind+".cv_hetero"]))
		out, _ = said(t, tune(true, func(cv *CVOptions) {
			noise(cv)
			cv.NumCutsCVs, cv.Search, cv.LossFunction = []int{0, 20}, RandomSearch, RMSELoss
		}))
		sameText(t, "hetero_random", out, withFit(texts[kind+".hetero_random"]))
	}

	_, columns := readColumns(t, kind, "data.csv")
	new3 := NewTable().Numbers("x1", floats(t, columns["x1"][:3])).Numbers("x2", floats(t, columns["x2"][:3])).
		Factor("group", []string{"violet", "blue", "red"}).Numbers("extra", []float64{1, 2, 3})
	sameText(t, "new_data", must(m.NewDataWarning(new3))(t), texts[kind+".new_data"])
	predict := func(x *Table) func() error {
		return func() error { _, err := m.Predict(background, x); return err }
	}
	quiet("predict", predict(new3))
	m.SetVerbose(true)
	for name, f := range map[string]func() error{
		"Predict": predict(new3), "Posterior": func() error { _, err := m.BartMachineGetPosterior(background, new3); return err },
		"CredibleIntervals":     func() error { _, err := m.CalcCredibleIntervals(background, new3, 0.9); return err },
		"PredictBartMachineArr": func() error { _, err := PredictBartMachineArr(background, []*Model{m, m}, new3); return err },
	} {
		out, err := said(t, f)
		sameText(t, name, err, texts[kind+".new_data"])
		if out != "" {
			t.Error(name, out)
		}
	}
	quiet("predict of the training data", predict(first))
	r.nothingIsLeft()
}

func TestStudiesOfRegressionAreRs(t *testing.T)     { testStudy(t, "regression") }
func TestStudiesOfClassificationAreRs(t *testing.T) { testStudy(t, "classification") }

func TestMessagesOfFewRowsAndPermutations(t *testing.T) {
	texts := studyTexts(t)
	opts, y := referenceProblem(t, "regression", 2)
	opts.NumTrees = 5
	_, columns := readColumns(t, "regression", "data.csv")
	few := NewTable().Numbers("x1", floats(t, columns["x1"][:4])).Numbers("x2", floats(t, columns["x2"][:4])).Factor("group", columns["group"][:4], "")
	sameText(t, "few_rows", must(FitMessages(few, Values(y.y[:4]), opts))(t), texts["few_rows.fit"])
	warnings := 0
	for name, text := range texts {
		given, ok := strings.CutPrefix(name, "permutations.")
		if !ok {
			continue
		}
		warnings++
		n, a, _ := strings.Cut(given, "_")
		permutations, alpha := must(strconv.Atoi(n))(t), must(strconv.ParseFloat(a, 64))(t)
		sameText(t, name, must(PermutationsWarning(permutations, alpha))(t), text)
	}
	if text := must(PermutationsWarning(19, 0.05))(t); warnings != 3 || text != "" {
		t.Error(warnings, text)
	}
	x := referenceTable(t, "regression")
	for _, verbose := range []bool{true, false} {
		opts.Verbose = verbose
		want := ""
		if verbose {
			want = texts["permutations.10_0.05"]
		}
		for name, f := range map[string]func() error{
			"VarSelectionByPermute": func() error {
				_, err := VarSelectionByPermute(background, x, y, opts, Selection{NumReplicates: 1, NumPermutations: 10, NumTrees: 3, Alpha: 0.05})
				return err
			},
			"VarSelectionByPermuteCv": func() error {
				s := DefaultSelectionCV()
				s.Folds.KFolds, s.NumReplicates, s.NumPermutations, s.NumTrees, s.NumTreesFinal = 2, 1, 10, 3, 3
				_, err := VarSelectionByPermuteCv(background, x, y, opts, s)
				return err
			},
		} {
			_, err := said(t, f)
			sameText(t, name, err, want)
		}
	}
}

func TestStudiesOfMulticlassAreRs(t *testing.T) {
	r, texts := studiesOf(t, "multiclass"), studyTexts(t)
	_, d := readColumns(t, "multiclass", "data.csv")
	x, first, labels := multiclassTable(t, d, len(d["x1"])), multiclassTable(t, d, 9), d["y"]
	for _, method := range multiclassMethods {
		opts, m := multiclassOptions(t, 2, method)
		model := must(BartMachineMulticlass(background, x, labels, opts, m))(t)
		c := DefaultConvergenceOptions()
		c.NumRows = 4
		diagnostics := must(model.BartMachineConvergenceDiagnostics(background, x, c))(t)
		for _, what := range r.of("convergence_" + method) {
			values := slices.Clone(diagnostics.Results.Values(what))
			if what == "row" { // from 0 here
				for i := range values {
					values[i]++
				}
			}
			r.same("convergence_"+method+"."+what, values...)
		}
		sameText(t, method, diagnostics.Text, texts["multiclass.convergence_"+method])
		if len(diagnostics.Results.Values("class")) != len(diagnostics.Results.Values("rhat")) {
			t.Error(diagnostics.Results.Names())
		}
		if text := must(model.NewDataWarning(x))(t); text != "" {
			t.Error(text)
		}
		loaded := new(MulticlassModel)
		if err := loaded.UnmarshalBinary(must(model.MarshalBinary())(t)); err != nil {
			t.Fatal(err)
		}
		_, err := loaded.BartMachineConvergenceDiagnostics(background, x, c)
		wantError(t, err, "no record")
		loaded.Close()
		model.Close()
		if _, err := model.BartMachineConvergenceDiagnostics(background, x, c); !errors.Is(err, ErrClosed) {
			t.Error(err)
		}
	}
	cv := DefaultCVOptions()
	cv.NumTreesCVs, cv.KCVs, cv.Folds = []int{5, 10}, []float64{1, 2}, Folds{KFolds: 3}
	for _, threads := range []int{1, 3} {
		opts, _ := multiclassOptions(t, threads, "")
		opts.Verbose = true
		var fit *MulticlassCVFit
		out, _ := said(t, func() (err error) {
			fit, err = BartMachineMulticlassCV(background, x, labels, opts, nil, cv)
			return err
		})
		sameText(t, "cv", out, texts["multiclass.cv"]+"\n"+texts["multiclass.fit"])
		r.cv("cv", fit.CVResults, must(fit.Model.Predict(background, first))(t).Data)
		if fit.CVTrials != nil {
			t.Error(fit.CVTrials)
		}
		fit.Model.Close()
	}
	opts, _ := multiclassOptions(t, 2, "")
	small := *cv
	small.NumTreesCVs, small.KCVs = []int{5}, []float64{2}
	model, _, err := BartMachineClassesCV(background, x, labels, opts, &small)
	if _, ok := model.(*MulticlassModel); !ok || err != nil {
		t.Error(model, err)
	}
	two := make([]string, len(labels))
	for i, l := range labels {
		if two[i] = "other"; l == "lo" {
			two[i] = l
		}
	}
	model, tried, err := BartMachineClassesCV(background, x, two, opts, &small)
	if _, ok := model.(*Model); !ok || err != nil || len(tried.Folds) != len(two) {
		t.Error(model, err)
	}
	searching := *cv
	searching.Search = RandomSearch
	_, err = BartMachineMulticlassCV(background, x, labels, opts, nil, &searching)
	wantError(t, err, "grid")
	enough := errors.New("enough")
	opts.Progress = func(float64) error { return enough }
	if fit, err := BartMachineMulticlassCV(background, x, labels, opts, nil, cv); !errors.Is(err, enough) || fit != nil {
		t.Error(fit, err)
	}
	opts.Progress, opts.Verbose, opts.NumTrees, opts.NumSamples = nil, true, 5, 10
	out, _ := said(t, func() error { _, err := BartMachineMulticlass(background, x, labels, opts, nil); return err })
	sameText(t, "fit", out, texts["multiclass.fit"])
	r.nothingIsLeft()
}

func TestWrapperModelsWarnOfNewFeatures(t *testing.T) {
	x := referenceTable(t, "regression")
	opts, y := referenceProblem(t, "regression", 2)
	treatment := make([]float64, x.NumRows())
	for i := range treatment {
		treatment[i] = float64(i % 2)
	}
	opts.NumSamples = 20
	w := DefaultWrapperOptions()
	w.Propensity = PropensityNone
	m := must(BartMachineCausal(background, x, treatment, y.y, opts, w))(t)
	defer m.Close()
	new1 := NewTable().Numbers("x1", []float64{1}).Numbers("x2", []float64{1}).Factor("group", []string{"violet"}).Numbers("extra", []float64{1})
	predict := func() error { _, err := m.PredictCausal(background, new1, nil, 0.95); return err }
	if out, err := said(t, predict); out+err != "" {
		t.Error(out, err)
	}
	m.SetVerbose(true)
	if out, err := said(t, predict); out != "" || !strings.Contains(err, "extra") || !strings.Contains(err, "group_violet") {
		t.Error(out, err)
	}
}
