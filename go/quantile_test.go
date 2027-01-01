package bartmachine

// Models of a quantile against bindings/reference/quantile (what R gives: make_quantile_reference.R): the same files, numbers with ==, texts with the build time masked

import (
	"bytes"
	"math"
	"regexp"
	"slices"
	"strings"
	"testing"
)

func quantileReference(t *testing.T, name string) *studyReference {
	names, values := referenceLines(t, "quantile", name+".txt")
	return &studyReference{t: t, names: names, values: values, compared: map[string]bool{}}
}

func ofQuantile(threads int, quantile, k float64) *Options {
	o := smallExtended(threads)
	o.Quantile = quantile
	if k != 0 {
		o.K = k
	}
	return o
}

func TestQuantileModelsAreRs(t *testing.T) {
	_, d := readColumns(t, "wrappers", "data.csv")
	x, y := firstOf(t, d, len(d["y"])), floats(t, d["y"])
	backwards := slices.Clone(y)
	slices.Reverse(backwards)
	text := "\n" + string(referenceFile(t, "quantile", "messages.txt")) + "== "
	for _, c := range []struct {
		name        string
		quantile, k float64
	}{{"upper", 0.8, 0}, {"upper_k2", 0.8, 2}, {"mixed", 0.3, 0}} {
		t.Run(c.name, func(t *testing.T) {
			r, file := quantileReference(t, c.name), referenceFile(t, "quantile", c.name+".bart")
			e := DefaultExtendedOptions()
			rows, groups := []int{0, 1, 2, 3, 4, 5, 6, 7, 8, 0}, append(slices.Clone(d["g"][:9]), d["g"][0])
			if c.name == "mixed" {
				e.LinearCovariates, e.RandomIntercepts = []string{"x2"}, "g"
				groups[9] = "d" // a group that the training data did not have
			}
			fresh := wrapperRows(t, d, rows, groups)
			one := must(BartMachineExtended(background, x, Values(y), ofQuantile(1, c.quantile, c.k), e))(t)
			model := must(BartMachineExtended(background, x, Values(y), ofQuantile(2, c.quantile, c.k), e))(t)
			if !bytes.Equal(must(one.MarshalBinary())(t), file) || !bytes.Equal(must(model.MarshalBinary())(t), file) {
				t.Fatal("the file is not R's")
			}
			loaded, ok := must(UnmarshalAny(file))(t).(*ExtendedModel)
			if !ok || !bytes.Equal(must(loaded.MarshalBinary())(t), file) {
				t.Fatal("the loaded model is another")
			}
			for state, m := range map[string]*ExtendedModel{"fit": model, "loaded": loaded} {
				if m.Kind() != KindQuantile || m.Quantile() != c.quantile {
					t.Error(m.Kind(), m.Quantile())
				}
				p := must(m.Predict(background, fresh, 0.95, true))(t)
				if len(p) != 5 {
					t.Errorf("%d results", len(p))
				}
				for _, a := range p {
					r.same(strings.Replace(a.Name, "y_hat", "mean", 1), a.Values...)
				}
				if c.name == "mixed" {
					r.sameResults("", must(m.GetLinearPart())(t))
				}
				trees := must(m.Trees())(t)
				r.same("sigsqs", must(trees.GetSigsqs())(t)...)
				_, part, _ := strings.Cut(text, "\n== "+c.name+"."+state+"\n")
				part, _, _ = strings.Cut(part, "== ")
				sameBuild(t, c.name+"."+state, must(m.Summary())(t), strings.TrimRight(part, "\n"))
				test := must(m.BartPredictForTestData(background, x, Values(backwards)))(t)
				r.same("test.y_hat", test.YHat...)
				r.same("test.e", test.E...)
				r.same("test.check_loss", test.CheckLoss)
				r.same("test.PseudoR1", test.PseudoR1)
				r.same("test.share_below", test.ShareBelow)
				v, g := must(m.SummaryValues())(t), must(m.Glance())(t)
				r.same("summary.quantile", v.Values.Values("quantile")...)
				r.same("summary.prior_k", v.Values.Values("prior_k")...)
				r.same("summary.sigsq_mean", v.Values.Values("sigsq_mean")...)
				r.same("glance.quantile", g.Quantile)
				if v.Values.Values("rmse") != nil || !math.IsNaN(g.Sigma) || !math.IsNaN(g.RMSE) || !math.IsNaN(g.RSquared) {
					t.Error("a quantile model has errors of a mean")
				}
				if state == "fit" {
					for _, what := range []string{"check_loss", "PseudoR1", "share_below", "rhat", "sig_sq_est"} {
						r.same("summary."+what, v.Values.Values(what)...)
					}
					r.same("glance.check_loss", g.CheckLoss)
					r.same("glance.pseudo.r1", g.PseudoR1)
					r.same("summary.check_loss", must(m.FitResults())(t).Values("check_loss")...)
				}
				const no = "does not support quantile models (this one was built with quantile = 0."
				_, err := trees.CalcPredictionIntervals(background, x, 0.95, 0)
				wantError(t, err, no)
				_, err = m.CheckAssumptionErrorNormality(nil)
				wantError(t, err, no)
				_, err = m.Summary(HeldOutData{NewData: x, NewY: y})
				wantError(t, err, no)
			}
		})
	}
}

func TestQuantilesInCrossValidation(t *testing.T) {
	_, d := readColumns(t, "wrappers", "data.csv")
	n := len(d["y"])
	x, y, r := firstOf(t, d, n), floats(t, d["y"]), quantileReference(t, "cv")
	folds := Folds{FoldsVec: make([]int32, n), KFolds: 3}
	for i := range folds.FoldsVec {
		folds.FoldsVec[i] = int32(i % 3)
	}
	same := func(name string, cv *CrossValidation, j int) {
		r.same(name+".y_hat", cv.Col(j)...)
		r.same(name+".check_loss", cv.QuantileErrors[j].CheckLoss)
		r.same(name+".PseudoR1", cv.QuantileErrors[j].PseudoR1)
		r.same(name+".share_below", cv.QuantileErrors[j].ShareBelow)
		if cv.RegressionErrors != nil || cv.OOSError[j] != cv.QuantileErrors[j].CheckLoss {
			t.Error(cv.RegressionErrors, cv.OOSError)
		}
	}
	same("upper", must(KFoldCv(background, x, Values(y), ofQuantile(2, 0.8, 0), nil, folds))(t), 0)
	same("upper_k2", must(KFoldCv(background, x, Values(y), ofQuantile(2, 0.8, 2), nil, folds))(t), 0)
	grid := must(KFoldCv(background, x, Values(y), ofQuantile(2, 0.8, 0), []GridPoint{{K: 2}, {}}, folds))(t)
	same("upper_k2", grid, 0)
	same("upper", grid, 1)
	r.nothingIsLeft()
}

func TestTheDefaultOfKAndRefusalsOfQuantiles(t *testing.T) {
	_, d := readColumns(t, "wrappers", "data.csv")
	x, y := firstOf(t, d, len(d["y"])), floats(t, d["y"])
	file := func(k float64) []byte {
		return must(must(BartMachineExtended(background, x, Values(y), ofQuantile(2, 0.8, k), nil))(t).MarshalBinary())(t)
	}
	if !bytes.Equal(file(0), file(5)) || bytes.Equal(file(0), file(2)) {
		t.Error("the default of K is not 5")
	}
	two := smallExtended(2)
	two.K = 2
	if !bytes.Equal(must(must(BartMachine(background, x, Values(y), smallExtended(2)))(t).MarshalBinary())(t),
		must(must(BartMachine(background, x, Values(y), two))(t).MarshalBinary())(t)) {
		t.Error("the default of K without a quantile is not 2")
	}
	refused := func(part string, y Response, change func(o *Options, e *ExtendedOptions)) {
		t.Helper()
		o, e := ofQuantile(1, 0.5, 0), DefaultExtendedOptions()
		change(o, e)
		_, err := BartMachineExtended(background, x, y, o, e)
		wantError(t, err, part)
	}
	for _, bad := range []float64{0, 1, -0.1, 1.1} {
		refused("strictly between 0 and 1", Values(y), func(o *Options, _ *ExtendedOptions) { o.Quantile = bad })
	}
	refused("k must be positive", Values(y), func(o *Options, _ *ExtendedOptions) { o.K = 0 })
	refused("censored", Values(y), func(_ *Options, e *ExtendedOptions) { e.Censored = make([]bool, len(y)) })
	refused("heteroskedastic", Values(y), func(_ *Options, e *ExtendedOptions) { e.Heteroskedastic = true })
	refused("exp() of the predictions", Values(y), func(o *Options, _ *ExtendedOptions) { o.ResponseTransform = LogTransform })
	refused("num_warm_start", Values(y), func(o *Options, _ *ExtendedOptions) { o.NumWarmStart = 2 })
	refused("must be numeric", Classes(d["event"]), func(*Options, *ExtendedOptions) {})
	_, err := BartMachine(background, x, Values(y), ofQuantile(1, 0.5, 0))
	wantError(t, err, "bart_machine_extended")
	_, err = BartMachineCV(background, x, Values(y), ofQuantile(1, 0.5, 0), nil)
	wantError(t, err, "check loss")
	plain := must(BartMachineExtended(background, x, Values(y), smallExtended(2), &ExtendedOptions{LinearCovariates: []string{"x2"}, NumVarianceTrees: 50, ProbRuleClass: 0.5}))(t)
	if !math.IsNaN(plain.Quantile()) {
		t.Error(plain.Quantile())
	}
	_, err = plain.BartPredictForTestData(background, x, Values(y))
	wantError(t, err, "for quantile models")
}

var coresOfBuild = regexp.MustCompile(`secs on [0-9]+ cores?,`)

// sameBuild is sameMasked with the number of cores masked too, which is 1 without OpenMP; R's texts of these models have 2.
func sameBuild(t *testing.T, name, got, want string) {
	t.Helper()
	sameMasked(t, name, coresOfBuild.ReplaceAllString(got, "secs on 2 cores,"), want)
}
