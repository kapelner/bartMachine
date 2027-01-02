package bartmachine

// summarize_posterior_via against what R gives (bindings/reference/posterior_summary, make_posterior_summary_reference.R)

import (
	"io"
	"os"
	"slices"
	"strings"
	"testing"
)

const onlyMeans = "is for regression: the predictions of this model are the posterior means of class probabilities"

var vias = []struct {
	name string
	via  SummarizePosteriorVia
}{{"mean", ViaMean}, {"median", ViaMedian}, {"mode", ViaMode}}

// warnedBy is what call writes to the standard error.
func warnedBy(t *testing.T, call func()) string {
	t.Helper()
	read, write, err := os.Pipe()
	if err != nil {
		t.Fatal(err)
	}
	before := os.Stderr
	os.Stderr = write
	call()
	os.Stderr = before
	write.Close()
	said, err := io.ReadAll(read)
	if err != nil {
		t.Fatal(err)
	}
	return strings.TrimRight(string(said), "\n")
}

func posteriorSummaryReference(t *testing.T) (*studyReference, []string) {
	names, values := referenceLines(t, "posterior_summary", "numbers.txt")
	warnings := strings.Split(strings.TrimRight(string(referenceFile(t, "posterior_summary", "warnings.txt")), "\n"), "\n")
	return &studyReference{t: t, names: names, values: values, compared: map[string]bool{}}, warnings
}

func TestPosteriorSummariesOfAPlainModel(t *testing.T) {
	r, _ := posteriorSummaryReference(t)
	_, d := readColumns(t, "regression", "data.csv")
	x, backwards := referenceTable(t, "regression"), floats(t, d["y"])
	slices.Reverse(backwards)
	m := must(UnmarshalAny(referenceFile(t, "regression", "model.bart")))(t).(*Model)
	for _, v := range vias {
		r.same("regression."+v.name, must(m.PredictVia(background, x, v.via))(t)...)
		e := must(m.BartPredictForTestDataVia(background, x, Values(backwards), 0.5, v.via))(t).RegressionErrors
		r.same("test."+v.name+".L1_err", e.L1)
		r.same("test."+v.name+".L2_err", e.L2)
		r.same("test."+v.name+".rmse", e.RMSE)
	}
}

func TestPosteriorSummariesOfModelsWithAdditions(t *testing.T) {
	r, warnings := posteriorSummaryReference(t)
	_, d := readColumns(t, "wrappers", "data.csv")
	x, backwards := firstOf(t, d, len(d["y"])), floats(t, d["y"])
	slices.Reverse(backwards)
	for _, c := range [][3]string{{"upper", "quantile", "upper.bart"}, {"heteroskedastic", "extended", "heteroskedastic.bart"}, {"of_log", "extended", "of_log.bart"},
		{"unreliable", "posterior_summary", "unreliable.bart"}} {
		m := must(UnmarshalAny(referenceFile(t, c[1], c[2])))(t).(*ExtendedModel)
		m.SetVerbose(true)
		for _, v := range vias {
			var p Results
			said, want := warnedBy(t, func() { p = must(m.PredictVia(background, x, 0.95, false, v.via))(t) }), ""
			if c[0] == "unreliable" && v.via == ViaMean {
				want = warnings[0]
				r.same("unreliable_means", p.Values("unreliable_means")...)
			}
			if said != want {
				t.Errorf("%s by the %s warns: %q, R %q", c[0], v.name, said, want)
			}
			r.same(c[0]+"."+v.name, p.Values("y_hat")...)
			r.same(c[0]+".mean", p.Values("mean")...)
			if c[0] == "upper" {
				e := must(m.BartPredictForTestDataVia(background, x, Values(backwards), v.via))(t)
				r.same("test_upper."+v.name+".check_loss", e.CheckLoss)
				r.same("test_upper."+v.name+".PseudoR1", e.PseudoR1)
				r.same("test_upper."+v.name+".share_below", e.ShareBelow)
			}
		}
		if c[0] == "of_log" || c[0] == "unreliable" { // the held-out RMSE is that of the means
			test, count, want := HeldOutData{NewData: x, NewY: floats(t, d["time"])}, 0.0, ""
			if c[0] == "unreliable" {
				count, want = r.values["unreliable_means"][0], warnings[0]
			}
			var s *SummaryValues
			if said := warnedBy(t, func() { s = must(m.SummaryValues(test))(t) }); said != want || !slices.Equal(s.Values.Values("unreliable_means"), []float64{count}) {
				t.Errorf("%s: the list of the summary warns: %q, R %q", c[0], said, want)
			}
			if said := warnedBy(t, func() { must(m.Summary(test))(t) }); said != want {
				t.Errorf("%s: the summary warns: %q, R %q", c[0], said, want)
			}
			m.SetVerbose(false)
			if said := warnedBy(t, func() { must(m.Summary(test))(t) }); said != "" {
				t.Errorf("%s: the summary of a model that is not verbose warns: %q", c[0], said)
			}
		}
	}
	ordinal := must(UnmarshalAny(referenceFile(t, "extended", "ordinal.bart")))(t).(*ExtendedModel)
	_, err := ordinal.PredictVia(background, x, 0.95, false, ViaMode)
	wantError(t, err, onlyMeans)
}

func TestPosteriorSummariesInCrossValidation(t *testing.T) {
	r, warnings := posteriorSummaryReference(t)
	_, d := readColumns(t, "wrappers", "data.csv")
	x, y, time := firstOf(t, d, len(d["y"])), floats(t, d["y"]), floats(t, d["time"])
	fold, labels := make([]int32, len(y)), make([]string, len(y))
	for i := range fold {
		fold[i], labels[i] = int32(i%3), []string{"a", "b"}[i%2]
	}
	noise, wild := DefaultExtendedOptions(), DefaultExtendedOptions()
	noise.Heteroskedastic, noise.NumVarianceTrees = true, 5
	wild.Heteroskedastic, wild.NumVarianceTrees, wild.VariancePriorSD = true, 5, 10
	for _, c := range []struct {
		name  string
		y     []float64
		ofLog bool
		e     *ExtendedOptions
	}{{"cv", y, false, nil}, {"cv_hetero", y, false, noise}, {"cv_log", time, true, nil}, {"cv_unreliable", time, true, wild}} {
		for _, v := range vias {
			o := smallExtended(2)
			o.Verbose = true
			if c.ofLog {
				o.ResponseTransform = LogTransform
			}
			var cv *CrossValidation
			said, want := warnedBy(t, func() {
				cv = must(KFoldCvVia(background, x, Values(c.y), o, c.e, nil, Folds{FoldsVec: fold}, DefaultLoss, 0.5, v.via))(t)
			}), ""
			if c.name == "cv_unreliable" && v.via == ViaMean {
				want = warnings[1]
			}
			if said != want {
				t.Errorf("%s by the %s warns: %q, R %q", c.name, v.name, said, want)
			}
			of, e := c.name+"."+v.name+".", cv.RegressionErrors[0]
			r.same(of+"y_hat", cv.Data...)
			r.same(of+"L1_err", e.L1)
			r.same(of+"L2_err", e.L2)
			r.same(of+"rmse", e.RMSE)
			r.same(of+"PseudoRsq", e.PseudoRsq)
		}
	}
	_, err := KFoldCvVia(background, x, Classes(labels), smallExtended(2), nil, nil, Folds{FoldsVec: fold}, DefaultLoss, 0.5, ViaMedian)
	wantError(t, err, onlyMeans)
}
