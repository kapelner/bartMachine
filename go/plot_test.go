package bartmachine

import (
	"bytes"
	"encoding/json"
	"image"
	"image/png"
	"math"
	"os"
	"slices"
	"strings"
	"testing"
)

// Every figure once, in its three forms
func TestPlots(t *testing.T) {
	d := newData()
	x, y := NewTable().Numbers("x1", d.x1).Numbers("x2", d.x2), Values(d.y)
	opts := small(func(o *Options) { o.NumBurnIn = 40 })
	m := must(BartMachine(background, x, y, opts))(t)
	check := func(name string, figure *Figure, err error) {
		t.Helper()
		if err != nil {
			t.Errorf("%s: %v", name, err)
			return
		}
		var description struct {
			Panels []struct {
				Layers []map[string]any `json:"layers"`
			} `json:"panels"`
		}
		if err := json.Unmarshal(must(figure.JSON())(t), &description); err != nil || len(description.Panels) == 0 || len(description.Panels[0].Layers) == 0 {
			t.Errorf("%s: the description has no layers: %v", name, err)
		}
		picture := figure.Image(400, 300, 1)
		if picture.Bounds() != image.Rect(0, 0, 400, 300) || bytes.Count(picture.Pix, picture.Pix[:1]) == len(picture.Pix) {
			t.Errorf("%s: the image is empty", name)
		}
		if bytes.Equal(figure.Image(400, 300, 2).Pix, picture.Pix) {
			t.Errorf("%s: the scale changes nothing", name)
		}
		// the PNG file of the engine holds the same pixels
		decoded, err := png.Decode(bytes.NewReader(must(figure.PNG(400, 300, 1))(t)))
		if err != nil {
			t.Fatalf("%s: %v", name, err)
		}
		for _, at := range []image.Point{{0, 0}, {200, 150}, {399, 299}, {37, 251}} {
			if decoded.At(at.X, at.Y) != picture.At(at.X, at.Y) {
				t.Errorf("%s: the PNG file differs at %v", name, at)
			}
		}
		if _, err := figure.PNG(0, 300, 1); err == nil {
			t.Errorf("%s: no width is no error", name)
		}
	}
	fitted := must(m.Predict(background, x))(t)
	residuals := make([]float64, n)
	for i := range residuals {
		residuals[i] = d.y[i] - fitted[i]
	}
	figure, err := PlotCheckAssumptionErrorNormality(residuals)
	check("qq", figure, err)
	figure, err = PlotCheckAssumptionHomoskedasticity(fitted, residuals, true)
	check("residuals", figure, err)
	figure, err = PlotCheckAssumptionHomoskedasticity(d.y, residuals, false)
	check("residuals by response", figure, err)
	if w, p, err := ShapiroWilk(residuals); err != nil || w < 0.5 || w > 1 || p < 0 || p > 1 {
		t.Error(w, p, err)
	}
	if _, _, err := ShapiroWilk([]float64{1, 2}); err == nil {
		t.Error("two numbers can be tested")
	}

	plots, err := m.PlotConvergenceDiagnostics()
	if err != nil {
		t.Fatal(err)
	}
	check("sigsqs", plots.Sigsqs, nil)
	check("mh_acceptance", plots.MhAcceptance, nil)
	check("num_nodes", plots.NumNodes, nil)
	check("tree_depths", plots.TreeDepths, nil)
	classification := must(BartMachine(background, x, Classes(d.labels), opts))(t)
	if plots := must(classification.PlotConvergenceDiagnostics())(t); plots.Sigsqs != nil || plots.MhAcceptance == nil || plots.NumNodes == nil || plots.TreeDepths == nil {
		t.Error("the plots of a classification are", plots)
	}
	figure, err = m.PlotSigsqsHistogram(0.95, false)
	check("histogram", figure, err)
	figure, err = m.PlotSigsqsHistogram(0.95, true)
	check("histogram of sigma", figure, err)

	if m.NumIterations() != 70 || m.NumChains() != 2 || m.NumBurnIn() != 40 {
		t.Error(m.NumIterations(), m.NumChains(), m.NumBurnIn())
	}
	record, sigsqs := must(m.SigSqRecord())(t), must(m.GetSigsqs())(t)
	if record.Rows != 71 || record.Cols != 2 {
		t.Error(record.Dims())
	}
	// draw j of a chain is kept in iteration NumBurnIn + j (from 0, without thinning): the last iteration is run and never kept
	for chain := range 2 {
		for j := range 30 {
			if sigsqs[30*chain+j] != record.At(40+j, chain) {
				t.Error("draw", j, "of chain", chain, "is not row", 40+j, "of the record")
			}
		}
	}
	for _, a := range must(m.AcceptanceRecord())(t).Data {
		if a < 0 || a > 1 {
			t.Error(a)
		}
	}
	depths, nodes, err := m.TreeShapes()
	if err != nil || depths.Rows != 60 || depths.Cols != 10 {
		t.Fatal(err)
	}
	for i, depth := range depths.Data {
		if depth < 0 || nodes.Data[i]%2 != 1 || nodes.Data[i] < 2*depth+1 {
			t.Error(depth, nodes.Data[i])
		}
	}
	loaded := new(Model)
	if err := loaded.UnmarshalBinary(must(m.MarshalBinary())(t)); err != nil {
		t.Fatal(err)
	}
	for _, asked := range [][]string{nil, {"sigsqs"}, {"num_nodes", "mh_acceptance"}} {
		if _, err := loaded.PlotConvergenceDiagnostics(asked...); err == nil || loaded.NumIterations() != 0 {
			t.Error("a model from a file has a record", asked)
		}
	}
	some := must(loaded.PlotConvergenceDiagnostics("num_nodes", "tree_depths"))(t)
	check("num_nodes of a loaded model", some.NumNodes, nil)
	check("tree_depths of a loaded model", some.TreeDepths, nil)
	if some.Sigsqs != nil || some.MhAcceptance != nil {
		t.Error("figures nobody asked for")
	}
	_, err = m.PlotConvergenceDiagnostics("depths")
	wantError(t, err, "there is no plot")
	loaded.Close()
	if _, err := loaded.PlotConvergenceDiagnostics(); err != ErrClosed {
		t.Error(err)
	}

	figure, err = PlotYVsYhat(d.y, fitted, nil, NoIntervals, 0.95, true)
	check("y", figure, err)
	figure, err = PlotYVsYhat(d.y, fitted, must(m.CalcCredibleIntervals(background, x, 0.9))(t), CredibleIntervals, 0.9, true)
	check("y with credible intervals", figure, err)
	figure, err = PlotYVsYhat(d.y, fitted, must(m.CalcPredictionIntervals(background, x, 0.9, 0))(t), PredictionIntervals, 0.9, false)
	check("y with prediction intervals", figure, err)
	if _, err := PlotYVsYhat(d.y, fitted[1:], nil, NoIntervals, 0.95, true); err == nil {
		t.Error("lengths are not checked")
	}

	inclusion := must(InvestigateVarImportance(background, x, y, opts, 3, opts.NumTrees, CountSplits))(t)
	mean, sd := inclusion.MeanSD()
	if len(inclusion.Features) != 2 || inclusion.Shares.Rows != 3 || math.Abs(sum(inclusion.Shares.Row(1))-1) > 1e-9 || mean[0] < mean[1] || sd[0] < 0 {
		t.Error(inclusion.Features, mean, sd)
	}
	// the number of trees is that given, not that of the options
	twenty := *opts
	twenty.NumTrees = 20
	if got, want := must(InvestigateVarImportance(background, x, y, opts, 3, 20, CountSplits))(t), must(InvestigateVarImportance(background, x, y, &twenty, 3, 20, CountSplits))(t); !slices.Equal(got.Shares.Data, want.Shares.Data) || slices.Equal(got.Shares.Data, inclusion.Shares.Data) {
		t.Error(got.Shares, inclusion.Shares)
	}
	figure, err = inclusion.Plot(2)
	check("importance", figure, err)
	pairs := must(InteractionInvestigator(background, x, y, opts, 3, opts.NumTrees))(t)
	if pairs.Mean.At(0, 1) < 0 || !math.IsNaN(pairs.Mean.At(1, 0)) {
		t.Error(pairs.Mean)
	}
	figure, err = pairs.Plot(3)
	check("interactions", figure, err)

	values := []float64{0.1, 0.5, 0.9}
	pd := must(m.PdPlot(background, x, "x1", values, 0.95, true))(t)
	check("partial dependence", pd.Figure, nil)
	quiet := must(m.PdPlot(background, x, "x1", values, 0.95, false))(t)
	if quiet.Figure != nil || !slices.Equal(quiet.Averages.Data, pd.Averages.Data) || pd.Averages.Rows != 3 || !slices.Equal(pd.Values, values) {
		t.Error("the plot changes the values, or is there without being asked for")
	}

	rmse := must(RmseByNumTrees(background, x, y, opts, []int{2, 10}, 3, 0))(t)
	heldOut := must(RmseByNumTrees(background, x, y, opts, []int{2, 10}, 3, 0.25))(t)
	if rmse.RMSE.Rows != 3 || rmse.RMSE.Cols != 2 || !rmse.InSample || heldOut.InSample || rmse.RMSE.At(0, 0) <= 0 || rmse.RMSE.At(0, 0) == heldOut.RMSE.At(0, 0) {
		t.Error(rmse, heldOut)
	}
	figure, err = rmse.Plot()
	check("rmse", figure, err)
	figure, err = heldOut.Plot()
	check("rmse of rows held out", figure, err)
	if _, err := RmseByNumTrees(background, x, y, opts, nil, 3, 0); err == nil {
		t.Error("no numbers of trees is no error")
	}

	test := must(CovImportanceTest(background, x, y, opts, []string{"x1"}, 19, 0))(t)
	figure, err = test.Plot(false, n, "bartMachine test for importance of covariate(s): x1")
	check("test", figure, err)

	chosen := must(VarSelectionByPermute(background, x, y, opts, Selection{NumReplicates: 2, NumPermutations: 19, NumTrees: 10, Alpha: 0.05}))(t)
	for j, feature := range chosen.Features {
		local := chosen.Inclusion[j] > chosen.LocalCutoffs[j]
		if isLocal := len(chosen.Local) > 0 && (chosen.Local[0] == feature || chosen.Local[len(chosen.Local)-1] == feature); isLocal != local {
			t.Error(feature, chosen.Inclusion[j], chosen.LocalCutoffs[j], chosen.Local)
		}
	}
	figure, err = chosen.Plot(2)
	check("selection", figure, err)
	if _, err := new(SelectedVariables).Plot(2); err == nil {
		t.Error("an empty selection can be drawn")
	}
}

// The trees drawn to files in the working directory, with the sizes of R's (bindings/reference/illustrations)
func TestPrintTreeIllustrations(t *testing.T) {
	x := referenceTable(t, "regression")
	_, y := referenceProblem(t, "regression", 1)
	_, columns := readColumns(t, "regression", "data.csv")
	numbers := floats(t, columns["y"])
	var sizes, sizesOfLog []image.Rectangle
	for _, line := range strings.Split(string(referenceFile(t, "illustrations", "layouts.txt")), "\n") {
		if rest, ok := strings.CutPrefix(line, "size\tsmall\t"); ok {
			size := floats(t, strings.Split(rest, "\t"))
			sizes = append(sizes, image.Rect(0, 0, int(size[1]), int(size[2])))
		} else if rest, ok := strings.CutPrefix(line, "size\tsmall_log\t"); ok {
			size := floats(t, strings.Split(rest, "\t"))
			sizesOfLog = append(sizesOfLog, image.Rect(0, 0, int(size[1]), int(size[2])))
		}
	}
	if len(sizes) != 4 || len(sizesOfLog) != 4 {
		t.Fatal(sizes, sizesOfLog)
	}
	t.Chdir(t.TempDir())
	files := func(want ...string) {
		t.Helper()
		var names []string
		for _, file := range must(os.ReadDir("."))(t) {
			names = append(names, file.Name())
		}
		if !slices.Equal(names, want) {
			t.Errorf("the files are %v, not %v", names, want)
		}
	}
	clear := func() {
		for _, file := range must(os.ReadDir("."))(t) {
			if err := os.Remove(file.Name()); err != nil {
				t.Fatal(err)
			}
		}
	}
	opts := DefaultOptions()
	opts.NumTrees, opts.NumBurnIn, opts.NumSamples, opts.NumChains, opts.Seed, opts.NumThreads = 3, 50, 4, 1, Seed(5), 1
	plain := must(must(BartMachine(background, x, y, opts))(t).MarshalBinary())(t)
	files()
	opts.PrintTreeIllustrations, opts.Verbose = true, true
	var drawn *Model
	out, _ := said(t, func() (err error) { drawn, err = BartMachine(background, x, y, opts); return err })
	if !strings.HasSuffix(out, "printing the illustrations of the trees of 4 posterior samples, which is slow...\n") {
		t.Error(out)
	}
	if !bytes.Equal(must(drawn.MarshalBinary())(t), plain) {
		t.Error("the drawing changes the model")
	}
	names := []string{"BART_sample_00001.png", "BART_sample_00002.png", "BART_sample_00003.png", "BART_sample_00004.png"}
	files(names...)
	for g, name := range names {
		picture, err := png.Decode(bytes.NewReader(must(os.ReadFile(name))(t)))
		if err != nil || picture.Bounds() != sizes[g] {
			t.Errorf("%s: %v, %v", name, picture, err)
		}
	}
	clear()

	opts.NumTrees, opts.NumBurnIn, opts.NumSamples, opts.Verbose = 2, 5, 2, false
	e := DefaultExtendedOptions()
	e.Heteroskedastic = true
	must(BartMachineExtended(background, x, y, opts, e))(t).Close()
	files(names[:2]...)
	clear()
	thirds := make([]string, len(numbers))
	for i, v := range numbers {
		thirds[i] = "b"
		if v < 5 {
			thirds[i] = "a"
		} else if v >= 9 {
			thirds[i] = "c"
		}
	}
	must(BartMachineOrdinal(background, x, thirds, []string{"a", "b", "c"}, opts, nil))(t).Close()
	files(names[:2]...)
	clear()
	cv := DefaultCVOptions()
	cv.NumTreesCVs, cv.KCVs, cv.Folds = []int{2}, []float64{2}, Folds{KFolds: 2}
	must(BartMachineCV(background, x, y, opts, cv))(t).Model.Close()
	files(names[:2]...)
	clear()
	must(BartMachineOrdinalCV(background, x, thirds, []string{"a", "b", "c"}, opts, nil, cv))(t).Model.Close()
	files(names[:2]...)
	clear()

	// with LogTransform, by BartMachineExtended and by BartMachineExtendedCV: once
	positive := make([]float64, len(numbers))
	for i, v := range numbers {
		positive[i] = v - slices.Min(numbers) + 1
	}
	log := *opts
	log.ResponseTransform, log.NumTrees, log.NumBurnIn, log.NumSamples, log.Seed = LogTransform, 3, 50, 4, Seed(5)
	must(BartMachineExtended(background, x, Values(positive), &log, nil))(t).Close()
	files(names...)
	for g, name := range names {
		picture, err := png.Decode(bytes.NewReader(must(os.ReadFile(name))(t)))
		if err != nil || picture.Bounds() != sizesOfLog[g] {
			t.Errorf("%s: %v, %v", name, picture, err)
		}
	}
	clear()
	log.NumBurnIn, log.NumSamples, log.Verbose = 5, 2, true
	out, _ = said(t, func() error {
		fit, err := BartMachineExtendedCV(background, x, Values(positive), &log, cv)
		if err == nil {
			fit.Model.Close()
		}
		return err
	})
	if strings.Count(out, "printing the illustrations of the trees of 2 posterior samples") != 1 {
		t.Error(out)
	}
	files(names[:2]...)
	clear()

	_, multiclass := BartMachineMulticlass(background, x, thirds, opts, nil)
	_, multiclassCV := BartMachineMulticlassCV(background, x, thirds, opts, nil, cv)
	_, hurdle := BartMachineHurdle(background, x, numbers, opts, nil)
	_, several := BartMachineArr(background, x, y, opts, 2)
	for _, err := range []error{multiclass, multiclassCV, hurdle, several} {
		if err == nil || !strings.Contains(err.Error(), "PrintTreeIllustrations") {
			t.Error(err)
		}
	}
	files()
}
