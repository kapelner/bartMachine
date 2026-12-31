package bartmachine

// #include "bridge.h"
// #include <stdlib.h>
import "C"

import (
	"context"
	"image"
	"runtime"
	"unsafe"
)

// A Figure is one of the plots of the R package bartMachine, drawn by the engine: panels with points, lines and bars, titles and axes. It has no size
// until it is drawn. Go has no screen to show it on, so it becomes an image.Image, which the packages image/png and image/jpeg save.
//
//	plots, err := model.PlotConvergenceDiagnostics()
//	...
//	file, _ := os.Create("sigsqs.png")
//	png.Encode(file, plots.Sigsqs.Image(800, 600, 1))
//
// Its memory belongs to C and is freed by the garbage collector.
type Figure struct {
	figure *C.bart_figure
}

func newFigure(build func(s *session, out **C.bart_figure) error) (*Figure, error) {
	var figure *C.bart_figure
	if err := run(context.Background(), func(s *session) error { return build(s, &figure) }); err != nil {
		return nil, err
	}
	return ownFigure(figure), nil
}

// ownFigure takes over a figure of the engine.
func ownFigure(figure *C.bart_figure) *Figure {
	f := &Figure{figure: figure}
	runtime.AddCleanup(f, func(figure *C.bart_figure) { C.bart_figure_free(figure) }, figure)
	return f
}

// Image draws the figure with width x height pixels. scale enlarges text, marks and lines: 1, or 2 for screens of high density. It panics if the
// sizes are not positive, as image.NewNRGBA does.
func (f *Figure) Image(width, height int, scale float64) *image.NRGBA {
	out := image.NewNRGBA(image.Rect(0, 0, width, height))
	if width <= 0 || height <= 0 || width != int(int32(width)) || height != int(int32(height)) {
		panic("bartmachine: a figure needs a positive width and height")
	}
	err := run(context.Background(), func(s *session) error {
		// the pixels of an NRGBA image are what the engine writes: red, green, blue and alpha, row by row from the top
		return s.check(C.bart_figure_render(f.figure, C.int32_t(width), C.int32_t(height), C.double(scale), (*C.uint8_t)(unsafe.Pointer(&out.Pix[0]))))
	})
	runtime.KeepAlive(f)
	if err != nil {
		panic(err) // only a lack of memory is left
	}
	return out
}

// PNG returns the figure as a PNG file, without compression; image/png writes smaller ones from Image.
func (f *Figure) PNG(width, height int, scale float64) ([]byte, error) {
	if width <= 0 || height <= 0 || width != int(int32(width)) || height != int(int32(height)) {
		return nil, invalid("a figure needs a positive width and height")
	}
	var out []byte
	err := run(context.Background(), func(s *session) error {
		var size C.size_t
		if err := s.check(C.bart_figure_png(f.figure, C.int32_t(width), C.int32_t(height), C.double(scale), nil, &size)); err != nil {
			return err
		}
		out = make([]byte, size)
		return s.check(C.bart_figure_png(f.figure, C.int32_t(width), C.int32_t(height), C.double(scale), (*C.uint8_t)(unsafe.Pointer(&out[0])), &size))
	})
	runtime.KeepAlive(f)
	return out, err
}

// JSON returns the description of the figure, for a program that draws it itself. Its format is in bindings/plot/README.md of the repository.
func (f *Figure) JSON() ([]byte, error) {
	var out []byte
	err := run(context.Background(), func(s *session) error {
		var size C.size_t
		if err := s.check(C.bart_figure_json(f.figure, nil, &size)); err != nil {
			return err
		}
		out = make([]byte, size)
		if err := s.check(C.bart_figure_json(f.figure, (*C.char)(unsafe.Pointer(&out[0])), &size)); err != nil {
			return err
		}
		for len(out) > 0 && out[len(out)-1] == 0 {
			out = out[:len(out)-1]
		}
		return nil
	})
	runtime.KeepAlive(f)
	return out, err
}

// names makes the texts of C, which are freed when the session ends.
func (s *session) names(names []string) **C.char {
	out := make([]*C.char, len(names)+1)
	for i, name := range names {
		text := C.CString(name)
		s.cleanups = append(s.cleanups, func() { C.free(unsafe.Pointer(text)) })
		out[i] = text
	}
	s.pins.Pin(&out[0])
	return &out[0]
}

func sameLength(a, b int) error {
	if a != b {
		return invalid("the arguments have %d and %d rows", a, b)
	}
	return nil
}

// PlotCheckAssumptionErrorNormality draws the QQ plot of the residuals, with the p-value of the Shapiro-Wilk test of their normality.
func PlotCheckAssumptionErrorNormality(residuals []float64) (*Figure, error) {
	return newFigure(func(s *session, out **C.bart_figure) error {
		return s.check(C.bart_plot_residuals_qq(s.numbers(residuals), C.int32_t(len(residuals)), out))
	})
}

// PlotCheckAssumptionHomoskedasticity draws the residuals against x: the fitted values (xIsFitted) or the response.
func PlotCheckAssumptionHomoskedasticity(x, residuals []float64, xIsFitted bool) (*Figure, error) {
	if err := sameLength(len(x), len(residuals)); err != nil {
		return nil, err
	}
	return newFigure(func(s *session, out **C.bart_figure) error {
		return s.check(C.bart_plot_residuals_vs(s.numbers(x), s.numbers(residuals), C.int32_t(len(x)), flag(xIsFitted), out))
	})
}

// The intervals that PlotYVsYhat draws
const (
	NoIntervals = iota
	CredibleIntervals
	PredictionIntervals
)

// PlotYVsYhat draws fitted against actual values, with intervals of the kind NoIntervals (intervals may be nil), CredibleIntervals or
// PredictionIntervals. inSample says in the title whether the rows are those of the training data.
func PlotYVsYhat(y, yHat []float64, intervals []Interval, kind int, confLevel float64, inSample bool) (*Figure, error) {
	if err := sameLength(len(y), len(yHat)); err != nil {
		return nil, err
	}
	var lower, upper []float64
	if kind != NoIntervals {
		if err := sameLength(len(y), len(intervals)); err != nil {
			return nil, err
		}
		for _, i := range intervals {
			lower, upper = append(lower, i.Lower), append(upper, i.Upper)
		}
	}
	return newFigure(func(s *session, out **C.bart_figure) error {
		return s.check(C.bart_plot_y_vs_yhat(s.numbers(y), s.numbers(yHat), s.numbers(lower), s.numbers(upper), C.int32_t(len(y)), C.int32_t(kind),
			C.double(confLevel), flag(inSample), out))
	})
}

func (m *Model) plot(build func(out **C.bart_figure) C.bart_status) (*Figure, error) {
	m.mu.RLock()
	defer m.mu.RUnlock()
	if m.model == nil {
		return nil, ErrClosed
	}
	return newFigure(func(s *session, out **C.bart_figure) error { return s.check(build(out)) })
}

// ConvergencePlots are the figures of Model.PlotConvergenceDiagnostics, by the names of R's argument plots; nil for one that was not asked for.
type ConvergencePlots struct {
	// Sigsqs shows sigma^2 by iteration, with the burn-in; nil for a classification, which has none.
	Sigsqs *Figure
	// MhAcceptance shows the share of the trees whose proposal was accepted, by iteration and chain.
	MhAcceptance *Figure
	// NumNodes and TreeDepths show the numbers of nodes and the depths of the trees by draw.
	NumNodes, TreeDepths *Figure
}

// PlotConvergenceDiagnostics draws the plots of R's plot_convergence_diagnostics(): those of plots, by R's names "sigsqs", "mh_acceptance", "num_nodes" and
// "tree_depths", or all four if none is given. The first two need the record of the sampler, which a model from a file does not have: asking for them is an
// error, so name the other two for such a model.
func (m *Model) PlotConvergenceDiagnostics(plots ...string) (*ConvergencePlots, error) {
	out, classification := new(ConvergencePlots), m.IsClassification()
	if len(plots) == 0 {
		plots = []string{"sigsqs", "mh_acceptance", "num_nodes", "tree_depths"}
	}
	for _, name := range plots {
		var err error
		switch name {
		case "sigsqs":
			if !classification {
				out.Sigsqs, err = m.plot(func(out **C.bart_figure) C.bart_status { return C.bart_plot_sigsqs(m.model, out) })
			}
		case "mh_acceptance":
			out.MhAcceptance, err = m.plot(func(out **C.bart_figure) C.bart_status { return C.bart_plot_acceptance(m.model, out) })
		case "num_nodes":
			out.NumNodes, err = m.plot(func(out **C.bart_figure) C.bart_status { return C.bart_plot_tree_num_nodes(m.model, out) })
		case "tree_depths":
			out.TreeDepths, err = m.plot(func(out **C.bart_figure) C.bart_status { return C.bart_plot_tree_depths(m.model, out) })
		default:
			err = invalid("there is no plot %q; the plots are sigsqs, mh_acceptance, num_nodes, tree_depths", name)
		}
		if err != nil {
			return nil, err
		}
	}
	return out, nil
}

// PlotSigsqsHistogram draws the histogram of the draws of sigma^2, or of sigma, with a credible interval (regression).
func (m *Model) PlotSigsqsHistogram(confLevel float64, sigma bool) (*Figure, error) {
	return m.plot(func(out **C.bart_figure) C.bart_status {
		return C.bart_plot_sigsq_histogram(m.model, C.double(confLevel), flag(sigma), out)
	})
}

// Plot draws the mean shares of the splits of the numVarPlot most used features, with error bars if there are several models.
func (r *ReplicateInclusion) Plot(numVarPlot int) (*Figure, error) {
	mean, sd := r.MeanSD()
	return newFigure(func(s *session, out **C.bart_figure) error {
		return s.check(C.bart_plot_var_importance(s.names(r.Features), s.numbers(mean), s.numbers(sd), C.int32_t(len(r.Features)), C.int32_t(r.Shares.Rows),
			C.int32_t(numVarPlot), out))
	})
}

// Plot draws the numVarPlot pairs of features that interact most.
func (r *ReplicateInteractions) Plot(numVarPlot int) (*Figure, error) {
	return newFigure(func(s *session, out **C.bart_figure) error {
		return s.check(C.bart_plot_interactions(s.names(r.Features), s.numbers(r.Mean.Data), s.numbers(r.SD.Data), C.int32_t(len(r.Features)),
			C.int32_t(r.NumReplicates), C.int32_t(numVarPlot), out))
	})
}

// plotPartialDependence draws the averages of Model.PdPlot.
func plotPartialDependence(values []float64, averages *Matrix[float64], confLevel float64, feature string, classification bool) (*Figure, error) {
	if err := sameLength(len(values), averages.Rows); err != nil {
		return nil, err
	}
	return newFigure(func(s *session, out **C.bart_figure) error {
		return s.check(C.bart_plot_partial_dependence(s.numbers(values), C.int32_t(len(values)), s.numbers(averages.Data), C.int32_t(averages.Cols),
			C.double(confLevel), *s.names([]string{feature}), flag(classification), out))
	})
}

// Plot draws the errors by the number of trees.
func (r *RMSEByNumTrees) Plot() (*Figure, error) {
	sizes := make([]int32, len(r.TreeCounts))
	for i, trees := range r.TreeCounts {
		sizes[i] = int32(trees)
	}
	if err := sameLength(len(sizes), r.RMSE.Cols); err != nil {
		return nil, err
	}
	return newFigure(func(s *session, out **C.bart_figure) error {
		return s.check(C.bart_plot_rmse_by_num_trees(s.integers(sizes), C.int32_t(len(sizes)), s.numbers(r.RMSE.Data), C.int32_t(r.RMSE.Rows),
			flag(r.InSample), out))
	})
}

// Plot draws the fits of the permuted models and that of the model itself. title is, for example, "bartMachine omnibus test for covariate
// importance"; numRows is the number of rows of the data.
func (t *PermutationTest) Plot(classification bool, numRows int, title string) (*Figure, error) {
	return newFigure(func(s *session, out **C.bart_figure) error {
		return s.check(C.bart_plot_permutation_test(C.double(t.Fit), s.numbers(t.PermutedFits), C.int32_t(len(t.PermutedFits)), C.double(t.PValue),
			flag(classification), C.int32_t(numRows), *s.names([]string{title}), out))
	})
}

// plotMulticlassPartialDependence draws the averages of MulticlassModel.PdPlot, a panel per class with one scale.
func plotMulticlassPartialDependence(values []float64, averages NamedArray, classLabels []string, confLevel float64, feature string) (*Figure, error) {
	d := averages.Dims
	if len(d) != 3 || len(averages.Values) != d[0]*d[1]*d[2] {
		return nil, invalid("the averages must have the dimensions values x draws x classes")
	}
	if err := sameLength(len(values), d[0]); err != nil {
		return nil, err
	}
	if err := sameLength(len(classLabels), d[2]); err != nil {
		return nil, err
	}
	return newFigure(func(s *session, out **C.bart_figure) error {
		return s.check(C.bart_plot_multiclass_partial_dependence(s.numbers(values), C.int32_t(d[0]), s.numbers(averages.Values), C.int32_t(d[1]),
			s.names(classLabels), C.int32_t(d[2]), C.double(confLevel), *s.names([]string{feature}), out))
	})
}

// Plot draws the average shares over the forests of the numVarPlot most used features.
func (v *MulticlassImportance) Plot(numVarPlot int) (*Figure, error) {
	if err := sameLength(len(v.Features), len(v.Mean)); err != nil {
		return nil, err
	}
	return newFigure(func(s *session, out **C.bart_figure) error {
		return s.check(C.bart_plot_multiclass_var_importance(s.names(v.Features), s.numbers(v.Mean), C.int32_t(len(v.Features)), C.int32_t(numVarPlot), out))
	})
}

// PlotMulticlass is Plot for the result of CovImportanceTestMulticlass. title is, for example, "bartMachine omnibus test for covariate importance
// (multiclass)".
func (t *PermutationTest) PlotMulticlass(title string) (*Figure, error) {
	return newFigure(func(s *session, out **C.bart_figure) error {
		return s.check(C.bart_plot_multiclass_permutation_test(C.double(t.Fit), s.numbers(t.PermutedFits), C.int32_t(len(t.PermutedFits)), C.double(t.PValue),
			*s.names([]string{title}), out))
	})
}

// PlotOrdinal is Plot for the result of CovImportanceTestOrdinal. title is, for example, "bartMachine omnibus test for covariate importance".
func (t *PermutationTest) PlotOrdinal(title string) (*Figure, error) {
	return newFigure(func(s *session, out **C.bart_figure) error {
		return s.check(C.bart_plot_ordinal_permutation_test(C.double(t.Fit), s.numbers(t.PermutedFits), C.int32_t(len(t.PermutedFits)), C.double(t.PValue),
			*s.names([]string{title}), out))
	})
}

// Plot draws the local and the global procedures of the selection, for the numVarPlot most used features.
func (v *SelectedVariables) Plot(numVarPlot int) (*Figure, error) {
	if v.chosen == nil {
		return nil, invalid("the selection was not made by VarSelectionByPermute")
	}
	return newFigure(func(s *session, out **C.bart_figure) error {
		return s.check(C.bart_plot_variable_selection(s.names(v.Features), C.int32_t(len(v.Features)), s.numbers(v.Inclusion), s.integers(v.chosen.Data),
			s.numbers(v.LocalCutoffs), C.double(v.GlobalMaxCutoff), s.numbers(v.GlobalSECutoffs), C.int32_t(numVarPlot), out))
	})
}

// ShapiroWilk tests the normality of 3 to 5000 numbers, as R's shapiro.test(): the statistic W and the p-value.
func ShapiroWilk(x []float64) (w, pValue float64, err error) {
	result := make([]float64, 2)
	err = run(context.Background(), func(s *session) error {
		return s.check(C.bart_shapiro_wilk(s.numbers(x), C.int32_t(len(x)), s.numbers(result[:1]), s.numbers(result[1:])))
	})
	return result[0], result[1], err
}

// illustrate draws the trees of a model that was just built to files in the working directory, if the options ask for it.
func (s *session) illustrate(opts *Options, model *C.bart_model) error {
	if !opts.PrintTreeIllustrations {
		return nil
	}
	if opts.Verbose {
		err := s.say(func(buffer *C.char, size *C.size_t) C.bart_status {
			return C.bart_tree_illustrations_message(model, buffer, size)
		})
		if err != nil {
			return err
		}
	}
	return s.check(C.bart_print_tree_illustrations(model, nil, nil, nil))
}

// noIllustrations refuses to draw the models that R does not draw.
func (o *Options) noIllustrations(models string) error {
	if o != nil && o.PrintTreeIllustrations {
		return invalid("PrintTreeIllustrations is not available for %s", models)
	}
	return nil
}
