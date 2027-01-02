package bartmachine

// #include "bridge.h"
// #include <stdlib.h>
import "C"

import (
	"context"
	"fmt"
	"os"
	"runtime"
	"strings"
	"sync"
	"unsafe"
)

// A Model is a fitted model: posterior draws of sums of trees. Several goroutines can use it at once. Its memory belongs to C and is
// freed by Close or, some time after the last use, by the garbage collector.
type Model struct {
	mu            sync.RWMutex // Close waits until nobody uses the model
	model         *C.bart_model
	cleanup       runtime.Cleanup
	numThreads    int
	verbose       bool
	other, target string
	hasClasses    bool
}

func newModel(model *C.bart_model, numThreads int) *Model {
	m := &Model{model: model, numThreads: numThreads}
	m.readClasses()
	m.cleanup = runtime.AddCleanup(m, func(model *C.bart_model) { C.bart_free(model) }, model)
	return m
}

// readClasses takes the names of the classes from the engine, which has those of a file.
func (m *Model) readClasses() {
	if m.hasClasses = C.bart_num_labels(m.model) == 2; m.hasClasses {
		m.target, m.other = C.GoString(C.bart_label(m.model, 0)), C.GoString(C.bart_label(m.model, 1)) // that coded 1 first
	}
}

// giveClasses gives the engine the names of the classes, which it writes into the file: an error if the model has others, or these in the other order.
func (s *session) giveClasses(m *Model, other, target string) error {
	for _, name := range []string{other, target} {
		if strings.ContainsRune(name, 0) {
			return invalid("the class %q has a zero byte", name)
		}
	}
	if err := s.check(C.bart_set_labels(m.model, s.names([]string{target, other}))); err != nil {
		return err
	}
	m.readClasses()
	return nil
}

// fitted is the model of a fit, with the names of the classes of y.
func (s *session) fitted(model *C.bart_model, y Response, opts *Options) (*Model, error) {
	m := newModel(model, opts.NumThreads)
	m.verbose = opts.Verbose
	if y.classification {
		if err := s.giveClasses(m, y.other, y.target); err != nil {
			m.Close()
			return nil, err
		}
	}
	return m, nil
}

// BartMachine builds a model of y at the rows of x: for regression if y is made by Values, for classification if by Classes or ClassesOf. When ctx is done, it stops
// within about 0.1 seconds and returns the error of ctx; this holds for every function with a context.
func BartMachine(ctx context.Context, x *Table, y Response, opts *Options) (*Model, error) {
	if opts == nil {
		opts = DefaultOptions()
	}
	var m *Model
	err := problem(ctx, x, y, opts, func(s *session, p *data) error {
		var model *C.bart_model
		if opts.Verbose {
			if err := s.say(s.fitMessages(p, y)); err != nil {
				return err
			}
		}
		err := s.withProgress(opts.Progress, func(progress C.bart_progress, user unsafe.Pointer) C.bart_status {
			return C.bart_fit(p.table, p.y, p.options, p.numThreads, progress, user, &model)
		})
		if err != nil {
			return err
		}
		if m, err = s.fitted(model, y, opts); err != nil {
			return err
		}
		if err = s.illustrate(opts, model); err != nil {
			m.Close()
			m = nil
		}
		return err
	})
	return m, err
}

// Replicates builds numModels more models of y at the rows of x with the options opts, with other trees: with the model of BartMachine first, they are
// R's bartMachineArr(model, R = numModels + 1), bit for bit, as their seeds follow from opts.Seed. PredictBartMachineArr averages their predictions.
func Replicates(ctx context.Context, x *Table, y Response, opts *Options, numModels int) ([]*Model, error) {
	if opts == nil {
		opts = DefaultOptions()
	}
	count, err := int32Of("the number of models", numModels)
	if err != nil {
		return nil, err
	}
	if count < 1 {
		return nil, invalid("there must be at least one replicate")
	}
	var models []*Model
	err = problem(ctx, x, y, opts, func(s *session, p *data) error {
		out := C.malloc(C.size_t(count) * C.size_t(unsafe.Sizeof(uintptr(0))))
		if out == nil {
			return &Error{Message: "out of memory"}
		}
		defer C.free(out)
		list := unsafe.Slice((**C.bart_model)(out), int(count))
		err := s.withProgress(opts.Progress, func(progress C.bart_progress, user unsafe.Pointer) C.bart_status {
			return C.bart_replicates(p.table, p.y, p.options, count, p.numThreads, progress, user, (**C.bart_model)(out))
		})
		if err != nil {
			return err // the engine gives all the models or none
		}
		for i, model := range list {
			m, err := s.fitted(model, y, opts)
			if err != nil {
				for _, m := range models {
					m.Close()
				}
				for _, model := range list[i+1:] {
					C.bart_free(model)
				}
				models = nil
				return err
			}
			models = append(models, m)
		}
		return nil
	})
	return models, err
}

// BartMachineArr builds R's bartMachineArr(model, R = numModels): the model of BartMachine and numModels - 1 Replicates, whose predictions PredictBartMachineArr
// averages as R's predict() does. R's default is 10 models.
func BartMachineArr(ctx context.Context, x *Table, y Response, opts *Options, numModels int) ([]*Model, error) {
	if numModels < 1 {
		return nil, invalid("there must be at least one model")
	}
	if err := opts.noIllustrations("arrays of models"); err != nil {
		return nil, err
	}
	first, err := BartMachine(ctx, x, y, opts)
	if err != nil {
		return nil, err
	}
	models := []*Model{first}
	if numModels > 1 {
		more, err := Replicates(ctx, x, y, opts, numModels-1)
		if err != nil {
			first.Close()
			return nil, err
		}
		models = append(models, more...)
	}
	return models, nil
}

// Close frees the memory of the model, after the calls that use it have returned. Later calls return ErrClosed. Closing twice is fine.
func (m *Model) Close() error {
	m.mu.Lock()
	defer m.mu.Unlock()
	if m.model != nil {
		m.cleanup.Stop()
		C.bart_free(m.model)
		m.model = nil
	}
	return nil
}

// use runs f while the model cannot be closed. The lock also keeps m, and so the memory in C, from the garbage collector.
func (m *Model) use(ctx context.Context, f func(s *session) error) error {
	m.mu.RLock()
	defer m.mu.RUnlock()
	if m.model == nil {
		return ErrClosed
	}
	return run(ctx, f)
}

// number returns a property of the model, or 0 if it is closed.
func (m *Model) number(f func() C.int32_t) (n int) {
	m.mu.RLock()
	defer m.mu.RUnlock()
	if m.model != nil {
		n = int(f())
	}
	return n
}

// BartMachineSave writes the model to a file that bartMachine's packages for all languages read. It has the names of the two classes of a
// classification model; the training data are not in it.
func (m *Model) BartMachineSave(path string) error {
	data, err := m.MarshalBinary()
	if err != nil {
		return err
	}
	return os.WriteFile(path, data, 0o644)
}

// SaveVersion writes a version of the model file: 1 (the layout of bartMachine 2.2, for programs that read only that) or 2 (the compact trees), which hold no names
// of classes (give them to SetClasses after BartMachineLoad), 3 (a classification with them), or 0, what BartMachineSave writes: the version that holds all of the
// model. BartMachineLoad reads all of them.
func (m *Model) SaveVersion(path string, version int) error {
	data, err := m.MarshalBinaryVersion(version)
	if err != nil {
		return err
	}
	return os.WriteFile(path, data, 0o644)
}

// MarshalBinary returns what BartMachineSave writes to a file: version 2 of the model file, or 3 for a classification. It makes a Model an encoding.BinaryMarshaler.
func (m *Model) MarshalBinary() (data []byte, err error) {
	err = m.use(context.Background(), func(s *session) error {
		data, err = s.bytes(func(buffer *C.uchar, size *C.size_t) C.bart_status { return C.bart_serialize(m.model, buffer, size) })
		return err
	})
	return data, err
}

// MarshalBinaryVersion returns what SaveVersion writes to a file.
func (m *Model) MarshalBinaryVersion(version int) (data []byte, err error) {
	v, err := int32Of("version", version)
	if err != nil {
		return nil, err
	}
	err = m.use(context.Background(), func(s *session) error {
		data, err = s.bytes(func(buffer *C.uchar, size *C.size_t) C.bart_status {
			return C.bart_serialize_version(m.model, v, buffer, size)
		})
		return err
	})
	return data, err
}

// bytes returns what C writes into a buffer after saying how large it must be.
func (s *session) bytes(write func(buffer *C.uchar, size *C.size_t) C.bart_status) ([]byte, error) {
	var size C.size_t
	if err := s.check(write(nil, &size)); err != nil {
		return nil, err
	}
	data := make([]byte, size)
	if size == 0 {
		return data, nil
	}
	if err := s.check(write((*C.uchar)(unsafe.Pointer(&data[0])), &size)); err != nil {
		return nil, err
	}
	return data[:size], nil
}

// UnmarshalBinary replaces the model by the one in data, the bytes of a file. It makes a Model an encoding.BinaryUnmarshaler.
func (m *Model) UnmarshalBinary(data []byte) error {
	var model *C.bart_model
	err := run(context.Background(), func(s *session) error {
		var first *C.uchar
		if len(data) > 0 {
			first = (*C.uchar)(unsafe.Pointer(&data[0]))
		}
		return s.check(C.bart_deserialize(first, C.size_t(len(data)), &model))
	})
	if err != nil {
		return err
	}
	if err := m.Close(); err != nil {
		return err
	}
	m.mu.Lock()
	defer m.mu.Unlock()
	m.model, m.numThreads = model, runtime.GOMAXPROCS(0)
	m.readClasses()
	m.cleanup = runtime.AddCleanup(m, func(model *C.bart_model) { C.bart_free(model) }, model)
	return nil
}

// IsClassification reports whether the model predicts the probability of a class.
func (m *Model) IsClassification() bool {
	return m.number(func() C.int32_t { return C.bart_is_classification(m.model) }) != 0
}

// NumTrees returns the number of trees.
func (m *Model) NumTrees() int {
	return m.number(func() C.int32_t { return C.bart_num_trees(m.model) })
}

// NumSamples returns the number of posterior draws.
func (m *Model) NumSamples() int {
	return m.number(func() C.int32_t { return C.bart_num_samples(m.model) })
}

// NumFeatures returns the number of features; see FeatureNames.
func (m *Model) NumFeatures() int {
	return m.number(func() C.int32_t { return C.bart_num_features(m.model) })
}

// FeatureNames returns the names of the features, which the trees split on: the columns of numbers, an indicator per level of each factor (color_red) and,
// with MissingIndicators, those of missing values (M_x).
func (m *Model) FeatureNames() []string {
	m.mu.RLock()
	defer m.mu.RUnlock()
	names := make([]string, C.bart_num_features(m.model))
	for j := range names {
		names[j] = C.GoString(C.bart_feature_name(m.model, C.int32_t(j)))
	}
	return names
}

// A TrainingColumn is a column of the data that a model was built with.
type TrainingColumn struct {
	Name string
	// Levels of a factor; nil for a column of numbers
	Levels []string
}

// TrainingColumns returns the columns that new data must have.
func (m *Model) TrainingColumns() []TrainingColumn {
	m.mu.RLock()
	defer m.mu.RUnlock()
	columns := make([]TrainingColumn, C.bart_num_columns(m.model))
	for j := range columns {
		c := C.int32_t(j)
		columns[j].Name = C.GoString(C.bart_column_name(m.model, c))
		for l := range C.bart_column_num_levels(m.model, c) {
			columns[j].Levels = append(columns[j].Levels, C.GoString(C.bart_column_level(m.model, c, l)))
		}
	}
	return columns
}

// Classes returns the names of the two classes of a classification model; target is the one whose probability is predicted. known is false for
// regression, and for a model from a file without names until SetClasses.
func (m *Model) Classes() (other, target string, known bool) {
	m.mu.RLock()
	defer m.mu.RUnlock()
	return m.other, m.target, m.hasClasses
}

// SetClasses names the two classes of a classification model that came from a file without their names (of bartMachine 2.2, or of version 1 or 2). The names of a
// model that has some must be the same in the same order, else it is an error.
func (m *Model) SetClasses(other, target string) error {
	if !m.IsClassification() {
		return invalid("only an open classification model has classes")
	}
	m.mu.Lock()
	defer m.mu.Unlock()
	if m.model == nil {
		return ErrClosed
	}
	return run(context.Background(), func(s *session) error { return s.giveClasses(m, other, target) })
}

// SetNumThreads sets how many threads predictions use: at first those of the Options, or GOMAXPROCS for a model from a file. The results do not
// depend on it.
func (m *Model) SetNumThreads(n int) {
	m.mu.Lock()
	defer m.mu.Unlock()
	m.numThreads = n
}

// SetVerbose sets whether predictions warn on the standard error, as R does, of features of new data that the training data did not have, which are
// ignored (NewDataWarning): at first as Options.Verbose, false for a model from a file.
func (m *Model) SetVerbose(verbose bool) {
	m.mu.Lock()
	defer m.mu.Unlock()
	m.verbose = verbose
}

func (m *Model) newDataWarning(table *C.bart_table) func(buffer *C.char, size *C.size_t) C.bart_status {
	return func(buffer *C.char, size *C.size_t) C.bart_status {
		return C.bart_new_data_warning(m.model, table, buffer, size)
	}
}

// NewDataWarning returns R's warning about features of new data that the training data did not have (columns, or levels of a factor), which
// predictions ignore; "" if there are none.
func (m *Model) NewDataWarning(x *Table) (text string, err error) {
	err = m.use(context.Background(), func(s *session) error {
		table, err := s.table(x)
		if err != nil {
			return err
		}
		text, err = s.text(m.newDataWarning(table))
		return err
	})
	return text, err
}

// newTable is the table of new data to predict at, with the warning if the model is verbose.
func (m *Model) newTable(s *session, x *Table) (*C.bart_table, error) {
	table, err := s.table(x)
	if err == nil && m.verbose {
		err = s.warn(m.newDataWarning(table))
	}
	return table, err
}

// at calls f with new data, the number of threads and room for perRow numbers per row.
func (m *Model) at(ctx context.Context, x *Table, perRow func() int, f func(x *C.bart_table, threads C.int32_t, out *C.double) C.bart_status) (*Matrix[float64], error) {
	var out *Matrix[float64]
	err := m.use(ctx, func(s *session) error {
		table, err := m.newTable(s, x)
		if err != nil {
			return err
		}
		threads, err := int32Of("the number of threads", m.numThreads)
		if err != nil {
			return err
		}
		out = newMatrix[float64](x.numRows, perRow())
		return s.check(f(table, threads, s.numbers(out.Data)))
	})
	if err != nil {
		return nil, err
	}
	return out, nil
}

func columns(n int) func() int { return func() int { return n } }

func (m *Model) draws() int { return int(C.bart_num_samples(m.model)) }

// Predict returns the posterior mean at every row of x: of the response or, for classification, of the probability of the target class. x needs
// the columns of the training data, in any order; others are ignored.
func (m *Model) Predict(ctx context.Context, x *Table) ([]float64, error) {
	out, err := m.at(ctx, x, columns(1), func(x *C.bart_table, threads C.int32_t, out *C.double) C.bart_status {
		return C.bart_predict(m.model, x, threads, out)
	})
	if err != nil {
		return nil, err
	}
	return out.Data, nil
}

// PredictVia returns the mean, the median or the mode of the posterior draws at every row of x, for a regression (R's summarize_posterior_via); a classification takes only the mean.
func (m *Model) PredictVia(ctx context.Context, x *Table, summarizePosteriorVia SummarizePosteriorVia) ([]float64, error) {
	out, err := m.at(ctx, x, columns(1), func(x *C.bart_table, threads C.int32_t, out *C.double) C.bart_status {
		return C.bart_predict_via(m.model, x, C.int32_t(summarizePosteriorVia), threads, out)
	})
	if err != nil {
		return nil, err
	}
	return out.Data, nil
}

// PredictClass returns the class at every row of x: the target class where its probability is more than probRuleClass (R's prob_rule_class).
func (m *Model) PredictClass(ctx context.Context, x *Table, probRuleClass float64) ([]string, error) {
	p, err := m.Predict(ctx, x)
	if err != nil {
		return nil, err
	}
	other, target, known := m.Classes()
	if !known {
		return nil, errNoClasses
	}
	return labelsAbove(p, probRuleClass, other, target), nil
}

// TestPredictions are the predictions for data whose response is known, and their errors: what Model.BartPredictForTestData returns. What does not apply to
// the kind of model is nil.
type TestPredictions struct {
	// YHat are the predictions of a regression, and E the errors, the response minus them.
	YHat, E []float64
	// YHatLabels are the predicted classes of a classification, and PHat the probabilities of the target class.
	YHatLabels []string
	PHat       []float64
	// RegressionErrors are L1, L2 and RMSE of a regression.
	RegressionErrors *RegressionErrors
	// ClassificationErrors of a classification count the target class first.
	ClassificationErrors *ClassificationErrors
}

// BartPredictForTestData is R's bart_predict_for_test_data(): it predicts at the rows of newData, compares with their response newY and returns both. newY is
// made by Values for a regression, by Classes or ClassesOf for a classification; the class whose probability is predicted is the model's, and rows of one
// class only are fine here. probRuleClass, for a classification, is the probability above which the target class is predicted (0.5 in R).
func (m *Model) BartPredictForTestData(ctx context.Context, newData *Table, newY Response, probRuleClass float64) (*TestPredictions, error) {
	return m.BartPredictForTestDataVia(ctx, newData, newY, probRuleClass, ViaMean)
}

// BartPredictForTestDataVia is BartPredictForTestData with the predictions of PredictVia. The errors are those of these predictions.
func (m *Model) BartPredictForTestDataVia(ctx context.Context, newData *Table, newY Response, probRuleClass float64, summarizePosteriorVia SummarizePosteriorVia) (*TestPredictions, error) {
	if m.IsClassification() && summarizePosteriorVia != ViaMean {
		return nil, invalid("summarize_posterior_via is for regression: the predictions of this model are the posterior means of class probabilities")
	}
	if m.IsClassification() {
		return m.testClasses(ctx, newData, newY.labels, probRuleClass)
	}
	if newY.err != nil {
		return nil, newY.err
	}
	if newY.classification {
		return nil, invalid("the model is a regression, and newY has classes")
	}
	if err := sameRows("newY", len(newY.y), newData); err != nil {
		return nil, err
	}
	yHat, err := m.PredictVia(ctx, newData, summarizePosteriorVia)
	if err != nil {
		return nil, err
	}
	errs, err := ErrorsOfRegression(newY.y, yHat)
	if err != nil {
		return nil, err
	}
	e := make([]float64, len(yHat))
	for i := range e {
		e[i] = newY.y[i] - yHat[i]
	}
	return &TestPredictions{YHat: yHat, E: e, RegressionErrors: &errs}, nil
}

func (m *Model) testClasses(ctx context.Context, newData *Table, labels []string, probRuleClass float64) (*TestPredictions, error) {
	other, target, known := m.Classes()
	if !known {
		return nil, errNoClasses
	}
	if labels == nil {
		return nil, invalid("the model is a classification, and newY has no classes")
	}
	if err := sameRows("newY", len(labels), newData); err != nil {
		return nil, err
	}
	y := make([]float64, len(labels))
	for i, label := range labels {
		switch label {
		case target:
			y[i] = 1
		case other:
		default:
			return nil, invalid("newY has the class %q, which the model was not trained on", label)
		}
	}
	p, err := m.Predict(ctx, newData)
	if err != nil {
		return nil, err
	}
	errs, err := ErrorsOfClassification(y, p, probRuleClass)
	if err != nil {
		return nil, err
	}
	return &TestPredictions{YHatLabels: labelsAbove(p, probRuleClass, other, target), PHat: p, ClassificationErrors: &errs}, nil
}

var errNoClasses = invalid("the model has no names of classes; give those of a classification model from a file to SetClasses")

// labelsAbove are the classes of rows with the probabilities p of target.
func labelsAbove(p []float64, probRuleClass float64, other, target string) []string {
	labels := make([]string, len(p))
	for i := range p {
		labels[i] = other
		if p[i] > probRuleClass {
			labels[i] = target
		}
	}
	return labels
}

// BartMachineGetPosterior returns all posterior draws of the mean response or the probability: a row per row of x and a column per draw.
func (m *Model) BartMachineGetPosterior(ctx context.Context, x *Table) (*Matrix[float64], error) {
	return m.at(ctx, x, m.draws, func(x *C.bart_table, threads C.int32_t, out *C.double) C.bart_status {
		return C.bart_posterior(m.model, x, threads, out)
	})
}

// An Interval has a lower and an upper end.
type Interval struct{ Lower, Upper float64 }

func intervals(ends *Matrix[float64], err error) ([]Interval, error) {
	if err != nil {
		return nil, err
	}
	out := make([]Interval, ends.Rows)
	for i := range out {
		out[i] = Interval{ends.At(i, 0), ends.At(i, 1)}
	}
	return out, nil
}

// CalcCredibleIntervals returns, for every row of x, an interval that holds the mean response, or the probability, with the posterior probability confLevel.
func (m *Model) CalcCredibleIntervals(ctx context.Context, x *Table, confLevel float64) ([]Interval, error) {
	return intervals(m.at(ctx, x, columns(2), func(x *C.bart_table, threads C.int32_t, out *C.double) C.bart_status {
		return C.bart_credible_intervals(m.model, x, C.double(confLevel), threads, out)
	}))
}

// CalcPredictionIntervals returns, for every row of x, an interval that holds a new response with probability confLevel (regression): with
// numDrawsPerRow 0 (R's default) from the exact quantiles of the posterior predictive distribution, else from so many simulated responses per row.
func (m *Model) CalcPredictionIntervals(ctx context.Context, x *Table, confLevel float64, numDrawsPerRow int) ([]Interval, error) {
	if numDrawsPerRow < 0 {
		return nil, invalid("numDrawsPerRow must not be negative")
	}
	draws, err := int32Of("numDrawsPerRow", numDrawsPerRow)
	if err != nil {
		return nil, err
	}
	return intervals(m.at(ctx, x, columns(2), func(x *C.bart_table, threads C.int32_t, out *C.double) C.bart_status {
		return C.bart_prediction_intervals(m.model, x, C.double(confLevel), draws, threads, out)
	}))
}

// A PdPlot is what Model.PdPlot returns.
type PartialDependence struct {
	// Values are those that the feature was set to.
	Values []float64
	// Averages has the average prediction over the rows, a row per value and a column per posterior draw. For classification it is on the probit scale.
	Averages *Matrix[float64]
	// Figure is R's plot of them with credible intervals, or nil if it was not asked for.
	Figure *Figure
}

// PdPlot is R's pd_plot(): the average over the rows of x of the prediction when the feature j, one of FeatureNames, has each of values. plot also draws them,
// with credible intervals of the probability confLevel, as R does.
func (m *Model) PdPlot(ctx context.Context, x *Table, j string, values []float64, confLevel float64, plot bool) (*PartialDependence, error) {
	averages, err := m.partialDependence(ctx, x, j, values)
	if err != nil {
		return nil, err
	}
	pd := &PartialDependence{Values: values, Averages: averages}
	if plot {
		if pd.Figure, err = plotPartialDependence(values, averages, confLevel, j, m.IsClassification()); err != nil {
			return nil, err
		}
	}
	return pd, nil
}

func (m *Model) partialDependence(ctx context.Context, x *Table, feature string, values []float64) (*Matrix[float64], error) {
	names := m.FeatureNames()
	var out *Matrix[float64]
	err := m.use(ctx, func(s *session) error {
		j := 0
		for j < len(names) && names[j] != feature {
			j++
		}
		if j == len(names) {
			return invalid("the model has no feature %q", feature)
		}
		table, err := s.table(x)
		if err != nil {
			return err
		}
		numValues, err := int32Of("the number of values", len(values))
		if err != nil {
			return err
		}
		threads, err := int32Of("the number of threads", m.numThreads)
		if err != nil {
			return err
		}
		out = newMatrix[float64](len(values), m.draws())
		return s.check(C.bart_partial_dependence(m.model, table, C.int32_t(j), s.numbers(values), numValues, threads, s.numbers(out.Data)))
	})
	if err != nil {
		return nil, err
	}
	return out, nil
}

// GetSigsqs returns the posterior draws of sigma^2, the variance of the errors (regression).
func (m *Model) GetSigsqs() ([]float64, error) {
	var out []float64
	err := m.use(context.Background(), func(s *session) error {
		draws := make([]float64, m.draws())
		if err := s.check(C.bart_sigsqs(m.model, s.numbers(draws))); err != nil {
			return err
		}
		out = draws
		return nil
	})
	return out, err
}

// TreeShapes returns the depth of the deepest leaf and the number of nodes of every tree: two matrices with a row per draw and a column per tree.
func (m *Model) TreeShapes() (depths, numNodes *Matrix[int32], err error) {
	err = m.use(context.Background(), func(s *session) error {
		depths, numNodes = newMatrix[int32](m.draws(), int(C.bart_num_trees(m.model))), newMatrix[int32](m.draws(), int(C.bart_num_trees(m.model)))
		return s.check(C.bart_tree_shapes(m.model, s.integers(depths.Data), s.integers(numNodes.Data)))
	})
	return depths, numNodes, err
}

// NumIterations returns the iterations of each chain, the burn-in included: the length of the record of the sampler. A model has the record only in the
// program that built it: for a model from a file this is 0, and the functions that need the record fail.
func (m *Model) NumIterations() int {
	return m.number(func() C.int32_t { return C.bart_num_iterations(m.model) })
}

// NumChains returns the number of chains.
func (m *Model) NumChains() int {
	return m.number(func() C.int32_t { return C.bart_num_chains(m.model) })
}

// NumBurnIn returns the iterations of each chain that were thrown away.
func (m *Model) NumBurnIn() int {
	return m.number(func() C.int32_t { return C.bart_num_burn_in(m.model) })
}

func (m *Model) record(fill func(out *C.double) C.bart_status) (*Matrix[float64], error) {
	var out *Matrix[float64]
	err := m.use(context.Background(), func(s *session) error {
		out = newMatrix[float64](int(C.bart_num_iterations(m.model))+1, int(C.bart_num_chains(m.model)))
		return s.check(fill(s.numbers(out.Data)))
	})
	return out, err
}

// SigSqRecord returns sigma^2 after every iteration, the burn-in included (regression): a column per chain; row 0 is the start.
func (m *Model) SigSqRecord() (*Matrix[float64], error) {
	return m.record(func(out *C.double) C.bart_status { return C.bart_sigsq_record(m.model, out) })
}

// AcceptanceRecord returns the share of the trees whose proposal was accepted in every iteration: a column per chain; row 0 is 0.
func (m *Model) AcceptanceRecord() (*Matrix[float64], error) {
	return m.record(func(out *C.double) C.bart_status { return C.bart_acceptance_record(m.model, out) })
}

// A CountType says what is counted of the use of a feature: R's argument type.
type CountType int

const (
	// CountSplits counts every split (R's type = "splits", the default there).
	CountSplits CountType = iota
	// CountTrees counts the trees that split on the feature, once however often they do (R's type = "trees").
	CountTrees
)

func (t CountType) flag() (C.int32_t, error) {
	if t != CountSplits && t != CountTrees {
		return 0, invalid("the type must be CountSplits or CountTrees")
	}
	return flag(t == CountTrees), nil
}

// GetVarCountsOverChain returns how often the trees split on each feature, or with CountTrees how many trees do (R's get_var_counts_over_chain()): a row
// per draw and a column per feature.
func (m *Model) GetVarCountsOverChain(countType CountType) (*Matrix[int32], error) {
	trees, err := countType.flag()
	if err != nil {
		return nil, err
	}
	var out *Matrix[int32]
	err = m.use(context.Background(), func(s *session) error {
		out = newMatrix[int32](m.draws(), int(C.bart_num_features(m.model)))
		return s.check(C.bart_inclusion_counts(m.model, trees, s.integers(out.Data)))
	})
	return out, err
}

// perFeature returns a number per feature, in the order of FeatureNames.
func (m *Model) perFeature(fill func(out *C.double) C.bart_status) ([]float64, error) {
	var out []float64
	err := m.use(context.Background(), func(s *session) error {
		numbers := make([]float64, int(C.bart_num_features(m.model)))
		if err := s.check(fill(s.numbers(numbers))); err != nil {
			return err
		}
		out = numbers
		return nil
	})
	return out, err
}

// GetVarPropsOverChain returns the share of every feature, in the order of FeatureNames, among the splits of all draws, or with CountTrees among the uses by
// their trees (R's get_var_props_over_chain()). The shares are NaN if no tree has a split.
func (m *Model) GetVarPropsOverChain(countType CountType) ([]float64, error) {
	trees, err := countType.flag()
	if err != nil {
		return nil, err
	}
	return m.perFeature(func(out *C.double) C.bart_status { return C.bart_inclusion_shares(m.model, trees, out) })
}

// SplitProbabilities returns the posterior means of the split probabilities of the sparse prior, in the order of FeatureNames (R's fit$split_probs).
// It is an error for a model without Options.Sparse, and for one from a file, which does not keep them.
func (m *Model) SplitProbabilities() ([]float64, error) {
	return m.perFeature(func(out *C.double) C.bart_status { return C.bart_split_probabilities(m.model, out) })
}

// SplitConcentrations returns the draws of the concentration of the Dirichlet distribution of the split probabilities after every iteration, the
// burn-in included (R's fit$split_concentrations): a column per chain; row 0 is the start. Errors are those of SplitProbabilities.
func (m *Model) SplitConcentrations() (*Matrix[float64], error) {
	return m.record(func(out *C.double) C.bart_status { return C.bart_split_concentrations(m.model, out) })
}

// InteractionCounts returns how many trees split on one feature below a split on another. Only elements (i, j) with i <= j are counted; the others are 0.
func (m *Model) InteractionCounts() (*Matrix[int32], error) {
	var out *Matrix[int32]
	err := m.use(context.Background(), func(s *session) error {
		p := int(C.bart_num_features(m.model))
		out = newMatrix[int32](p, p)
		return s.check(C.bart_interaction_counts(m.model, s.integers(out.Data)))
	})
	return out, err
}

// A Convergence says how well the chains have converged, judged by the draws of sigma^2 or, for classification, of the number of leaves.
type Convergence struct {
	// RHat is the split R-hat, which is near 1 when the chains agree. That of sigma^2 is often large, and no reason by itself for a longer burn-in, which can
	// predict better or worse; Summary has that of f(x).
	RHat float64
	// ESSBulk and ESSTail are the numbers of independent draws that would tell as much about the center and the tails of the distribution.
	ESSBulk, ESSTail float64
}

// Convergence returns diagnostics of the chains.
func (m *Model) Convergence() (Convergence, error) {
	out := make([]float64, 3)
	err := m.use(context.Background(), func(s *session) error {
		return s.check(C.bart_convergence(m.model, s.numbers(out)))
	})
	return Convergence{out[0], out[1], out[2]}, err
}

// PredictBartMachineArr returns the average of the predictions of several models at the rows of x, as R's predict() of a bartMachineArr (bit for
// bit): models of the same data with different seeds, which must have the same columns and be all for regression or all for classification. It
// uses the threads of the first model.
func PredictBartMachineArr(ctx context.Context, models []*Model, x *Table) ([]float64, error) {
	if len(models) == 0 {
		return nil, invalid("there are no models to average")
	}
	// every model stays open, and in memory, until the engine has returned
	for _, m := range models {
		m.mu.RLock()
		defer m.mu.RUnlock()
		if m.model == nil {
			return nil, ErrClosed
		}
	}
	count, err := int32Of("the number of models", len(models))
	if err != nil {
		return nil, err
	}
	threads, err := int32Of("the number of threads", models[0].numThreads)
	if err != nil {
		return nil, err
	}
	var out []float64
	err = run(ctx, func(s *session) error {
		table, err := models[0].newTable(s, x)
		if err != nil {
			return err
		}
		pointers := C.malloc(C.size_t(len(models)) * C.size_t(unsafe.Sizeof(uintptr(0))))
		if pointers == nil {
			return &Error{Message: "out of memory"}
		}
		defer C.free(pointers)
		list := unsafe.Slice((**C.bart_model)(pointers), len(models))
		for i, m := range models {
			list[i] = m.model
		}
		out = make([]float64, x.numRows)
		return s.check(C.bart_average_prediction((**C.bart_model)(pointers), count, table, threads, s.numbers(out)))
	})
	return out, err
}

// Summary returns R's summary() (and print()) of the model: the text of R's summary.bartMachine, line for line. A classification model names its
// classes in the confusion matrix (those of Classes, else "1" and "0") and uses the cut-off 0.5; see SummaryWith. A loaded model, as in R, has no
// in-sample statistics. String gives a line instead. With test data, one HeldOutData, it also has the held-out errors, as R's summary(new_data = , new_y = ).
func (m *Model) Summary(test ...HeldOutData) (string, error) {
	var classes []string
	if other, target, known := m.Classes(); known {
		classes = []string{other, target}
	}
	return m.SummaryWith(classes, 0.5, test...)
}

// SummaryWith is Summary with the names of the two classes, nil or in the order of Classes (other, then target, whose probability is predicted:
// R's level coded 1), and the cut-off probRuleClass of the confusion matrix (R's prob_rule_class).
func (m *Model) SummaryWith(classes []string, probRuleClass float64, test ...HeldOutData) (string, error) {
	if classes != nil && len(classes) != 2 {
		return "", invalid("a classification model has two classes, not %d", len(classes))
	}
	var out []byte
	err := m.use(context.Background(), func(s *session) error {
		var label1, label0 *C.char
		if classes != nil {
			label1, label0 = C.CString(classes[1]), C.CString(classes[0])
			defer C.free(unsafe.Pointer(label1))
			defer C.free(unsafe.Pointer(label0))
		}
		var size C.size_t
		if err := s.check(C.bart_summary(m.model, label1, label0, C.double(probRuleClass), nil, &size)); err != nil {
			return err
		}
		out = make([]byte, size)
		if err := s.check(C.bart_summary(m.model, label1, label0, C.double(probRuleClass), (*C.char)(unsafe.Pointer(&out[0])), &size)); err != nil {
			return err
		}
		for len(out) > 0 && out[len(out)-1] == 0 {
			out = out[:len(out)-1]
		}
		return nil
	})
	if err != nil {
		return "", err
	}
	_, text, err := m.heldOut(test, classes, probRuleClass, string(out))
	return text, err
}

// NumRows returns the number of rows of the training data, or 0 for a loaded model, whose file does not keep it.
func (m *Model) NumRows() int {
	return m.number(func() C.int32_t { return C.bart_num_rows(m.model) })
}

// String describes the model in a line, such as "bartmachine.Model for regression, 50 trees, 1000 draws, 3 features"; Summary gives R's summary.
func (m *Model) String() string {
	m.mu.RLock()
	closed := m.model == nil
	m.mu.RUnlock()
	if closed {
		return "bartmachine.Model (closed)"
	}
	kind := "regression"
	if m.IsClassification() {
		kind = "classification"
	}
	return fmt.Sprintf("bartmachine.Model for %s, %d trees, %d draws, %d features", kind, m.NumTrees(), m.NumSamples(), m.NumFeatures())
}
