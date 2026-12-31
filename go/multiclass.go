package bartmachine

// Multiclass classification (bartMachine 2.3.0): a response of three or more classes, as R's bartMachine() with a factor of more than two levels.

// #include "bridge.h"
// #include <stdlib.h>
import "C"

import (
	"context"
	"os"
	"runtime"
	"slices"
	"sync"
	"unsafe"
)

const (
	KindMulticlassSequential        Kind = C.BART_KIND_MULTICLASS_SEQUENTIAL
	KindMulticlassProbitIndependent Kind = C.BART_KIND_MULTICLASS_PROBIT_INDEPENDENT
	KindMulticlassProbit            Kind = C.BART_KIND_MULTICLASS_PROBIT
	KindMulticlassLogit             Kind = C.BART_KIND_MULTICLASS_LOGIT
)

// A MulticlassMethod is how a multiclass model is built.
type MulticlassMethod int

const (
	// Sequential: K - 1 binary probit models, one class after the other
	Sequential MulticlassMethod = C.BART_MULTICLASS_SEQUENTIAL
	// ProbitIndependent: the multinomial probit with independent utilities (R's default)
	ProbitIndependent MulticlassMethod = C.BART_MULTICLASS_PROBIT_INDEPENDENT
	// Probit: the multinomial probit with correlated utilities and their covariance
	Probit MulticlassMethod = C.BART_MULTICLASS_PROBIT
	// Logit: multinomial logistic regression (Murray 2021), without Options.SampleK true, NumWarmStart and DispersedStarts
	Logit MulticlassMethod = C.BART_MULTICLASS_LOGIT
)

// MulticlassOptions are the settings of multiclass classification, besides the Options. Start from DefaultMulticlassOptions; nil means the
// defaults.
type MulticlassOptions struct {
	MulticlassMethod MulticlassMethod
	// ClassOrder (sequential): the classes in the order of the binary models, all of them or all but the last; nil: their sorted order
	ClassOrder []string
	// ReferenceClass (probit): the class whose utility is 0; "": the last
	ReferenceClass string
	// GammaVariance, PhiDF, PhiScale (probit): the prior of the covariance; NaN for the engine's defaults of the last two
	GammaVariance, PhiDF, PhiScale float64
	// NumMC (probit): the normal vectors of the simulated probabilities of predictions
	NumMC int
}

// DefaultMulticlassOptions returns the defaults of the engine.
func DefaultMulticlassOptions() *MulticlassOptions {
	var c C.bart_multiclass_options
	C.bart_multiclass_options_default(&c, C.sizeof_bart_multiclass_options)
	return &MulticlassOptions{MulticlassMethod: MulticlassMethod(c.method), GammaVariance: float64(c.gamma_variance), PhiDF: float64(c.phi_df),
		PhiScale: float64(c.phi_scale), NumMC: int(c.num_mc)}
}

// classesOf returns the different labels sorted by their bytes, and the code of every row.
func classesOf(labels []string) ([]string, []int32) {
	classes := slices.Clone(labels)
	slices.Sort(classes)
	classes = slices.Compact(classes)
	codes := make([]int32, len(labels))
	for i, l := range labels {
		k, _ := slices.BinarySearch(classes, l)
		codes[i] = int32(k)
	}
	return classes, codes
}

func codeOf(classes []string, label string) (int32, error) {
	k := slices.Index(classes, label)
	if k < 0 {
		return 0, invalid("there is no class %q", label)
	}
	return int32(k), nil
}

// multiclassData are the arguments that functions which build multiclass models share, in their form for C.
type multiclassData struct {
	table      *C.bart_table
	codes      *C.int32_t
	names      **C.char
	numClasses C.int32_t
	options    *C.bart_options
	multiclass *C.bart_multiclass_options
	numThreads C.int32_t
}

// fitMessages are what R prints before the sampler starts.
func (p *multiclassData) fitMessages(buffer *C.char, size *C.size_t) C.bart_status {
	return C.bart_multiclass_fit_messages(p.numClasses, p.multiclass, buffer, size)
}

func multiclassProblem(ctx context.Context, x *Table, labels []string, opts *Options, m *MulticlassOptions, f func(s *session, p *multiclassData) error) error {
	if m == nil {
		m = DefaultMulticlassOptions()
	}
	if err := sameRows("the response", len(labels), x); err != nil {
		return err
	}
	classes, codes := classesOf(labels)
	return run(ctx, func(s *session) error {
		p := &multiclassData{codes: s.integers(codes), numClasses: C.int32_t(len(classes))}
		var err error
		if p.table, err = s.table(x); err != nil {
			return err
		}
		if p.options, err = s.options(opts, x, false); err != nil {
			return err
		}
		if p.numThreads, err = int32Of("NumThreads", opts.NumThreads); err != nil {
			return err
		}
		c := new(C.bart_multiclass_options)
		C.bart_multiclass_options_default(c, C.sizeof_bart_multiclass_options)
		c.method = C.int32_t(m.MulticlassMethod)
		if m.ClassOrder != nil {
			order := make([]int32, len(m.ClassOrder))
			for i, class := range m.ClassOrder {
				if order[i], err = codeOf(classes, class); err != nil {
					return err
				}
			}
			c.class_order = s.integers(append(order, 0)[:max(1, len(order))]) // never NULL: an empty order is one of the wrong length
			c.num_class_order = C.int32_t(len(order))
		}
		if m.ReferenceClass != "" {
			k, err := codeOf(classes, m.ReferenceClass)
			if err != nil {
				return err
			}
			c.reference_class = C.int32_t(k)
		}
		c.gamma_variance, c.phi_df, c.phi_scale = C.double(m.GammaVariance), C.double(m.PhiDF), C.double(m.PhiScale)
		if c.num_mc, err = int32Of("NumMC", m.NumMC); err != nil {
			return err
		}
		p.multiclass = c
		p.names = s.names(classes)
		return f(s, p)
	})
}

// BartMachineMulticlass builds a model of labels, three or more classes, at the rows of x. Contexts and Options.Progress work as for BartMachine.
func BartMachineMulticlass(ctx context.Context, x *Table, labels []string, opts *Options, m *MulticlassOptions) (*MulticlassModel, error) {
	if opts == nil {
		opts = DefaultOptions()
	}
	if err := opts.noIllustrations("models of three or more classes"); err != nil {
		return nil, err
	}
	var model *MulticlassModel
	err := multiclassProblem(ctx, x, labels, opts, m, func(s *session, p *multiclassData) error {
		if opts.Verbose {
			if err := s.say(p.fitMessages); err != nil {
				return err
			}
		}
		var out *C.bart_multiclass
		err := s.withProgress(opts.Progress, func(progress C.bart_progress, user unsafe.Pointer) C.bart_status {
			return C.bart_fit_multiclass(p.table, p.codes, p.names, p.numClasses, p.options, p.multiclass, p.numThreads, progress, user, &out)
		})
		if err == nil {
			model = fittedMulticlass(out, opts)
		}
		return err
	})
	return model, err
}

// BartMachineClasses builds a model of class labels as R's bartMachine() does: a classification *Model for two classes, a *MulticlassModel with the
// default MulticlassOptions for more.
func BartMachineClasses(ctx context.Context, x *Table, labels []string, opts *Options) (AnyModel, error) {
	classes, _ := classesOf(labels)
	if len(classes) > 2 {
		return BartMachineMulticlass(ctx, x, labels, opts, nil)
	}
	return BartMachine(ctx, x, Classes(labels), opts)
}

// A MulticlassModel is a model of three or more classes. The file holds its class labels, so a loaded model has them. Several goroutines can use
// it at once; Close or the garbage collector frees it.
type MulticlassModel struct {
	mu         sync.RWMutex
	model      *C.bart_multiclass
	cleanup    runtime.Cleanup
	numThreads int
	verbose    bool
}

func newMulticlassModel(model *C.bart_multiclass, numThreads int) *MulticlassModel {
	m := &MulticlassModel{model: model, numThreads: numThreads}
	m.cleanup = runtime.AddCleanup(m, func(model *C.bart_multiclass) { C.bart_multiclass_free(model) }, model)
	return m
}

// fittedMulticlass is a model that was just built, with the settings that it keeps.
func fittedMulticlass(model *C.bart_multiclass, opts *Options) *MulticlassModel {
	m := newMulticlassModel(model, opts.NumThreads)
	m.verbose = opts.Verbose
	return m
}

// Close frees the model, after the calls that use it have returned. Later calls return ErrClosed.
func (m *MulticlassModel) Close() error {
	m.mu.Lock()
	defer m.mu.Unlock()
	if m.model != nil {
		m.cleanup.Stop()
		C.bart_multiclass_free(m.model)
		m.model = nil
	}
	return nil
}

func (m *MulticlassModel) use(ctx context.Context, f func(s *session) error) error {
	m.mu.RLock()
	defer m.mu.RUnlock()
	if m.model == nil {
		return ErrClosed
	}
	return run(ctx, f)
}

func (m *MulticlassModel) number(f func() C.int32_t) (n int) {
	m.mu.RLock()
	defer m.mu.RUnlock()
	if m.model != nil {
		n = int(f())
	}
	return n
}

// BartMachineSave writes the model (version 3 of the model file, with the class labels), which R's bart_machine_load() reads too.
func (m *MulticlassModel) BartMachineSave(path string) error {
	data, err := m.MarshalBinary()
	if err != nil {
		return err
	}
	return os.WriteFile(path, data, 0o644)
}

// MarshalBinary returns what BartMachineSave writes to a file.
func (m *MulticlassModel) MarshalBinary() (data []byte, err error) {
	err = m.use(context.Background(), func(s *session) error {
		data, err = s.bytes(func(buffer *C.uchar, size *C.size_t) C.bart_status {
			return C.bart_multiclass_serialize(m.model, buffer, size)
		})
		return err
	})
	return data, err
}

// UnmarshalBinary replaces the model by the one in data, the bytes of a file.
func (m *MulticlassModel) UnmarshalBinary(data []byte) error {
	var model *C.bart_multiclass
	err := run(context.Background(), func(s *session) error {
		return s.check(C.bart_multiclass_deserialize(bytesPointer(data), C.size_t(len(data)), &model))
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
	m.cleanup = runtime.AddCleanup(m, func(model *C.bart_multiclass) { C.bart_multiclass_free(model) }, model)
	return nil
}

// Kind returns one of the KindMulticlass kinds, or 0 if the model is closed.
func (m *MulticlassModel) Kind() Kind {
	return Kind(m.number(func() C.int32_t { return C.bart_multiclass_kind(m.model) }))
}

// Method returns how the model was built.
func (m *MulticlassModel) Method() MulticlassMethod {
	return MulticlassMethod(m.number(func() C.int32_t { return C.bart_multiclass_method(m.model) }))
}

// NumSamples returns the number of posterior draws, and NumTrees the trees of every forest.
func (m *MulticlassModel) NumSamples() int {
	return m.number(func() C.int32_t { return C.bart_multiclass_num_samples(m.model) })
}
func (m *MulticlassModel) NumTrees() int {
	return m.number(func() C.int32_t { return C.bart_multiclass_num_trees(m.model) })
}

// ClassLabels returns the classes, sorted by their bytes: the columns of the probabilities are in this order.
func (m *MulticlassModel) ClassLabels() []string {
	m.mu.RLock()
	defer m.mu.RUnlock()
	if m.model == nil {
		return nil
	}
	labels := make([]string, C.bart_multiclass_num_classes(m.model))
	for k := range labels {
		labels[k] = C.GoString(C.bart_multiclass_class_label(m.model, C.int32_t(k)))
	}
	return labels
}

// ClassOrder returns the class of every forest and then the last class: sequential, the order of the binary models; probit, the classes of the
// utilities, then the reference class.
func (m *MulticlassModel) ClassOrder() []string {
	labels := m.ClassLabels()
	m.mu.RLock()
	defer m.mu.RUnlock()
	if m.model == nil || len(labels) == 0 {
		return nil
	}
	codes := make([]C.int32_t, len(labels))
	n := int(C.bart_multiclass_class_order(m.model, &codes[0]))
	out := make([]string, 0, n)
	for _, k := range codes[:min(n, len(codes))] {
		out = append(out, labels[k])
	}
	return out
}

// ReferenceClass returns the class whose utility is 0 (probit), or "".
func (m *MulticlassModel) ReferenceClass() string {
	k := m.number(func() C.int32_t { return C.bart_multiclass_reference_class(m.model) })
	if labels := m.ClassLabels(); k >= 0 && k < len(labels) {
		return labels[k]
	}
	return ""
}

// TrainingColumns returns the columns that new data must have.
func (m *MulticlassModel) TrainingColumns() []TrainingColumn {
	m.mu.RLock()
	defer m.mu.RUnlock()
	if m.model == nil {
		return nil
	}
	columns := make([]TrainingColumn, C.bart_multiclass_num_columns(m.model))
	for j := range columns {
		c := C.int32_t(j)
		columns[j].Name = C.GoString(C.bart_multiclass_column_name(m.model, c))
		for l := range C.bart_multiclass_column_num_levels(m.model, c) {
			columns[j].Levels = append(columns[j].Levels, C.GoString(C.bart_multiclass_column_level(m.model, c, l)))
		}
	}
	return columns
}

// FeatureNames returns the features of the trees.
func (m *MulticlassModel) FeatureNames() []string {
	m.mu.RLock()
	defer m.mu.RUnlock()
	if m.model == nil {
		return nil
	}
	names := make([]string, C.bart_multiclass_num_features(m.model))
	for j := range names {
		names[j] = C.GoString(C.bart_multiclass_feature_name(m.model, C.int32_t(j)))
	}
	return names
}

// SetNumThreads sets the number of threads of predictions; the results do not depend on it.
func (m *MulticlassModel) SetNumThreads(n int) {
	m.mu.Lock()
	defer m.mu.Unlock()
	m.numThreads = n
}

// SetVerbose sets whether predictions warn on the standard error, as R does, of features of new data that the training data did not have, which are
// ignored (NewDataWarning): at first as Options.Verbose, false for a model from a file.
func (m *MulticlassModel) SetVerbose(verbose bool) {
	m.mu.Lock()
	defer m.mu.Unlock()
	m.verbose = verbose
}

func (m *MulticlassModel) newDataWarning(table *C.bart_table) func(buffer *C.char, size *C.size_t) C.bart_status {
	return func(buffer *C.char, size *C.size_t) C.bart_status {
		return C.bart_multiclass_new_data_warning(m.model, table, buffer, size)
	}
}

// NewDataWarning returns R's warning about features of new data that the training data did not have (columns, or levels of a factor), which
// predictions ignore; "" if there are none.
func (m *MulticlassModel) NewDataWarning(x *Table) (text string, err error) {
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
func (m *MulticlassModel) newTable(s *session, x *Table) (*C.bart_table, error) {
	table, err := s.table(x)
	if err == nil && m.verbose {
		err = s.warn(m.newDataWarning(table))
	}
	return table, err
}

func (m *MulticlassModel) at(ctx context.Context, x *Table, size func(n, s, k int) int,
	f func(t *C.bart_table, threads C.int32_t, out *C.double) C.bart_status) ([]float64, int, error) {
	var out []float64
	var n int
	err := m.use(ctx, func(s *session) error {
		table, err := m.newTable(s, x)
		if err != nil {
			return err
		}
		threads, err := int32Of("the number of threads", m.numThreads)
		if err != nil {
			return err
		}
		n = x.numRows
		out = make([]float64, max(1, size(n, int(C.bart_multiclass_num_samples(m.model)), int(C.bart_multiclass_num_classes(m.model)))))
		return s.check(f(table, threads, s.numbers(out)))
	})
	return out, n, err
}

// Predict returns the posterior mean of every class probability: a row per row of x, a column per class (in the order of ClassLabels).
func (m *MulticlassModel) Predict(ctx context.Context, x *Table) (*Matrix[float64], error) {
	out, n, err := m.at(ctx, x, func(n, _, k int) int { return n * k }, func(t *C.bart_table, threads C.int32_t, out *C.double) C.bart_status {
		return C.bart_multiclass_probabilities(m.model, t, threads, out, nil)
	})
	if err != nil {
		return nil, err
	}
	return &Matrix[float64]{Rows: n, Cols: len(out) / max(1, n), Data: out}, nil
}

// BartMachineGetPosterior returns every posterior draw of the class probabilities: dimensions rows x draws x classes, the row fastest.
func (m *MulticlassModel) BartMachineGetPosterior(ctx context.Context, x *Table) (NamedArray, error) {
	out, n, err := m.at(ctx, x, func(n, s, k int) int { return n * s * k }, func(t *C.bart_table, threads C.int32_t, out *C.double) C.bart_status {
		return C.bart_multiclass_probabilities(m.model, t, threads, nil, out)
	})
	return NamedArray{Name: "draws", Dims: []int{n, m.NumSamples(), len(m.ClassLabels())}, Values: out}, err
}

// CalcCredibleIntervals returns the central intervals of every class probability: dimensions rows x 2 (lower, upper) x classes.
func (m *MulticlassModel) CalcCredibleIntervals(ctx context.Context, x *Table, confLevel float64) (NamedArray, error) {
	out, n, err := m.at(ctx, x, func(n, _, k int) int { return 2 * n * k }, func(t *C.bart_table, threads C.int32_t, out *C.double) C.bart_status {
		return C.bart_multiclass_credible_intervals(m.model, t, C.double(confLevel), threads, out)
	})
	return NamedArray{Name: "credible_intervals", Dims: []int{n, 2, len(m.ClassLabels())}, Values: out}, err
}

// PredictClass returns the class of every row with the largest probability.
func (m *MulticlassModel) PredictClass(ctx context.Context, x *Table) ([]string, error) {
	p, err := m.Predict(ctx, x)
	if err != nil {
		return nil, err
	}
	return mostProbable(p, m.ClassLabels()), nil
}

func mostProbable(p *Matrix[float64], labels []string) []string {
	out := make([]string, p.Rows)
	for i := range out {
		best, row := 0, p.Row(i)
		for k := range row {
			if row[k] > row[best] {
				best = k
			}
		}
		out[i] = labels[best]
	}
	return out
}

// Summary returns R's summary() (and print()) of the model, line for line: the method, the order of the classes or the reference class and the mean
// covariance of the utilities, the size of the training data, the build and the in-sample confusion matrix. A loaded model, as in R, has no
// in-sample information.
// With test data, one HeldOutData, it also has the held-out errors.
func (m *MulticlassModel) Summary(test ...HeldOutData) (text string, err error) {
	err = m.use(context.Background(), func(s *session) error {
		text, err = s.text(func(buffer *C.char, size *C.size_t) C.bart_status {
			return C.bart_multiclass_summary(m.model, buffer, size)
		})
		return err
	})
	if err != nil {
		return "", err
	}
	_, text, err = m.heldOut(test, text)
	return text, err
}

// A MulticlassPartialDependence is what MulticlassModel.PdPlot returns.
type MulticlassPartialDependence struct {
	// Values are those that the feature was set to.
	Values []float64
	// Averages has the average probabilities over the rows: dimensions values x draws x classes, the value fastest.
	Averages NamedArray
	// Figure is R's plot of them, a panel per class, or nil if it was not asked for.
	Figure *Figure
}

// PdPlot is R's pd_plot() of a multiclass model: the averages over the rows of x of the class probabilities when the feature j, one of FeatureNames, has each
// of values. plot also draws them, with credible intervals of the probability confLevel, as R does.
func (m *MulticlassModel) PdPlot(ctx context.Context, x *Table, j string, values []float64, confLevel float64, plot bool) (*MulticlassPartialDependence, error) {
	averages, err := m.partialDependence(ctx, x, j, values)
	if err != nil {
		return nil, err
	}
	pd := &MulticlassPartialDependence{Values: values, Averages: averages}
	if plot {
		if pd.Figure, err = plotMulticlassPartialDependence(values, averages, m.ClassLabels(), confLevel, j); err != nil {
			return nil, err
		}
	}
	return pd, nil
}

func (m *MulticlassModel) partialDependence(ctx context.Context, x *Table, feature string, values []float64) (NamedArray, error) {
	names, a := m.FeatureNames(), NamedArray{Name: "partial_dependence", Dims: []int{len(values), m.NumSamples(), len(m.ClassLabels())}}
	err := m.use(ctx, func(s *session) error {
		j := slices.Index(names, feature)
		if j < 0 {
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
		a.Values = make([]float64, a.Dims[0]*a.Dims[1]*a.Dims[2])
		return s.check(C.bart_multiclass_partial_dependence(m.model, table, C.int32_t(j), s.numbers(values), numValues, threads, s.numbers(a.Values)))
	})
	if err != nil {
		return NamedArray{}, err
	}
	return a, nil
}

// MulticlassImportance says how much the forests of a multiclass model use every feature. MulticlassModel.InvestigateVarImportance returns it.
type MulticlassImportance struct {
	// Features in the order of FeatureNames
	Features []string
	// Mean is the average share of every feature over the forests, by which R sorts them.
	Mean []float64
	// Forests are the classes of the forests, of the sequential method followed by " vs later".
	Forests []string
	// ByForest is the share of every feature: a row per forest, a column per feature.
	ByForest *Matrix[float64]
}

// InvestigateVarImportance returns the share of every feature among the splits of every forest, or with CountTrees among the uses by its trees (R's
// investigate_var_importance() of a multiclass model, which fits no other models). A loaded model has it too.
func (m *MulticlassModel) InvestigateVarImportance(countType CountType) (*MulticlassImportance, error) {
	trees, err := countType.flag()
	if err != nil {
		return nil, err
	}
	var r Results
	err = m.use(context.Background(), func(s *session) (err error) {
		r, err = s.results(func(out **C.bart_results) C.bart_status {
			return C.bart_multiclass_inclusion(m.model, trees, out)
		})
		return err
	})
	if err != nil {
		return nil, err
	}
	labels, later := m.ClassLabels(), ""
	if m.Method() == Sequential {
		later = " vs later"
	}
	v := &MulticlassImportance{Features: m.FeatureNames(), Mean: r.Values("mean"), ByForest: r.Get("by_forest").Matrix()}
	for _, k := range r.Values("forest_class") {
		v.Forests = append(v.Forests, labels[int(k)]+later)
	}
	return v, nil
}

// CovImportanceTestMulticlass is CovImportanceTest for three or more classes (R's cov_importance_test() of a multiclass model): the fits are in-sample multiclass
// Brier scores, so the smaller the better. The sequential method reports its progress only at the end.
func CovImportanceTestMulticlass(ctx context.Context, x *Table, labels []string, opts *Options, m *MulticlassOptions, covariates []string,
	numPermutations int) (*PermutationTest, error) {
	if opts == nil {
		opts = DefaultOptions()
	}
	if numPermutations < 1 {
		return nil, invalid("there must be at least one permutation")
	}
	test := new(PermutationTest)
	err := multiclassProblem(ctx, x, labels, opts, m, func(s *session, p *multiclassData) error {
		positions, err := x.positions(covariates)
		if err != nil {
			return err
		}
		permutations, err := int32Of("numPermutations", numPermutations)
		if err != nil {
			return err
		}
		test.PermutedFits = make([]float64, numPermutations)
		result := make([]float64, 2)
		err = s.withProgress(opts.Progress, func(progress C.bart_progress, user unsafe.Pointer) C.bart_status {
			return C.bart_multiclass_permutation_test(p.table, p.codes, p.names, p.numClasses, p.options, p.multiclass, s.integers(positions),
				C.int32_t(len(positions)), permutations, p.numThreads, progress, user, s.numbers(result[:1]), s.numbers(test.PermutedFits), s.numbers(result[1:]))
		})
		test.Fit, test.PValue = result[0], result[1]
		return err
	})
	if err != nil {
		return nil, err
	}
	return test, nil
}

// MulticlassTestPredictions are the predictions for data whose classes are known, and their errors: what MulticlassModel.BartPredictForTestData returns.
type MulticlassTestPredictions struct {
	// YHat are the predicted classes, and PHat the probabilities: a row per row of the data, a column per class.
	YHat []string
	PHat *Matrix[float64]
	// Errors are those that MulticlassModel.Errors gives: counts, misclassified, brier, log_loss.
	Errors Results
}

// BartPredictForTestData is R's bart_predict_for_test_data(): it predicts at the rows of newData, compares with their classes newY and returns both.
func (m *MulticlassModel) BartPredictForTestData(ctx context.Context, newData *Table, newY []string) (*MulticlassTestPredictions, error) {
	if err := sameRows("newY", len(newY), newData); err != nil {
		return nil, err
	}
	p, err := m.Predict(ctx, newData)
	if err != nil {
		return nil, err
	}
	errs, err := m.Errors(newY, p)
	if err != nil {
		return nil, err
	}
	return &MulticlassTestPredictions{YHat: mostProbable(p, m.ClassLabels()), PHat: p, Errors: errs}, nil
}

// FitResults returns what fitting gives (nothing after loading): p_hat_train, counts, misclassified, brier, log_loss, the numbers of leaves and,
// for the probit, sigma22.
func (m *MulticlassModel) FitResults() (Results, error) {
	var r Results
	err := m.use(context.Background(), func(s *session) error {
		var err error
		r, err = s.results(func(out **C.bart_results) C.bart_status { return C.bart_multiclass_fit_results(m.model, out) })
		return err
	})
	return r, err
}

// Errors returns the errors of class probabilities (a row per label, a column per class) for the classes labels: counts, misclassified, brier,
// log_loss.
func (m *MulticlassModel) Errors(labels []string, probabilities *Matrix[float64]) (Results, error) {
	classes := m.ClassLabels()
	if probabilities == nil || probabilities.Rows != len(labels) || probabilities.Cols != len(classes) || len(probabilities.Data) != len(labels)*len(classes) {
		return nil, invalid("the probabilities must have a row per label and a column per class")
	}
	codes := make([]int32, len(labels))
	for i, l := range labels {
		var err error
		if codes[i], err = codeOf(classes, l); err != nil {
			return nil, err
		}
	}
	rows, err := int32Of("the number of rows", len(labels))
	if err != nil {
		return nil, err
	}
	var r Results
	err = run(context.Background(), func(s *session) error {
		var err error
		r, err = s.results(func(out **C.bart_results) C.bart_status {
			return C.bart_multiclass_errors(s.integers(codes), s.numbers(probabilities.Data), rows, C.int32_t(len(classes)), out)
		})
		return err
	})
	return r, err
}

// Covariances returns, for the probit, the covariance of the utilities of every kept sample: dimensions D x D x draws (D = classes - 1), in the
// order of ClassOrder.
func (m *MulticlassModel) Covariances() (NamedArray, error) {
	d, draws := max(0, len(m.ClassLabels())-1), m.NumSamples()
	out := make([]float64, max(1, d*d*draws))
	err := m.use(context.Background(), func(s *session) error { return s.check(C.bart_multiclass_covariances(m.model, s.numbers(out))) })
	return NamedArray{Name: "covariances", Dims: []int{d, d, draws}, Values: out[:d*d*draws]}, err
}
