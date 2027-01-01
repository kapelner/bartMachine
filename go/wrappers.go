package bartmachine

// The models built on the existing fits (bartMachine 2.3.0): causal effects, survival, competing risks, recurrent events, hurdle models and counts, as R's
// bart_machine_causal(), bart_machine_survival(), bart_machine_competing_risks(), bart_machine_recurrent(), bart_machine_hurdle() and bart_machine_count().

// #include "bridge.h"
// #include <stdlib.h>
import "C"

import (
	"context"
	"math"
	"os"
	"runtime"
	"slices"
	"strings"
	"sync"
	"unsafe"
)

// A Kind is the kind of model that a model file holds.
type Kind int

const (
	KindRegression     Kind = C.BART_KIND_REGRESSION
	KindClassification Kind = C.BART_KIND_CLASSIFICATION
	KindCausal         Kind = C.BART_KIND_CAUSAL
	KindSurvival       Kind = C.BART_KIND_SURVIVAL
	KindCompetingRisks Kind = C.BART_KIND_COMPETING_RISKS
	KindRecurrent      Kind = C.BART_KIND_RECURRENT
	KindHurdle         Kind = C.BART_KIND_HURDLE
	KindCount          Kind = C.BART_KIND_COUNT
)

// String returns the engine's name of the kind: "regression", "classification", "causal", "survival", "competing_risks", "recurrent", "hurdle", "count".
func (k Kind) String() string { return C.GoString(C.bart_kind_name(C.int32_t(k))) }

// KindOf returns the kind of model in the bytes of a model file.
func KindOf(data []byte) (Kind, error) {
	var kind C.int32_t
	err := run(context.Background(), func(s *session) error {
		return s.check(C.bart_kind_of(bytesPointer(data), C.size_t(len(data)), &kind))
	})
	return Kind(kind), err
}

// KindOfFile returns the kind of model in a model file.
func KindOfFile(path string) (Kind, error) {
	data, err := os.ReadFile(path)
	if err != nil {
		return 0, err
	}
	return KindOf(data)
}

func bytesPointer(data []byte) *C.uchar {
	if len(data) == 0 {
		return nil
	}
	return (*C.uchar)(unsafe.Pointer(&data[0]))
}

// Kind returns KindRegression or KindClassification.
func (m *Model) Kind() Kind {
	if m.IsClassification() {
		return KindClassification
	}
	return KindRegression
}

// Propensity says how a causal model gets the propensity score.
type Propensity int

const (
	// PropensityNone: no propensity score.
	PropensityNone Propensity = C.BART_PROPENSITY_NONE
	// PropensityEstimated: a model of the treatment estimates it.
	PropensityEstimated Propensity = C.BART_PROPENSITY_ESTIMATED
	// PropensityGiven: WrapperOptions.PropensityScores, one per row.
	PropensityGiven Propensity = C.BART_PROPENSITY_GIVEN
)

// An OverlapRule flags the rows of a causal model with too little overlap between treated and untreated (R's overlap_rule).
type OverlapRule int

const (
	OverlapSD OverlapRule = iota
	OverlapChisq
)

// A CountFamily is the distribution of the counts of BartMachineCount (R's family).
type CountFamily int

const (
	// Poisson is R's "poisson".
	Poisson CountFamily = iota
	// NegativeBinomial, for counts that vary more: the variance is mean + mean^2 / kappa (R's "negative_binomial").
	NegativeBinomial
)

// WrapperOptions are the settings of the models built on the fits, besides the Options of their forests. Start from DefaultWrapperOptions,
// which asks the engine. Where a function takes a *WrapperOptions, nil means the defaults.
type WrapperOptions struct {
	// ConfLevel of the intervals computed at fitting time (R's conf_level)
	ConfLevel float64
	// AddedWeights: nil, or a prior weight per column the model adds (needs Options.CovPriorVec): causal "treatment" and, with a propensity
	// score, "propensity_score"; survival and competing risks "time"; recurrent "time", "num_previous", "time_since"; hurdle none.
	// Options.InteractionConstraints may name these columns too, or give their numbers, after the covariates, which are 0, 1, ...: a name that a covariate has too is the
	// covariate. Such a covariate, if of numbers, is called x_<name> in the trees, with a warning on the standard error (FitWarning); new data keep the name.
	AddedWeights []float64
	// Binary (causal): the response is 0/1 and the effects are differences of probabilities.
	Binary bool
	// Propensity (causal), with PropensityScores for PropensityGiven
	Propensity       Propensity
	PropensityScores []float64
	// OverlapRule and OverlapCut (causal): NaN is 1 for OverlapSD and 0.05 for OverlapChisq.
	OverlapRule OverlapRule
	OverlapCut  float64
	// ExcludeFlagged (causal) leaves the flagged rows out of the average effects.
	ExcludeFlagged bool
	// EventLevel (causal): for display, the level of a binary response coded 1; "" for none.
	EventLevel string
	// NumTimePoints (survival, competing risks, recurrent events): the times of the grid; 0: every distinct time.
	NumTimePoints int
	// LogTransform (hurdle): the positive part on the log scale.
	LogTransform bool
	// Family (counts): Poisson or NegativeBinomial
	Family CountFamily
	// Exposure (counts): a positive number per row, the time or the population that its count is of, which multiplies its mean; nil: 1 each
	Exposure []float64
	// PriorSD (counts): the prior standard deviation of the logarithm of the rate; NaN: from the counts and Options.K
	PriorSD float64
	// DispersionPrior (negative binomial counts): a and b, kappa / (1 + kappa) ~ Beta(a, b)
	DispersionPrior [2]float64
	// SparseCovariatesOnly (causal): the sparse prior for the covariates, in both models, but not for the treatment and the propensity score, which have the fixed share 1 / (number of covariates + 2) of the splits each.
	// For observational studies with a numeric response and many covariates of which few are expected to matter; it cannot be combined with Sparse false or AddedWeights.
	SparseCovariatesOnly bool
}

// DefaultWrapperOptions returns the defaults of the engine.
func DefaultWrapperOptions() *WrapperOptions {
	var c C.bart_wrapper_options
	C.bart_wrapper_options_default(&c, C.sizeof_bart_wrapper_options)
	w := &WrapperOptions{
		ConfLevel: float64(c.conf_level), Binary: c.binary != 0, Propensity: Propensity(c.propensity), OverlapCut: float64(c.overlap_cut),
		ExcludeFlagged: c.exclude_flagged != 0, NumTimePoints: int(c.num_time_points), LogTransform: c.log_transform != 0,
		PriorSD: float64(c.prior_sd), DispersionPrior: [2]float64{float64(c.dispersion_prior[0]), float64(c.dispersion_prior[1])},
		SparseCovariatesOnly: c.sparse_covariates_only != 0,
	}
	if c.negative_binomial != 0 {
		w.Family = NegativeBinomial
	}
	if c.overlap_chisq != 0 {
		w.OverlapRule = OverlapChisq
	}
	return w
}

func (s *session) wrapperOptions(w *WrapperOptions) (*C.bart_wrapper_options, error) {
	c := new(C.bart_wrapper_options)
	C.bart_wrapper_options_default(c, C.sizeof_bart_wrapper_options)
	c.conf_level = C.double(w.ConfLevel)
	if w.AddedWeights != nil {
		c.added_weights = s.numbers(w.AddedWeights)
		c.num_added_weights = C.int32_t(len(w.AddedWeights))
		if c.added_weights == nil { // an empty list is a list of the wrong length, not none
			c.added_weights = s.numbers([]float64{0})
		}
	}
	c.binary = flag(w.Binary)
	c.propensity = C.int32_t(w.Propensity)
	c.propensity_scores = s.numbers(w.PropensityScores)
	c.overlap_chisq = flag(w.OverlapRule == OverlapChisq)
	c.overlap_cut = C.double(w.OverlapCut)
	c.exclude_flagged = flag(w.ExcludeFlagged)
	if w.EventLevel != "" {
		level := C.CString(w.EventLevel)
		s.cleanups = append(s.cleanups, func() { C.free(unsafe.Pointer(level)) })
		c.event_level = level
	}
	var err error
	if c.num_time_points, err = int32Of("NumTimePoints", w.NumTimePoints); err != nil {
		return nil, err
	}
	c.log_transform = flag(w.LogTransform)
	c.negative_binomial = flag(w.Family == NegativeBinomial)
	c.exposure = s.numbers(w.Exposure)
	c.prior_sd = C.double(w.PriorSD)
	c.dispersion_prior = [2]C.double{C.double(w.DispersionPrior[0]), C.double(w.DispersionPrior[1])}
	c.sparse_covariates_only = flag(w.SparseCovariatesOnly)
	return c, nil
}

// A NamedArray is one result: numbers, column-major, with their dimensions (one for a vector, rows and columns for a matrix).
type NamedArray struct {
	Name   string
	Dims   []int
	Values []float64
}

// Matrix returns the array as a matrix; a vector is one column.
func (a NamedArray) Matrix() *Matrix[float64] {
	rows := len(a.Values)
	if len(a.Dims) > 0 {
		rows = a.Dims[0]
	}
	columns := 0
	if rows > 0 {
		columns = len(a.Values) / rows
	}
	return &Matrix[float64]{Rows: rows, Cols: columns, Data: slices.Clone(a.Values)}
}

// Results are named arrays, as R names them, copied from the engine once.
type Results []NamedArray

// Get returns the array of that name, or nil.
func (r Results) Get(name string) *NamedArray {
	for i := range r {
		if r[i].Name == name {
			return &r[i]
		}
	}
	return nil
}

// Values returns the numbers of the array of that name, or nil.
func (r Results) Values(name string) []float64 {
	if a := r.Get(name); a != nil {
		return a.Values
	}
	return nil
}

// Names returns the names, in the engine's order.
func (r Results) Names() []string {
	names := make([]string, len(r))
	for i, a := range r {
		names[i] = a.Name
	}
	return names
}

// takeResults copies and frees results of the engine.
func takeResults(r *C.bart_results) Results {
	defer C.bart_results_free(r)
	out := make(Results, C.bart_results_count(r))
	for i := range out {
		c := C.int32_t(i)
		a := &out[i]
		a.Name = C.GoString(C.bart_results_name(r, c))
		for d := range C.bart_results_num_dims(r, c) {
			a.Dims = append(a.Dims, int(C.bart_results_dim(r, c, d)))
		}
		if n := int(C.bart_results_length(r, c)); n > 0 {
			a.Values = slices.Clone(unsafe.Slice((*float64)(unsafe.Pointer(C.bart_results_values(r, c))), n))
		} else {
			a.Values = []float64{}
		}
	}
	return out
}

func (s *session) results(call func(out **C.bart_results) C.bart_status) (Results, error) {
	var r *C.bart_results
	if err := s.check(call(&r)); err != nil {
		return nil, err
	}
	return takeResults(r), nil
}

// histories are event times in C's form: subject i's are times[offsets[i]:offsets[i+1]].
func histories(eventTimes [][]float64, endTime []float64, rows int) (offsets []int32, times []float64, err error) {
	if len(eventTimes) != rows || len(endTime) != rows {
		return nil, nil, invalid("there are %d histories and %d end times for %d rows", len(eventTimes), len(endTime), rows)
	}
	offsets = []int32{0}
	times = []float64{}
	for _, h := range eventTimes {
		times = append(times, h...)
		if len(times) > math.MaxInt32 {
			return nil, nil, invalid("too many event times")
		}
		offsets = append(offsets, int32(len(times)))
	}
	return offsets, times, nil
}

func addedColumns(kind Kind, w *WrapperOptions) []string {
	switch kind {
	case KindCausal:
		if w.Propensity == PropensityNone {
			return []string{"treatment"}
		}
		return []string{"treatment", "propensity_score"}
	case KindSurvival, KindCompetingRisks:
		return []string{"time"}
	case KindRecurrent:
		return []string{"time", "num_previous", "time_since"}
	}
	return nil
}

func sameRows(name string, n int, x *Table) error {
	if x != nil && n != x.numRows {
		return invalid("%s has %d rows and the data have %d", name, n, x.numRows)
	}
	return nil
}

// wrapperInput are the arguments that all functions of the engine for the models built on the fits share.
type wrapperInput struct {
	table      *C.bart_table
	options    *C.bart_options
	wrapper    *C.bart_wrapper_options
	numThreads C.int32_t
}

func wrapperProblem(ctx context.Context, x *Table, kind Kind, opts *Options, w *WrapperOptions, f func(s *session, p *wrapperInput) error) error {
	if w == nil {
		w = DefaultWrapperOptions()
	}
	if err := opts.noIllustrations("the models built on the fits"); err != nil {
		return err
	}
	return run(ctx, func(s *session) error {
		p := new(wrapperInput)
		var err error
		if p.table, err = s.table(x); err != nil {
			return err
		}
		if p.options, err = s.optionsAdding(opts, x, false, addedColumns(kind, w)); err != nil {
			return err
		}
		if p.wrapper, err = s.wrapperOptions(w); err != nil {
			return err
		}
		if p.numThreads, err = int32Of("NumThreads", opts.NumThreads); err != nil {
			return err
		}
		return f(s, p)
	})
}

type wrapperCall func(s *session, p *wrapperInput, progress C.bart_progress, user unsafe.Pointer, out **C.bart_wrapper) C.bart_status

func fitWrapper(ctx context.Context, x *Table, kind Kind, opts *Options, w *WrapperOptions, call wrapperCall) (*WrapperModel, error) {
	if opts == nil {
		opts = DefaultOptions()
	}
	var m *WrapperModel
	err := wrapperProblem(ctx, x, kind, opts, w, func(s *session, p *wrapperInput) error {
		var model *C.bart_wrapper
		err := s.withProgress(opts.Progress, func(progress C.bart_progress, user unsafe.Pointer) C.bart_status {
			return call(s, p, progress, user, &model)
		})
		if err == nil {
			m, err = s.fittedWrapper(model, opts)
		}
		return err
	})
	return m, err
}

// fittedWrapper takes the model of a fit, with the settings that it keeps, and gives its warning.
func (s *session) fittedWrapper(model *C.bart_wrapper, opts *Options) (*WrapperModel, error) {
	m := newWrapperModel(model, opts.NumThreads)
	m.verbose = opts.Verbose
	return m, s.warn(m.fitWarning)
}

// The checks of the data of each kind, which its fits and its builds in the background share

func checkCausal(x *Table, treatment, y []float64, w *WrapperOptions) error {
	if err := sameRows("treatment", len(treatment), x); err != nil {
		return err
	}
	if err := sameRows("y", len(y), x); err != nil {
		return err
	}
	if w != nil && w.Propensity == PropensityGiven {
		return sameRows("PropensityScores", len(w.PropensityScores), x)
	}
	return nil
}

func checkEvents(x *Table, time []float64, event []int32, kind Kind) error {
	if kind == KindSurvival && slices.ContainsFunc(event, func(e int32) bool { return e != 0 && e != 1 }) {
		return invalid("the events of survival are 0 (censored) or 1; use BartMachineCompetingRisks for several causes")
	}
	if kind == KindCompetingRisks && !slices.ContainsFunc(event, func(c int32) bool { return c > 1 }) {
		return invalid("competing risks need at least two causes (1 and 2); use BartMachineSurvival for one")
	}
	if err := sameRows("time", len(time), x); err != nil {
		return err
	}
	return sameRows("the events", len(event), x)
}

func checkCount(x *Table, y []float64, w *WrapperOptions) error {
	if err := sameRows("y", len(y), x); err != nil {
		return err
	}
	if w != nil && w.Exposure != nil {
		return sameRows("Exposure", len(w.Exposure), x)
	}
	return nil
}

// BartMachineCausal estimates individual and average treatment effects (R's bart_machine_causal()): treatment is 0 or 1 per row, y the response (0 or 1
// with WrapperOptions.Binary). Options.Sparse is off here unless it is given. Like every fit of this package, it stops when ctx is done and calls Options.Progress.
func BartMachineCausal(ctx context.Context, x *Table, treatment, y []float64, opts *Options, w *WrapperOptions) (*WrapperModel, error) {
	if err := checkCausal(x, treatment, y, w); err != nil {
		return nil, err
	}
	return fitWrapper(ctx, x, KindCausal, opts, w, func(s *session, p *wrapperInput, progress C.bart_progress, user unsafe.Pointer, out **C.bart_wrapper) C.bart_status {
		return C.bart_fit_causal(p.table, s.numbers(treatment), s.numbers(y), p.options, p.wrapper, p.numThreads, progress, user, out)
	})
}

// BartMachineSurvival models survival (R's bart_machine_survival()): time is positive, event 1 for an event and 0 for censoring.
func BartMachineSurvival(ctx context.Context, x *Table, time []float64, event []int32, opts *Options, w *WrapperOptions) (*WrapperModel, error) {
	return fitEvents(ctx, x, time, event, KindSurvival, opts, w)
}

// BartMachineCompetingRisks models competing risks (R's bart_machine_competing_risks()): time is positive, cause 0 for censoring and 1, ..., C for the
// cause, each of which must occur (C at least 2).
func BartMachineCompetingRisks(ctx context.Context, x *Table, time []float64, cause []int32, opts *Options, w *WrapperOptions) (*WrapperModel, error) {
	return fitEvents(ctx, x, time, cause, KindCompetingRisks, opts, w)
}

func fitEvents(ctx context.Context, x *Table, time []float64, event []int32, kind Kind, opts *Options, w *WrapperOptions) (*WrapperModel, error) {
	if err := checkEvents(x, time, event, kind); err != nil {
		return nil, err
	}
	return fitWrapper(ctx, x, kind, opts, w, func(s *session, p *wrapperInput, progress C.bart_progress, user unsafe.Pointer, out **C.bart_wrapper) C.bart_status {
		return C.bart_fit_events(p.table, s.numbers(time), s.integers(event), p.options, p.wrapper, p.numThreads, progress, user, out)
	})
}

// BartMachineRecurrent models recurrent events (R's bart_machine_recurrent()): eventTimes[i] are the event times of subject i, increasing and not after
// endTime[i], the end of its follow-up.
func BartMachineRecurrent(ctx context.Context, x *Table, eventTimes [][]float64, endTime []float64, opts *Options, w *WrapperOptions) (*WrapperModel, error) {
	if x == nil {
		return nil, errNil
	}
	offsets, times, err := histories(eventTimes, endTime, x.numRows)
	if err != nil {
		return nil, err
	}
	return fitWrapper(ctx, x, KindRecurrent, opts, w, func(s *session, p *wrapperInput, progress C.bart_progress, user unsafe.Pointer, out **C.bart_wrapper) C.bart_status {
		return C.bart_fit_recurrent(p.table, s.integers(offsets), s.numbers(times), s.numbers(endTime), p.options, p.wrapper, p.numThreads, progress, user, out)
	})
}

// BartMachineHurdle builds a hurdle model (R's bart_machine_hurdle()) of y, which is not negative, with zeros and at least 5 positive values.
func BartMachineHurdle(ctx context.Context, x *Table, y []float64, opts *Options, w *WrapperOptions) (*WrapperModel, error) {
	if err := sameRows("y", len(y), x); err != nil {
		return nil, err
	}
	return fitWrapper(ctx, x, KindHurdle, opts, w, func(s *session, p *wrapperInput, progress C.bart_progress, user unsafe.Pointer, out **C.bart_wrapper) C.bart_status {
		return C.bart_fit_hurdle(p.table, s.numbers(y), p.options, p.wrapper, p.numThreads, progress, user, out)
	})
}

// BartMachineCount builds a Poisson or negative binomial regression of counts with log-linear BART (Murray 2021; R's bart_machine_count()): the logarithm of the rate is
// a sum of trees, and the mean of a row is its exposure times its rate. y: whole numbers, not negative and not all 0. Of WrapperOptions it takes Family, Exposure, PriorSD,
// DispersionPrior and ConfLevel; of Options not SampleK true, NumWarmStart, DispersedStarts and those of the error variance (Q, Nu, VarianceEstimate, SigSqEst), which a
// count model does not have. [WrapperModel.PredictCount] predicts.
func BartMachineCount(ctx context.Context, x *Table, y []float64, opts *Options, w *WrapperOptions) (*WrapperModel, error) {
	if err := checkCount(x, y, w); err != nil {
		return nil, err
	}
	return fitWrapper(ctx, x, KindCount, opts, w, func(s *session, p *wrapperInput, progress C.bart_progress, user unsafe.Pointer, out **C.bart_wrapper) C.bart_status {
		return C.bart_fit_count(p.table, s.numbers(y), p.options, p.wrapper, p.numThreads, progress, user, out)
	})
}

// A WrapperModel is a model built on the fits: causal effects, survival, competing risks, recurrent events, a hurdle model or counts. The methods of
// another kind return an *Error with Invalid set. Several goroutines can use it at once; Close or the garbage collector frees it.
type WrapperModel struct {
	mu         sync.RWMutex
	model      *C.bart_wrapper
	cleanup    runtime.Cleanup
	numThreads int
	verbose    bool
}

func newWrapperModel(model *C.bart_wrapper, numThreads int) *WrapperModel {
	m := &WrapperModel{model: model, numThreads: numThreads}
	m.cleanup = runtime.AddCleanup(m, func(model *C.bart_wrapper) { C.bart_wrapper_free(model) }, model)
	return m
}

// Close frees the model, after the calls that use it have returned. Later calls return ErrClosed. Closing twice is fine.
func (m *WrapperModel) Close() error {
	m.mu.Lock()
	defer m.mu.Unlock()
	if m.model != nil {
		m.cleanup.Stop()
		C.bart_wrapper_free(m.model)
		m.model = nil
	}
	return nil
}

func (m *WrapperModel) use(ctx context.Context, f func(s *session) error) error {
	m.mu.RLock()
	defer m.mu.RUnlock()
	if m.model == nil {
		return ErrClosed
	}
	return run(ctx, f)
}

func (m *WrapperModel) number(f func() C.int32_t) (n int) {
	m.mu.RLock()
	defer m.mu.RUnlock()
	if m.model != nil {
		n = int(f())
	}
	return n
}

// BartMachineSave writes the model as version 3 of the model file, which R's bart_machine_save() also writes and bart_machine_load() reads.
func (m *WrapperModel) BartMachineSave(path string) error {
	data, err := m.MarshalBinary()
	if err != nil {
		return err
	}
	return os.WriteFile(path, data, 0o644)
}

// MarshalBinary returns what BartMachineSave writes to a file.
func (m *WrapperModel) MarshalBinary() (data []byte, err error) {
	err = m.use(context.Background(), func(s *session) error {
		data, err = s.bytes(func(buffer *C.uchar, size *C.size_t) C.bart_status {
			return C.bart_wrapper_serialize(m.model, buffer, size)
		})
		return err
	})
	return data, err
}

// UnmarshalBinary replaces the model by the one in data, the bytes of a file.
func (m *WrapperModel) UnmarshalBinary(data []byte) error {
	var model *C.bart_wrapper
	err := run(context.Background(), func(s *session) error {
		return s.check(C.bart_wrapper_deserialize(bytesPointer(data), C.size_t(len(data)), &model))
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
	m.cleanup = runtime.AddCleanup(m, func(model *C.bart_wrapper) { C.bart_wrapper_free(model) }, model)
	return nil
}

// Kind returns the kind of the model, or 0 if it is closed.
func (m *WrapperModel) Kind() Kind {
	return Kind(m.number(func() C.int32_t { return C.bart_wrapper_kind(m.model) }))
}

// UseMissingData says whether the model was built with Options.UseMissingData.
func (m *WrapperModel) UseMissingData() bool {
	return m.number(func() C.int32_t { return C.bart_wrapper_use_missing_data(m.model) }) != 0
}

// NumSamples returns the number of posterior draws of each forest.
func (m *WrapperModel) NumSamples() int {
	return m.number(func() C.int32_t { return C.bart_wrapper_num_samples(m.model) })
}

// A Role is a forest of a WrapperModel: "outcome", "propensity"; "event_1", ...; "intensity"; "zero", "positive".
type Role struct {
	Name     string
	NumTrees int
}

// Roles returns the forests of the model.
func (m *WrapperModel) Roles() []Role {
	m.mu.RLock()
	defer m.mu.RUnlock()
	if m.model == nil {
		return nil
	}
	roles := make([]Role, C.bart_wrapper_num_roles(m.model))
	for r := range roles {
		c := C.int32_t(r)
		roles[r] = Role{Name: C.GoString(C.bart_wrapper_role(m.model, c)), NumTrees: int(C.bart_wrapper_num_trees(m.model, c))}
	}
	return roles
}

// TrainingColumns returns the columns of the covariates, which new data must have.
func (m *WrapperModel) TrainingColumns() []TrainingColumn {
	m.mu.RLock()
	defer m.mu.RUnlock()
	if m.model == nil {
		return nil
	}
	columns := make([]TrainingColumn, C.bart_wrapper_num_columns(m.model))
	for j := range columns {
		c := C.int32_t(j)
		columns[j].Name = C.GoString(C.bart_wrapper_column_name(m.model, c))
		for l := range C.bart_wrapper_column_num_levels(m.model, c) {
			columns[j].Levels = append(columns[j].Levels, C.GoString(C.bart_wrapper_column_level(m.model, c, l)))
		}
	}
	return columns
}

// FeatureNames returns the features of the covariates' model matrix.
func (m *WrapperModel) FeatureNames() []string {
	m.mu.RLock()
	defer m.mu.RUnlock()
	if m.model == nil {
		return nil
	}
	names := make([]string, C.bart_wrapper_num_features(m.model))
	for j := range names {
		names[j] = C.GoString(C.bart_wrapper_feature_name(m.model, C.int32_t(j)))
	}
	return names
}

// EventLevel returns, for display, the level of a binary response of a causal model coded 1, or "".
func (m *WrapperModel) EventLevel() string {
	m.mu.RLock()
	defer m.mu.RUnlock()
	if m.model == nil {
		return ""
	}
	if level := C.bart_wrapper_event_level(m.model); level != nil {
		return C.GoString(level)
	}
	return ""
}

// SetNumThreads sets the number of threads of predictions: at first those of the Options, or GOMAXPROCS for a loaded model. The results do not
// depend on it.
func (m *WrapperModel) SetNumThreads(n int) {
	m.mu.Lock()
	defer m.mu.Unlock()
	m.numThreads = n
}

// SetVerbose sets whether predictions warn on the standard error, as R does, of features of new data that the training data did not have, which are
// ignored (NewDataWarning): at first as Options.Verbose, false for a model from a file.
func (m *WrapperModel) SetVerbose(verbose bool) {
	m.mu.Lock()
	defer m.mu.Unlock()
	m.verbose = verbose
}

// FitWarning returns what a fit warns of on the standard error, always: a covariate of numbers with the name of a column that the model adds is called x_<name> in the trees;
// new data keep the name. "": there is none.
func (m *WrapperModel) FitWarning() (text string, err error) {
	err = m.use(context.Background(), func(s *session) error {
		text, err = s.text(m.fitWarning)
		return err
	})
	return text, err
}

func (m *WrapperModel) fitWarning(buffer *C.char, size *C.size_t) C.bart_status {
	return C.bart_wrapper_fit_warning(m.model, buffer, size)
}

func (m *WrapperModel) newDataWarning(table *C.bart_table) func(buffer *C.char, size *C.size_t) C.bart_status {
	return func(buffer *C.char, size *C.size_t) C.bart_status {
		return C.bart_wrapper_new_data_warning(m.model, table, buffer, size)
	}
}

// NewDataWarning returns R's warning about features of new data that the training data did not have (columns, or levels of a factor), which
// predictions ignore; "" if there are none.
func (m *WrapperModel) NewDataWarning(x *Table) (text string, err error) {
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
func (m *WrapperModel) newTable(s *session, x *Table) (*C.bart_table, error) {
	table, err := s.table(x)
	if err == nil && m.verbose {
		err = s.warn(m.newDataWarning(table))
	}
	return table, err
}

func (m *WrapperModel) results(ctx context.Context, f func(s *session, threads C.int32_t, out **C.bart_results) (C.bart_status, error)) (Results, error) {
	var r Results
	err := m.use(ctx, func(s *session) error {
		threads, err := int32Of("the number of threads", m.numThreads)
		if err != nil {
			return err
		}
		var status C.bart_status
		var out *C.bart_results
		if status, err = f(s, threads, &out); err != nil {
			return err
		}
		if err := s.check(status); err != nil {
			return err
		}
		r = takeResults(out)
		// record_time, the position in the grid of times of a person-time record: C counts it from 1, Go from 0
		if a := r.Get("record_time"); a != nil {
			for i := range a.Values {
				a.Values[i]--
			}
		}
		return nil
	})
	return r, err
}

// SummaryValues returns what R's print() and $estimates show, which the file holds besides the forests: for causal effects "estimates" (3 x 4: ATE,
// ATT, ATC by mean, sd, lower, upper), "ate_draws", ...; for the others the grid "times" and counts. bart.h lists the names.
func (m *WrapperModel) SummaryValues() (Results, error) {
	return m.results(context.Background(), func(s *session, _ C.int32_t, out **C.bart_results) (C.bart_status, error) {
		return C.bart_wrapper_summary(m.model, out), nil
	})
}

// Summary returns R's print() of the model (and summary() of a causal one), line for line. SummaryValues gives the numbers.
func (m *WrapperModel) Summary() (text string, err error) {
	err = m.use(context.Background(), func(s *session) error {
		text, err = s.text(func(buffer *C.char, size *C.size_t) C.bart_status {
			return C.bart_wrapper_summary_text(m.model, buffer, size)
		})
		return err
	})
	return text, err
}

// text returns the text that write puts into a buffer, after giving its size with the null at its end.
func (s *session) text(write func(buffer *C.char, size *C.size_t) C.bart_status) (string, error) {
	out, err := s.bytes(func(buffer *C.uchar, size *C.size_t) C.bart_status {
		return write((*C.char)(unsafe.Pointer(buffer)), size)
	})
	return strings.TrimRight(string(out), "\x00"), err
}

// FitResults returns what only fitting gives, at the training rows; it is empty after loading. Survival, competing risks and recurrent events:
// the person-time records record_subject (from 0), record_time (the position in the grid times of SummaryValues, from 0), record_y and, for
// recurrent events, record_num_previous, record_time_since.
func (m *WrapperModel) FitResults() (Results, error) {
	return m.results(context.Background(), func(s *session, _ C.int32_t, out **C.bart_results) (C.bart_status, error) {
		return C.bart_wrapper_fit_results(m.model, out), nil
	})
}

// PredictCausal returns the effects at the rows of x: cate_draws, cate_mean, cate_sd, cate_lower, cate_upper, mu_0, mu_1, sd_0, sd_1.
// newPropensity: the rows' if the model was given scores, else nil.
func (m *WrapperModel) PredictCausal(ctx context.Context, x *Table, newPropensity []float64, confLevel float64) (Results, error) {
	if newPropensity != nil {
		if err := sameRows("the propensity scores", len(newPropensity), x); err != nil {
			return nil, err
		}
	}
	return m.results(ctx, func(s *session, threads C.int32_t, out **C.bart_results) (C.bart_status, error) {
		table, err := m.newTable(s, x)
		if err != nil {
			return 0, err
		}
		return C.bart_wrapper_causal_effects(m.model, table, s.numbers(newPropensity), C.double(confLevel), threads, out), nil
	})
}

// PredictSurvival returns, for survival and competing risks, the curves at the rows of x on the grid of times, the restricted mean survival time up
// to rmstHorizon (NaN: the last time of the grid), median survival times (+Inf where the curve never reaches 1/2) and their summaries as R's
// predict().
func (m *WrapperModel) PredictSurvival(ctx context.Context, x *Table, rmstHorizon, confLevel float64) (Results, error) {
	return m.results(ctx, func(s *session, threads C.int32_t, out **C.bart_results) (C.bart_status, error) {
		table, err := m.newTable(s, x)
		if err != nil {
			return 0, err
		}
		return C.bart_wrapper_event_curves(m.model, table, C.double(rmstHorizon), C.double(confLevel), threads, out), nil
	})
}

// BartMachineHazardRatio returns, for survival and competing risks, the ratio of the average hazards of event (from 1) over newData1 and over newData0 at each
// time of the grid and of their sums (last): mean, median, lower, upper.
func (m *WrapperModel) BartMachineHazardRatio(ctx context.Context, newData1, newData0 *Table, event int, confLevel float64) (Results, error) {
	e, err := int32Of("event", event)
	if err != nil {
		return nil, err
	}
	return m.results(ctx, func(s *session, threads C.int32_t, out **C.bart_results) (C.bart_status, error) {
		t1, err := m.newTable(s, newData1)
		if err != nil {
			return 0, err
		}
		t0, err := m.newTable(s, newData0)
		if err != nil {
			return 0, err
		}
		return C.bart_wrapper_hazard_ratio(m.model, t1, t0, e, C.double(confLevel), threads, out), nil
	})
}

// PredictRecurrent returns, for recurrent events, the person-time records of new subjects with their histories (as for BartMachineRecurrent; record_subject
// and record_time, the position in the grid of times, from 0), the intensity and its cumulative sum per record, and the expected number of
// events per subject.
func (m *WrapperModel) PredictRecurrent(ctx context.Context, x *Table, eventTimes [][]float64, endTime []float64, confLevel float64) (Results, error) {
	if x == nil {
		return nil, errNil
	}
	offsets, times, err := histories(eventTimes, endTime, x.numRows)
	if err != nil {
		return nil, err
	}
	return m.results(ctx, func(s *session, threads C.int32_t, out **C.bart_results) (C.bart_status, error) {
		table, err := m.newTable(s, x)
		if err != nil {
			return 0, err
		}
		return C.bart_wrapper_recurrent(m.model, table, s.integers(offsets), s.numbers(times), s.numbers(endTime), C.double(confLevel), threads, out), nil
	})
}

// PredictHurdle returns the hurdle model's mean, sd, lower, upper of E(y | x), the predictive interval pi_lower, pi_upper, prob_zero, positive_mean and,
// with keepDraws, mean_draws and predictive_draws. seed of the predictive draws: nil for the model's (a fresh one if it has none).
func (m *WrapperModel) PredictHurdle(ctx context.Context, x *Table, confLevel float64, seed *int32, keepDraws bool) (Results, error) {
	return m.results(ctx, func(s *session, threads C.int32_t, out **C.bart_results) (C.bart_status, error) {
		table, err := m.newTable(s, x)
		if err != nil {
			return 0, err
		}
		var cSeed *C.int32_t
		if seed != nil {
			cSeed = s.integers([]int32{*seed})
		}
		return C.bart_wrapper_hurdle(m.model, table, C.double(confLevel), cSeed, flag(keepDraws), threads, out), nil
	})
}

// PredictCount returns, for a model of counts, the mean, sd, lower, upper of the expected count, the prediction interval pi_lower, pi_upper of a new count (whole numbers,
// from its exact predictive distribution, so it covers at least confLevel), prob_zero, the probability that it is 0, and, with keepDraws, mean_draws. exposure: a positive
// number per row, one for all, or nil for 1 each, so that the expected count is the rate. R's default of confLevel is that of the model (SummaryValues, "conf_level").
func (m *WrapperModel) PredictCount(ctx context.Context, x *Table, exposure []float64, confLevel float64, keepDraws bool) (Results, error) {
	return m.results(ctx, func(s *session, threads C.int32_t, out **C.bart_results) (C.bart_status, error) {
		table, err := m.newTable(s, x)
		if err != nil {
			return 0, err
		}
		each := exposure
		if len(exposure) == 1 {
			each = slices.Repeat(exposure, x.NumRows())
		} else if exposure != nil {
			if err := sameRows("exposure", len(exposure), x); err != nil {
				return 0, err
			}
		}
		return C.bart_wrapper_count(m.model, table, s.numbers(each), C.double(confLevel), flag(keepDraws), threads, out), nil
	})
}

// AnyModel is what BartMachineLoad returns: a *Model (regression, classification), *MulticlassModel, *ExtendedModel, *BCFModel or *WrapperModel (the other kinds).
type AnyModel interface {
	Kind() Kind
	BartMachineSave(path string) error
	MarshalBinary() ([]byte, error)
	Close() error
}

// BartMachineLoad reads a model file of any kind, as KindOf tells it, into the type of its kind (see AnyModel).
func BartMachineLoad(path string) (AnyModel, error) {
	data, err := os.ReadFile(path)
	if err != nil {
		return nil, err
	}
	return UnmarshalAny(data)
}

// UnmarshalAny is BartMachineLoad for the bytes of a file.
func UnmarshalAny(data []byte) (AnyModel, error) {
	kind, err := KindOf(data)
	if err != nil {
		return nil, err
	}
	if kind == KindMulticlassSequential || kind == KindMulticlassProbitIndependent || kind == KindMulticlassProbit || kind == KindMulticlassLogit {
		m := new(MulticlassModel)
		if err := m.UnmarshalBinary(data); err != nil {
			return nil, err
		}
		return m, nil
	}
	if kind == KindLinearPart || kind == KindRandomIntercepts || kind == KindOrdinal || kind == KindHeteroskedastic || kind == KindCensored || kind == KindLogResponse ||
		kind == KindQuantile || kind == KindNonparametricErrors {
		m := new(ExtendedModel)
		if err := m.UnmarshalBinary(data); err != nil {
			return nil, err
		}
		return m, nil
	}
	if kind == KindBCF {
		m := new(BCFModel)
		if err := m.UnmarshalBinary(data); err != nil {
			return nil, err
		}
		return m, nil
	}
	if kind == KindRegression || kind == KindClassification {
		m := new(Model)
		if err := m.UnmarshalBinary(data); err != nil {
			return nil, err
		}
		return m, nil
	}
	m := new(WrapperModel)
	if err := m.UnmarshalBinary(data); err != nil {
		return nil, err
	}
	return m, nil
}
