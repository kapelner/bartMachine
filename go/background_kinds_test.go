package bartmachine

// The functions with NoWait of the models that have several forests or fits, and of cross-validations (background_test.go has the others), as R's
// test-background-models.R and test-background-cv.R

import (
	"bytes"
	"context"
	"math"
	"reflect"
	"runtime"
	"slices"
	"strings"
	"testing"
	"time"
)

// longKinds is far more draws than any test waits for.
const longKinds = 400_000

// kindsData are irregular numbers, the same everywhere.
type kindsData struct {
	x                                      *Table
	a, b, noise, y, treatment, times, zero []float64
	counts, varying                        []float64
	events, causes                         []int32
	histories                              [][]float64
	classes, two                           []string
}

func newKindsData() *kindsData {
	const n = 120
	part := func(by float64) []float64 {
		out := make([]float64, n)
		for i := range out {
			out[i] = math.Mod(float64(i+1)*by, 1)
		}
		return out
	}
	d := &kindsData{a: part(0.6180339887), b: part(0.7548776662), noise: part(0.5698402910)}
	d.x = NewTable().Numbers("a", d.a).Numbers("b", d.b)
	treated, times, events := part(0.4142135623), part(0.8191725134), part(0.3247179572)
	for i := range n {
		y := 5*d.a[i] + d.noise[i]
		d.y = append(d.y, y)
		d.treatment = append(d.treatment, float64(flag(treated[i] < 0.3+0.4*d.b[i])))
		time := 1 + math.Floor(4*times[i])
		d.times = append(d.times, time)
		d.events, d.causes = append(d.events, int32(2*events[i])), append(d.causes, int32(3*events[i]))
		history, zero, two := []float64{}, y+0.1, "low"
		if time > 2 {
			history = []float64{1, 2}
		}
		if d.b[i] < 0.3 {
			zero = 0
		}
		if d.a[i] > 0.5 {
			two = "high"
		}
		d.histories, d.zero, d.two = append(d.histories, history), append(d.zero, zero), append(d.two, two)
		d.counts = append(d.counts, math.Round(4*d.a[i]*d.noise[i]+d.b[i]))
		d.classes = append(d.classes, []string{"a", "b", "c"}[int(2*d.a[i]+d.noise[i])])
		width := 0.3 // the noise of half of the rows is 30 times that of the others
		if d.b[i] > 0.5 {
			width = 9
		}
		d.varying = append(d.varying, 5*d.a[i]+width*(d.noise[i]-0.5))
	}
	return d
}

func kindsOptions(samples, chains int) *Options {
	o := DefaultOptions()
	o.NumTrees, o.NumBurnIn, o.NumSamples, o.NumChains, o.Seed, o.NumThreads = 8, 20, samples, chains, Seed(3), 2
	return o
}

// kindModel is what the models of these kinds have in common.
type kindModel interface {
	marshaler
	NumSamples() int
	FitResults() (Results, error)
}

// anyBuild is a BartMachineBuild of any of these kinds.
type anyBuild struct {
	progress func(convergence bool) (*BuildProgress, error)
	stop     func() error
	wait     func() (kindModel, error)
	text     func() string
}

func anyBuildOf[M kindModel](b *BartMachineBuild[M], err error) (*anyBuild, error) {
	if err != nil {
		return nil, err
	}
	return &anyBuild{progress: b.BartMachineProgressWith, stop: b.BartMachineStop, text: b.String,
		wait: func() (kindModel, error) { return b.BartMachineWait(context.Background()) }}, nil
}

type backgroundKind struct {
	name  string
	start func(o *Options) (*anyBuild, error)
	fit   func(o *Options) (kindModel, error)
}

func backgroundKinds(d *kindsData) (kinds, causal []backgroundKind) {
	ctx := context.Background()
	add := func(name string, start func(o *Options) (*anyBuild, error), fit func(o *Options) (kindModel, error)) {
		kinds = append(kinds, backgroundKind{name, start, fit})
	}
	for name, method := range map[string]MulticlassMethod{"sequential": Sequential, "probit_independent": ProbitIndependent, "probit": Probit, "logit": Logit} {
		m := DefaultMulticlassOptions()
		m.MulticlassMethod = method
		add(name, func(o *Options) (*anyBuild, error) {
			return anyBuildOf(BartMachineMulticlassNoWait(d.x, d.classes, o, m))
		},
			func(o *Options) (kindModel, error) { return BartMachineMulticlass(ctx, d.x, d.classes, o, m) })
	}
	add("survival", func(o *Options) (*anyBuild, error) {
		return anyBuildOf(BartMachineSurvivalNoWait(d.x, d.times, d.events, o, nil))
	},
		func(o *Options) (kindModel, error) { return BartMachineSurvival(ctx, d.x, d.times, d.events, o, nil) })
	add("competing_risks", func(o *Options) (*anyBuild, error) {
		return anyBuildOf(BartMachineCompetingRisksNoWait(d.x, d.times, d.causes, o, nil))
	}, func(o *Options) (kindModel, error) {
		return BartMachineCompetingRisks(ctx, d.x, d.times, d.causes, o, nil)
	})
	add("recurrent", func(o *Options) (*anyBuild, error) {
		return anyBuildOf(BartMachineRecurrentNoWait(d.x, d.histories, d.times, o, nil))
	},
		func(o *Options) (kindModel, error) {
			return BartMachineRecurrent(ctx, d.x, d.histories, d.times, o, nil)
		})
	add("hurdle", func(o *Options) (*anyBuild, error) { return anyBuildOf(BartMachineHurdleNoWait(d.x, d.zero, o, nil)) },
		func(o *Options) (kindModel, error) { return BartMachineHurdle(ctx, d.x, d.zero, o, nil) })
	negative := DefaultWrapperOptions()
	negative.Family = NegativeBinomial
	add("count", func(o *Options) (*anyBuild, error) {
		return anyBuildOf(BartMachineCountNoWait(d.x, d.counts, o, negative))
	},
		func(o *Options) (kindModel, error) { return BartMachineCount(ctx, d.x, d.counts, o, negative) })
	without := DefaultWrapperOptions()
	without.Propensity = PropensityNone
	add("causal_without_scores", func(o *Options) (*anyBuild, error) {
		return anyBuildOf(BartMachineCausalNoWait(d.x, d.treatment, d.y, o, without))
	},
		func(o *Options) (kindModel, error) { return BartMachineCausal(ctx, d.x, d.treatment, d.y, o, without) })
	few := bcfWith(nil)
	return kinds, []backgroundKind{
		{"causal", func(o *Options) (*anyBuild, error) {
			return anyBuildOf(BartMachineCausalNoWait(d.x, d.treatment, d.y, o, nil))
		},
			func(o *Options) (kindModel, error) { return BartMachineCausal(ctx, d.x, d.treatment, d.y, o, nil) }},
		{"bcf", func(o *Options) (*anyBuild, error) {
			return anyBuildOf(BartMachineBcfNoWait(d.x, d.treatment, d.y, o, few))
		},
			func(o *Options) (kindModel, error) { return BartMachineBcf(ctx, d.x, d.treatment, d.y, o, few) }},
	}
}

func bcfWith(propensity []float64) *BCFOptions {
	b := DefaultBCFOptions()
	b.NumEffectTrees, b.Propensity = 5, propensity
	return b
}

func kindNamed(kinds []backgroundKind, name string) backgroundKind {
	return kinds[slices.IndexFunc(kinds, func(k backgroundKind) bool { return k.name == name })]
}

func sameResults(t *testing.T, name string, a, b Results) {
	t.Helper()
	if !slices.Equal(a.Names(), b.Names()) {
		t.Fatalf("%s: %v and %v", name, a.Names(), b.Names())
	}
	for i := range a {
		same := func(u, v float64) bool { return math.Float64bits(u) == math.Float64bits(v) } // NaN too
		if !slices.Equal(a[i].Dims, b[i].Dims) || !slices.EqualFunc(a[i].Values, b[i].Values, same) {
			t.Errorf("%s: other %s", name, a[i].Name)
		}
	}
}

func sameKind(t *testing.T, name string, a, b kindModel) {
	t.Helper()
	sameModel(t, name, a, b)
	sameResults(t, name, must(a.FitResults())(t), must(b.FitResults())(t))
}

func untilProgress(t *testing.T, progress func(convergence bool) (*BuildProgress, error), reached func(p *BuildProgress) bool) {
	t.Helper()
	for start := time.Now(); time.Since(start) < 2*time.Minute; time.Sleep(10 * time.Millisecond) {
		if reached(must(progress(false))(t)) {
			return
		}
	}
	t.Fatal("not reached in two minutes")
}

func fiveSamples(p *BuildProgress) bool { return p.NumSamplesCompleted >= 5 }

func stopAfterSamples(t *testing.T, b *anyBuild) kindModel {
	t.Helper()
	untilProgress(t, b.progress, fiveSamples)
	if err := b.stop(); err != nil {
		t.Fatal(err)
	}
	return must(b.wait())(t)
}

func failsWith(t *testing.T, name string, err error, what string) {
	t.Helper()
	if e, ok := err.(*Error); !ok || e.Invalid || !strings.Contains(e.Message, what) {
		t.Errorf("%s: %v", name, err)
	}
}

func TestBackgroundKindsSameModel(t *testing.T) {
	kinds, causal := backgroundKinds(newKindsData())
	for _, kind := range append(kinds, causal...) {
		for _, chains := range []int{1, 2} {
			b := must(kind.start(kindsOptions(31, chains)))(t)
			m := must(b.wait())(t)
			sameKind(t, kind.name, m, must(kind.fit(kindsOptions(31, chains)))(t))
			if again := must(b.wait())(t); again != m {
				t.Errorf("%s: another model the second time", kind.name)
			}
			p := must(b.progress(true))(t)
			if p.Progress != 1 || p.NumSamplesCompleted != 31 || !p.Done || p.Stopped || p.Failed || p.Convergence != nil || !math.IsNaN(p.SamplingError) || !math.IsNaN(p.CrossValidated) {
				t.Errorf("%s: progress %+v", kind.name, p)
			}
		}
	}
}

func TestBackgroundKindsStopped(t *testing.T) {
	kinds, _ := backgroundKinds(newKindsData())
	for _, kind := range kinds {
		for _, chains := range []int{1, 2} {
			b := must(kind.start(kindsOptions(longKinds, chains)))(t)
			m := stopAfterSamples(t, b)
			if m.NumSamples() < 2 || m.NumSamples() >= longKinds {
				t.Errorf("%s: %d samples", kind.name, m.NumSamples())
			}
			// a chain that had not begun is left out where the forests are updated in turn; the file has no number of chains to ask for, so both are tried
			var shorter kindModel
			for c := 1; c <= chains; c++ {
				shorter = must(kind.fit(kindsOptions(m.NumSamples(), c)))(t)
				if bytes.Equal(must(shorter.MarshalBinary())(t), must(m.MarshalBinary())(t)) {
					break
				}
			}
			sameKind(t, kind.name, m, shorter)
			if !must(b.progress(false))(t).Stopped {
				t.Errorf("%s: not stopped", kind.name)
			}
		}
	}
}

func TestBackgroundCausalStopped(t *testing.T) {
	ctx := context.Background()
	d := newKindsData()
	_, causal := backgroundKinds(d)
	// the propensity model of a Bayesian causal forest is short, that of the other model as long as its outcome model
	m := stopAfterSamples(t, must(kindNamed(causal, "causal").start(kindsOptions(20_000, 1)))(t))
	fitted := must(m.FitResults())(t)
	w := DefaultWrapperOptions()
	w.Propensity, w.PropensityScores = PropensityGiven, fitted.Values("propensity")
	sameResults(t, "causal", fitted, must(must(BartMachineCausal(ctx, d.x, d.treatment, d.y, kindsOptions(m.NumSamples(), 1), w))(t).FitResults())(t))
	m = stopAfterSamples(t, must(kindNamed(causal, "bcf").start(kindsOptions(longKinds, 1)))(t))
	fitted = must(m.FitResults())(t)
	given := bcfWith(fitted.Values("propensity"))
	sameResults(t, "bcf", fitted, must(must(BartMachineBcf(ctx, d.x, d.treatment, d.y, kindsOptions(m.NumSamples(), 1), given))(t).FitResults())(t))
}

func TestBackgroundKindsStoppedTooEarly(t *testing.T) {
	kinds, causal := backgroundKinds(newKindsData())
	long := func(samples, chains int) *Options {
		o := kindsOptions(samples, chains)
		o.NumBurnIn = longKinds
		return o
	}
	stop := func(name string, b *anyBuild, what string) {
		t.Helper()
		if err := b.stop(); err != nil {
			t.Fatal(err)
		}
		_, err := b.wait()
		failsWith(t, name, err, what)
		if must(b.progress(false))(t).Failed {
			t.Errorf("%s: failed", name)
		}
	}
	for _, kind := range kinds {
		stop(kind.name, must(kind.start(long(10, 2)))(t), "burn-in")
	}
	stop("causal", must(kindNamed(causal, "causal").start(long(longKinds, 1)))(t), "propensity scores")
	// the scores of a Bayesian causal forest are there soon: it can be in its burn-in already
	stop("bcf", must(kindNamed(causal, "bcf").start(long(longKinds, 1)))(t), "The build was stopped")
	b := must(kindNamed(causal, "bcf").start(long(10, 1)))(t) // the scores are there, but the outcome model is in its burn-in
	untilProgress(t, b.progress, func(p *BuildProgress) bool { return p.Iterations[1] > 0 })
	stop("bcf", b, "burn-in")
}

func TestBackgroundKindsProgress(t *testing.T) {
	kinds, causal := backgroundKinds(newKindsData())
	b := must(kindNamed(kinds, "competing_risks").start(kindsOptions(longKinds, 2)))(t)
	untilProgress(t, b.progress, func(p *BuildProgress) bool { return p.NumSamplesCompleted > 0 })
	p := must(b.progress(true))(t)
	if !slices.Equal(p.Models, []string{"event_1", "event_2"}) || len(p.Iterations) != 4 || len(p.NumIterationsByModel) != 2 ||
		p.NumIterations != p.NumIterationsByModel[0]+p.NumIterationsByModel[1] || p.Progress <= 0 || p.Progress >= 1 || !(p.TimeRemainingEstimate > 0) {
		t.Errorf("progress %+v", p)
	}
	if text := b.text(); !strings.Contains(text, "% of the work") || !strings.Contains(text, "background") {
		t.Error(text)
	}
	b = must(kindNamed(causal, "causal").start(kindsOptions(longKinds, 1)))(t)
	untilProgress(t, b.progress, func(p *BuildProgress) bool { return p.Iterations[0] > 100 })
	p = must(b.progress(true))(t)
	if !slices.Equal(p.Models, []string{"propensity", "outcome"}) || p.NumSamplesCompleted != 0 || p.Progress <= 0 || p.Progress >= 0.5 {
		t.Errorf("progress %+v", p)
	}
	for name, models := range map[string][]string{"sequential": {"a vs later", "b vs later"}, "hurdle": {"zero", "positive"}, "probit": nil} {
		b := must(kindNamed(kinds, name).start(kindsOptions(10, 2)))(t)
		p := must(b.progress(false))(t)
		if !slices.Equal(p.Models, models) {
			t.Errorf("%s: %v", name, p.Models)
		}
		if models == nil && (len(p.Iterations) != 2 || p.NumIterations != 25 || !slices.Equal(p.NumIterationsByModel, []int{25})) {
			t.Errorf("%s: progress %+v", name, p)
		}
	}
}

func TestBackgroundKindsForgottenAndMistakes(t *testing.T) {
	d := newKindsData()
	kinds, causal := backgroundKinds(d)
	start := time.Now()
	invalidly := func(name string, err error, what string) {
		t.Helper()
		if e, ok := err.(*Error); !ok || !e.Invalid || !strings.Contains(e.Message, what) {
			t.Errorf("%s: %v", name, err)
		}
	}
	for _, kind := range append(kinds, causal...) {
		must(kind.start(kindsOptions(longKinds, 2)))(t) // nothing refers to it
		none := kindsOptions(10, 1)
		none.NumTrees = 0
		_, err := kind.start(none)
		invalidly(kind.name, err, "")
		called := kindsOptions(10, 1)
		called.Progress = func(float64) error { return nil }
		_, err = kind.start(called)
		invalidly(kind.name, err, "Progress")
	}
	runtime.GC()
	if time.Since(start) > time.Minute {
		t.Error("the builds that nothing refers to are waited for")
	}
	few := make([]float64, len(d.y))
	few[0], few[1] = 1, 2
	_, err := BartMachineHurdleNoWait(d.x, few, kindsOptions(10, 1), nil) // which the engine finds
	invalidly("hurdle", err, "at least 5 positive")
	_, err = BartMachineSurvivalNoWait(d.x, d.times, d.causes, kindsOptions(10, 1), nil)
	invalidly("survival", err, "BartMachineCompetingRisks")
}

func TestBackgroundClosingEndsTheWaiting(t *testing.T) {
	d := newKindsData()
	b := must(BartMachineCountNoWait(d.x, d.counts, kindsOptions(longKinds, 1), nil))(t)
	untilProgress(t, b.BartMachineProgressWith, fiveSamples)
	waited := make(chan error, 1)
	go func() {
		_, err := b.BartMachineWait(context.Background())
		waited <- err
	}()
	time.Sleep(100 * time.Millisecond) // for the goroutine to wait; if it does not yet, the build is closed for it
	start := time.Now()
	b.Close()
	if err := <-waited; (err != nil && err != ErrBuildClosed) || time.Since(start) > 20*time.Second {
		t.Error("after", time.Since(start), err)
	}
}

func TestBackgroundClasses(t *testing.T) {
	ctx := context.Background()
	d := newKindsData()
	for _, labels := range [][]string{d.two, d.classes} {
		m := must(must(BartMachineClassesNoWait(d.x, labels, kindsOptions(20, 1)))(t).BartMachineWait(ctx))(t)
		waited := must(BartMachineClasses(ctx, d.x, labels, kindsOptions(20, 1)))(t)
		if reflect.TypeOf(m) != reflect.TypeOf(waited) {
			t.Errorf("%T, not %T", m, waited)
		}
		sameModel(t, "classes", m, waited)
	}
}

// ---- The convergence of the builds that show their draws

func TestBackgroundConvergence(t *testing.T) {
	ctx := context.Background()
	d := newKindsData()
	b := must(BartMachineNoWait(d.x, Values(d.y), kindsOptions(60, 2)))(t)
	m := must(b.BartMachineWait(ctx))(t)
	p := must(b.BartMachineProgress())(t)
	c := p.Convergence
	if c == nil || !slices.Equal(c.Diagnostics.Quantity, []string{"f(x)", "sigma^2"}) || c.NumRows != 50 || c.NumChains != 2 || c.NumDrawsPerChain != 30 || c.Every != 1 || c.Reason != "" ||
		len(c.Diagnostics.Rhat) != 2 || len(c.Diagnostics.EssBulk) != 2 || len(c.Diagnostics.EssTail) != 2 || !(p.SamplingError > 0) {
		t.Fatalf("convergence %+v, sampling error %v", c, p.SamplingError)
	}
	if rhat := must(m.SummaryValues(0.5))(t).Values.Values("rhat")[0]; c.Diagnostics.Rhat[0] != rhat {
		t.Errorf("R-hat %v, not %v", c.Diagnostics.Rhat[0], rhat)
	}
	text := b.String()
	for _, part := range []string{"Split R-hat (ESS): f(x) ", "; 2 chains of 30 draws.", "Sampling error of the mean prediction: 0.", " of the variance of y (2 chains)."} {
		if !strings.Contains(text, part) {
			t.Errorf("no %q in %s", part, text)
		}
	}
	if p := must(b.BartMachineProgressWith(false))(t); p.Convergence != nil || !math.IsNaN(p.SamplingError) {
		t.Errorf("progress %+v", p)
	}
	o := kindsOptions(60, 2)
	o.NumBurnIn = longKinds
	b = must(BartMachineNoWait(d.x, Values(d.y), o))(t)
	if p := must(b.BartMachineProgress())(t); p.Convergence == nil || p.Convergence.Reason != "too few draws after the burn-in" || !math.IsNaN(p.SamplingError) {
		t.Errorf("progress %+v", p)
	}
	if text := b.String(); !strings.Contains(text, "Split R-hat: not known (too few draws after the burn-in).") {
		t.Error(text)
	}
	levels := must(BartMachineOrdinalNoWait(d.x, d.classes, []string{"a", "b", "c"}, kindsOptions(60, 2), nil))(t)
	must(levels.BartMachineWait(ctx))(t)
	if p := must(levels.BartMachineProgress())(t); p.Convergence == nil || !slices.Equal(p.Convergence.Diagnostics.Quantity, []string{"f(x)"}) || !math.IsNaN(p.SamplingError) ||
		strings.Contains(levels.String(), "Sampling error") {
		t.Errorf("progress %+v", p)
	}
}

// ---- Cross-validations

func backgroundCV(change func(cv *CVOptions)) *CVOptions {
	cv := DefaultCVOptions()
	cv.NumTreesCVs, cv.KCVs, cv.Folds = []int{4, 8}, []float64{1, 2}, Folds{KFolds: 2}
	if change != nil {
		change(cv)
	}
	return cv
}

// sameCV compares a build with the fit that waits; parts are the model and the rest of what they give.
func sameCV[M any](t *testing.T, name string, b *BartMachineBuild[M], waited M, parts func(M) (marshaler, CVResults)) M {
	t.Helper()
	fit := must(b.BartMachineWait(context.Background()))(t)
	m, results := parts(fit)
	n, others := parts(waited)
	if reflect.TypeOf(m) != reflect.TypeOf(n) {
		t.Fatalf("%s: %T, not %T", name, m, n)
	}
	sameModel(t, name, m, n)
	sameResults(t, name, results.CVStats, others.CVStats)
	sameResults(t, name, results.CVTrials, others.CVTrials)
	if len(results.Folds) == 0 || !slices.Equal(results.Folds, others.Folds) {
		t.Errorf("%s: other folds", name)
	}
	if p := must(b.BartMachineProgress())(t); p.Progress != 1 || p.CrossValidated != 1 || p.NumSamplesCompleted != 30 || p.Convergence != nil {
		t.Errorf("%s: progress %+v", name, p)
	}
	return fit
}

func partsOfCV(fit *CVFit) (marshaler, CVResults) {
	if fit.Extended != nil {
		return fit.Extended, fit.CVResults
	}
	return fit.Model, fit.CVResults
}

func TestBackgroundCVSameModel(t *testing.T) {
	ctx := context.Background()
	d := newKindsData()
	o := kindsOptions(30, 1)
	either := func(cv *CVOptions) { cv.HeteroskedasticCVs, cv.NumVarianceTrees = []bool{false, true}, 5 }
	for _, c := range []struct {
		name   string
		y      Response
		change func(cv *CVOptions)
	}{
		{"grid", Values(d.y), nil},
		{"more settings", Values(d.y), func(cv *CVOptions) {
			cv.ShareModels, cv.NumCutsCVs, cv.SparseCVs = false, []int{0, 5}, []bool{true, false}
		}},
		{"random", Values(d.y), func(cv *CVOptions) { cv.Search, cv.SearchBudget, cv.AlphaCVs = RandomSearch, 3, []float64{0.5, 0.95} }},
		{"halving", Values(d.y), func(cv *CVOptions) { cv.Search, cv.SearchBudget = HalvingSearch, 3 }},
		{"bayesopt", Values(d.y), func(cv *CVOptions) { cv.Search, cv.SearchBudget = BayesoptSearch, 4 }},
		{"short folds", Values(d.y), func(cv *CVOptions) { cv.CVChainShare = 0.5 }},
		{"log density", Values(d.y), func(cv *CVOptions) { cv.LossFunction = LogDensityLoss }},
		{"classes", Classes(d.two), nil},
		{"misclassification", Classes(d.two), func(cv *CVOptions) { cv.LossFunction = MisclassificationLoss }},
		{"either", Values(d.y), either},
		{"varying", Values(d.varying), either},
	} {
		cv := backgroundCV(c.change)
		waited := must(BartMachineCV(ctx, d.x, c.y, o, cv))(t)
		fit := sameCV(t, c.name, must(BartMachineCVNoWait(d.x, c.y, o, cv))(t), waited, partsOfCV)
		if c.name == "varying" && fit.Extended == nil {
			t.Error("the response with varying noise has no heteroskedastic model")
		}
		if fit.Model != nil {
			other, target, known := fit.Model.Classes()
			if o, t2, k := waited.Model.Classes(); other != o || target != t2 || known != k {
				t.Errorf("%s: classes %s, %s", c.name, other, target)
			}
		}
	}
	extended := func(fit *ExtendedCVFit) (marshaler, CVResults) { return fit.Model, fit.CVResults }
	noise := backgroundCV(func(cv *CVOptions) { cv.Heteroskedastic, cv.VariancePriorSD = true, 0.4 })
	sameCV(t, "heteroskedastic", must(BartMachineExtendedCVNoWait(d.x, Values(d.varying), o, noise))(t),
		must(BartMachineExtendedCV(ctx, d.x, Values(d.varying), o, noise))(t), extended)
	log, positive := kindsOptions(30, 1), make([]float64, len(d.y))
	log.ResponseTransform = LogTransform
	for i, v := range d.varying {
		positive[i] = math.Exp(v / 5)
	}
	for _, cv := range []*CVOptions{backgroundCV(nil), backgroundCV(either)} {
		sameCV(t, "log", must(BartMachineExtendedCVNoWait(d.x, Values(positive), log, cv))(t), must(BartMachineExtendedCV(ctx, d.x, Values(positive), log, cv))(t), extended)
	}
	levels := []string{"a", "b", "c"}
	for _, cv := range []*CVOptions{backgroundCV(nil), backgroundCV(func(cv *CVOptions) { cv.Search, cv.SearchBudget = RandomSearch, 3 })} {
		sameCV(t, "ordinal", must(BartMachineOrdinalCVNoWait(d.x, d.classes, levels, o, nil, cv))(t), must(BartMachineOrdinalCV(ctx, d.x, d.classes, levels, o, nil, cv))(t),
			func(fit *OrdinalCVFit) (marshaler, CVResults) { return fit.Model, fit.CVResults })
	}
	sequential := DefaultMulticlassOptions()
	sequential.MulticlassMethod = Sequential
	for m, cv := range map[*MulticlassOptions]*CVOptions{nil: backgroundCV(nil), sequential: backgroundCV(func(cv *CVOptions) { cv.LossFunction = LogLoss })} {
		sameCV(t, "multiclass", must(BartMachineMulticlassCVNoWait(d.x, d.classes, o, m, cv))(t), must(BartMachineMulticlassCV(ctx, d.x, d.classes, o, m, cv))(t),
			func(fit *MulticlassCVFit) (marshaler, CVResults) { return fit.Model, fit.CVResults })
	}
	for _, labels := range [][]string{d.two, d.classes} {
		m, results, err := BartMachineClassesCV(ctx, d.x, labels, o, backgroundCV(nil))
		if err != nil {
			t.Fatal(err)
		}
		sameCV(t, "labels", must(BartMachineClassesCVNoWait(d.x, labels, o, backgroundCV(nil)))(t), &ClassesCVFit{Model: m, CVResults: *results},
			func(fit *ClassesCVFit) (marshaler, CVResults) { return fit.Model, fit.CVResults })
	}
}

func TestBackgroundCVStopped(t *testing.T) {
	ctx := context.Background()
	d := newKindsData()
	long := kindsOptions(longKinds, 1)
	for _, cv := range []*CVOptions{backgroundCV(nil), backgroundCV(func(cv *CVOptions) { cv.HeteroskedasticCVs = []bool{false, true} })} {
		b := must(BartMachineCVNoWait(d.x, Values(d.y), long, cv))(t)
		if p := must(b.BartMachineProgress())(t); !(p.CrossValidated < 1) || p.NumSamplesCompleted != 0 {
			t.Errorf("progress %+v", p)
		}
		if err := b.BartMachineStop(); err != nil {
			t.Fatal(err)
		}
		_, err := b.BartMachineWait(ctx)
		failsWith(t, "stopped", err, "during the cross-validation")
	}
	// few and short chains in the folds, so that the last model is the long one
	for _, heteroskedastic := range []bool{false, true} {
		y, settings := Values(d.y), 12
		cv := backgroundCV(func(cv *CVOptions) { cv.CVChainShare = 0.0001 })
		if heteroskedastic {
			y, settings, cv.Heteroskedastic, cv.NumVarianceTrees = Values(d.varying), 4, true, 5
		}
		b := must(BartMachineCVNoWait(d.x, y, long, cv))(t)
		untilProgress(t, b.BartMachineProgressWith, fiveSamples)
		if err := b.BartMachineStop(); err != nil {
			t.Fatal(err)
		}
		fit := must(b.BartMachineWait(ctx))(t)
		best := func(name string) float64 { return fit.CVStats.Values(name)[0] }
		m, _ := partsOfCV(fit)
		draws := m.(interface{ NumSamples() int }).NumSamples()
		if draws < 5 || draws >= longKinds || len(fit.CVStats.Values("k")) != settings {
			t.Errorf("%d draws, %v", draws, fit.CVStats)
		}
		o := kindsOptions(draws, 1)
		o.NumTrees, o.K, o.Nu, o.Q, o.Alpha = int(best("num_trees")), best("k"), best("nu"), best("q"), best("alpha")
		if heteroskedastic {
			e := extendedWith(func(e *ExtendedOptions) { e.Heteroskedastic, e.NumVarianceTrees = true, 5 })
			sameModel(t, "heteroskedastic", m, must(BartMachineExtended(ctx, d.x, y, o, e))(t))
		} else {
			sameModel(t, "regression", m, must(BartMachine(ctx, d.x, y, o))(t))
		}
	}
}

func TestBackgroundCVForgottenAndMistakes(t *testing.T) {
	d := newKindsData()
	long := kindsOptions(longKinds, 1)
	must(BartMachineCVNoWait(d.x, Values(d.y), long, nil))(t) // nothing refers to these
	must(BartMachineOrdinalCVNoWait(d.x, d.classes, []string{"a", "b", "c"}, long, nil, nil))(t)
	must(BartMachineMulticlassCVNoWait(d.x, d.classes, long, nil, nil))(t)
	runtime.GC()
	called := kindsOptions(10, 1)
	called.Progress = func(float64) error { return nil }
	_, progress := BartMachineCVNoWait(d.x, Values(d.y), called, nil)
	_, k := BartMachineCVNoWait(d.x, Values(d.y), long, backgroundCV(func(cv *CVOptions) { cv.KCVs = []float64{-1} }))
	_, either := BartMachineExtendedCVNoWait(d.x, Values(d.y), long, backgroundCV(func(cv *CVOptions) { cv.HeteroskedasticCVs = []bool{false, true} }))
	_, search := BartMachineMulticlassCVNoWait(d.x, d.classes, long, nil, backgroundCV(func(cv *CVOptions) { cv.Search = RandomSearch }))
	for what, err := range map[string]error{"Progress": progress, "k": k, "plain": either, "grid only": search} {
		if e, ok := err.(*Error); !ok || !e.Invalid || !strings.Contains(e.Message, what) {
			t.Errorf("%s: %v", what, err)
		}
	}
}
