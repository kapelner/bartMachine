package bartmachine

// Models that are built in the background: the functions with NoWait and BartMachineBuild

import (
	"bytes"
	"context"
	"errors"
	"math"
	"runtime"
	"strings"
	"testing"
	"time"
)

// longRun is far more samples than any test waits for.
const longRun = 2_000_000

func backgroundData() (x *Table, y []float64) {
	part := func(i int, by float64) float64 { return math.Mod(float64(i)*by, 1) }
	a, b, y := make([]float64, 120), make([]float64, 120), make([]float64, 120)
	for i := range y {
		a[i], b[i] = part(i+1, 0.6180339887), part(i+1, 0.7548776662)
		y[i] = 1 + 5*a[i] + part(i+1, 0.5698402910)
	}
	return NewTable().Numbers("a", a).Numbers("b", b), y
}

func backgroundOptions(change func(o *Options)) *Options {
	o := DefaultOptions()
	o.NumTrees, o.NumBurnIn, o.NumSamples, o.NumChains, o.Seed, o.NumThreads = 10, 20, 40, 2, Seed(3), 2
	if change != nil {
		change(o)
	}
	return o
}

func extendedWith(change func(e *ExtendedOptions)) *ExtendedOptions {
	e := DefaultExtendedOptions()
	change(e)
	return e
}

func untilSamples[M any](t *testing.T, b *BartMachineBuild[M]) *BuildProgress {
	t.Helper()
	for start := time.Now(); time.Since(start) < time.Minute; time.Sleep(10 * time.Millisecond) {
		p, err := b.BartMachineProgress()
		if err != nil {
			t.Fatal(err)
		}
		if p.NumSamplesCompleted >= 5 {
			return p
		}
	}
	t.Fatal("no samples in a minute")
	return nil
}

type marshaler interface{ MarshalBinary() ([]byte, error) }

func sameModel(t *testing.T, name string, a, b marshaler) {
	t.Helper()
	inA, errA := a.MarshalBinary()
	inB, errB := b.MarshalBinary()
	if errA != nil || errB != nil || !bytes.Equal(inA, inB) {
		t.Errorf("%s: the models differ (%v, %v)", name, errA, errB)
	}
}

func TestBackgroundSameModel(t *testing.T) {
	ctx := context.Background()
	x, y := backgroundData()
	classes, levels, censored := make([]string, len(y)), make([]string, len(y)), make([]bool, len(y))
	for i, v := range y {
		classes[i], levels[i], censored[i] = "low", "low", v > 5
		if v > 4 {
			classes[i] = "high"
		}
		if v >= 5 {
			levels[i] = "high"
		} else if v >= 3 {
			levels[i] = "mid"
		}
	}
	for name, c := range map[string]struct {
		y      Response
		change func(o *Options)
	}{"regression": {Values(y), nil}, "thin": {Values(y), func(o *Options) { o.Thin = 2 }}, "classes": {Classes(classes), nil}} {
		o := backgroundOptions(c.change)
		b := must(BartMachineNoWait(x, c.y, o))(t)
		m := must(b.BartMachineWait(ctx))(t)
		sameModel(t, name, m, must(BartMachine(ctx, x, c.y, o))(t))
		if again := must(b.BartMachineWait(ctx))(t); again != m {
			t.Errorf("%s: another model the second time", name)
		}
		p := must(b.BartMachineProgress())(t)
		if !p.Done || p.Stopped || p.Failed || p.Progress != 1 || p.NumSamplesCompleted != 40 || !math.IsNaN(p.TimeRemainingEstimate) {
			t.Errorf("%s: progress %+v", name, p)
		}
	}
	for name, c := range map[string]struct {
		e      *ExtendedOptions
		change func(o *Options)
	}{
		"heteroskedastic": {extendedWith(func(e *ExtendedOptions) { e.Heteroskedastic = true }), nil}, "linear": {extendedWith(func(e *ExtendedOptions) { e.LinearCovariates = []string{"b"} }), nil},
		"censored": {extendedWith(func(e *ExtendedOptions) { e.Censored = censored }), nil}, "quantile": {nil, func(o *Options) { o.Quantile = 0.8 }},
		"nonparametric": {nil, func(o *Options) { o.NonparametricErrors = true }}, "log": {nil, func(o *Options) { o.ResponseTransform = LogTransform }},
	} {
		o := backgroundOptions(c.change)
		b := must(BartMachineExtendedNoWait(x, Values(y), o, c.e))(t)
		sameModel(t, name, must(b.BartMachineWait(ctx))(t), must(BartMachineExtended(ctx, x, Values(y), o, c.e))(t))
	}
	order := []string{"low", "mid", "high"}
	b := must(BartMachineOrdinalNoWait(x, levels, order, backgroundOptions(nil), nil))(t)
	sameModel(t, "ordinal", must(b.BartMachineWait(ctx))(t), must(BartMachineOrdinal(ctx, x, levels, order, backgroundOptions(nil), nil))(t))
}

func TestBackgroundStop(t *testing.T) {
	ctx := context.Background()
	x, y := backgroundData()
	for _, thin := range []int{1, 3} {
		one := func(samples int) *Options {
			return backgroundOptions(func(o *Options) { o.Thin, o.NumChains, o.NumSamples = thin, 1, samples })
		}
		b := must(BartMachineNoWait(x, Values(y), one(longRun)))(t)
		p := untilSamples(t, b)
		if p.Done || p.Stopped || p.Progress <= 0 || p.Progress >= 1 || !(p.TimeRemainingEstimate > 0) || len(p.Iterations) != 1 || p.NumSamples != longRun {
			t.Errorf("progress %+v", p)
		}
		if text := b.String(); !strings.Contains(text, "draws after the burn-in") {
			t.Error(text)
		}
		if err := b.BartMachineStop(); err != nil {
			t.Fatal(err)
		}
		m := must(b.BartMachineWait(ctx))(t)
		if m.NumSamples() < 5 || m.NumSamples() >= longRun {
			t.Errorf("%d samples", m.NumSamples())
		}
		sameModel(t, "stopped", m, must(BartMachine(ctx, x, Values(y), one(m.NumSamples())))(t))
		if p := must(b.BartMachineProgress())(t); !p.Stopped || !p.Done {
			t.Errorf("progress %+v", p)
		}
	}
	b := must(BartMachineNoWait(x, Values(y), backgroundOptions(func(o *Options) { o.NumBurnIn = longRun })))(t)
	if err := b.BartMachineStop(); err != nil {
		t.Fatal(err)
	}
	if _, err := b.BartMachineWait(ctx); err == nil || !strings.Contains(err.Error(), "burn-in") {
		t.Error("stopped in the burn-in:", err)
	}
}

func TestBackgroundContextsAndClosing(t *testing.T) {
	x, y := backgroundData()
	long := backgroundOptions(func(o *Options) { o.NumSamples = longRun })
	b := must(BartMachineNoWait(x, Values(y), long))(t)
	ctx, cancel := context.WithTimeout(context.Background(), 50*time.Millisecond)
	defer cancel()
	if _, err := b.BartMachineWait(ctx); !errors.Is(err, context.DeadlineExceeded) {
		t.Error("the waiting ended with", err)
	}
	if p := must(b.BartMachineProgress())(t); p.Done {
		t.Error("the build ended with the waiting")
	}
	b.Close()
	b.Close()
	if _, err := b.BartMachineProgress(); !errors.Is(err, ErrBuildClosed) {
		t.Error("closed:", err)
	}
	for range 5 { // nothing refers to these
		must(BartMachineNoWait(x, Values(y), long))(t)
	}
	runtime.GC()
	for name, change := range map[string]func(o *Options){
		"trees": func(o *Options) { o.NumTrees = 0 }, "progress": func(o *Options) { o.Progress = func(float64) error { return nil } }, "quantile": func(o *Options) { o.Quantile = 0.5 },
	} {
		var e *Error
		if _, err := BartMachineNoWait(x, Values(y), backgroundOptions(change)); !errors.As(err, &e) || !e.Invalid {
			t.Errorf("%s: %v", name, err)
		}
	}
}

func watched[M marshaler](t *testing.T, name string, ofSigsq bool, b *BartMachineBuild[M], fit func() (M, error)) {
	t.Helper()
	var seen []*BuildProgress
	last := must(b.BartMachineWatch(context.Background(), 100*time.Millisecond, func(now *BuildProgress) error { // the build may have ended before the first look
		seen = append(seen, now)
		return nil
	}))(t)
	if !last.Done || last.Failed || last.NumSamplesCompleted != 300 || len(seen) == 0 || seen[len(seen)-1] != last || last.Figure == nil {
		t.Fatalf("%s: progress %+v of %d", name, last, len(seen))
	}
	d, n := last.Draws, 2*(last.NumIterations+1)
	if len(d.Chain) != n || len(d.Iteration) != n || len(d.NumLeaves) != n || d.Chain[0] != 1 || d.Iteration[0] != 0 || d.Chain[n-1] != 2 || d.Iteration[n-1] != last.NumIterations {
		t.Errorf("%s: %d draws of %d", name, len(d.Chain), n)
	}
	title := "Number of Leaves by MCMC Iteration"
	if ofSigsq {
		title = "Sigsq by MCMC Iteration"
	}
	if (d.Sigsq != nil) != ofSigsq || !strings.Contains(string(must(last.Figure.JSON())(t)), title) {
		t.Errorf("%s: not of %s", name, title)
	}
	if png := must(last.Figure.PNG(400, 300, 1))(t); string(png[1:4]) != "PNG" {
		t.Errorf("%s: no PNG file", name)
	}
	sameModel(t, name, must(b.BartMachineWait(context.Background()))(t), must(fit())(t))
	if !must(b.BartMachineWatch(context.Background(), 5*time.Second, nil))(t).Done { // after the end: one look, whatever the delay
		t.Errorf("%s: not done", name)
	}
}

func TestBackgroundWatched(t *testing.T) {
	ctx := context.Background()
	x, y := backgroundData()
	o := backgroundOptions(func(o *Options) { o.NumSamples = 300 })
	noise := extendedWith(func(e *ExtendedOptions) { e.Heteroskedastic = true })
	classes, levels, order := make([]string, len(y)), make([]string, len(y)), []string{"low", "mid", "high"}
	for i, v := range y {
		classes[i], levels[i] = "low", "mid"
		if v > 4 {
			classes[i] = "high"
		}
		if v < 3 {
			levels[i] = "low"
		} else if v >= 5 {
			levels[i] = "high"
		}
	}
	watched(t, "regression", true, must(BartMachineNoWait(x, Values(y), o))(t), func() (*Model, error) { return BartMachine(ctx, x, Values(y), o) })
	watched(t, "classes", false, must(BartMachineNoWait(x, Classes(classes), o))(t), func() (*Model, error) { return BartMachine(ctx, x, Classes(classes), o) })
	watched(t, "heteroskedastic", false, must(BartMachineExtendedNoWait(x, Values(y), o, noise))(t), func() (*ExtendedModel, error) { return BartMachineExtended(ctx, x, Values(y), o, noise) })
	watched(t, "ordinal", false, must(BartMachineOrdinalNoWait(x, levels, order, o, nil))(t),
		func() (*ExtendedModel, error) { return BartMachineOrdinal(ctx, x, levels, order, o, nil) })

	b := must(BartMachineNoWait(x, Values(y), backgroundOptions(func(o *Options) { o.NumSamples = longRun })))(t)
	untilSamples(t, b)
	calls, enough := 0, errors.New("enough")
	count := func(*BuildProgress) error {
		if calls++; calls == 4 {
			return enough
		}
		return nil
	}
	if now := must(b.BartMachineWatch(ctx, 0, count))(t); calls != 1 || now.Done || now.Convergence == nil || len(now.Draws.Chain) < 20 {
		t.Errorf("one look: %d calls", calls)
	}
	if p := must(b.BartMachineProgress())(t); p.Draws != nil || p.Figure != nil {
		t.Error("the progress has draws")
	}
	if now, err := b.BartMachineWatch(ctx, 100*time.Millisecond, count); err != enough || calls != 4 || now == nil {
		t.Errorf("an error of the function: %v after %d calls", err, calls)
	}
	soon, cancel := context.WithTimeout(ctx, 200*time.Millisecond)
	defer cancel()
	if _, err := b.BartMachineWatch(soon, time.Minute, nil); !errors.Is(err, context.DeadlineExceeded) {
		t.Error("the watching ended with", err)
	}
	if p := must(b.BartMachineProgress())(t); p.Done || p.Stopped {
		t.Error("the build ended with the watching")
	}
	for _, wrong := range []time.Duration{-1, time.Millisecond} {
		if _, err := b.BartMachineWatch(ctx, wrong, nil); err == nil || !strings.Contains(err.Error(), "delay") {
			t.Error(wrong, err)
		}
	}
	b.Close()
	if _, err := b.BartMachineWatch(ctx, 0, nil); !errors.Is(err, ErrBuildClosed) {
		t.Error("closed:", err)
	}
	several := must(BartMachineMulticlassNoWait(x, levels, backgroundOptions(nil), nil))(t)
	if _, err := several.BartMachineWatch(ctx, 0, nil); err == nil || !strings.Contains(err.Error(), "There is nothing to plot: this kind of model does not show its draws while it is built.") {
		t.Error("several forests:", err)
	}
}
