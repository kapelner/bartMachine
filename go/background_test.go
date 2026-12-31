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
