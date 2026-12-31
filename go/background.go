package bartmachine

// Models that are built in the background: R's bartMachine(wait = FALSE), bart_machine_progress(), bart_machine_stop() and bart_machine_wait(). A thread of the engine
// builds them, which calls nothing of Go and has a copy of the data.

/*
#include "bridge.h"
*/
import "C"

import (
	"context"
	"math"
	"runtime"
	"strings"
	"sync"
)

// ErrBuildClosed is returned by the methods of a BartMachineBuild after Close.
var ErrBuildClosed = invalid("the build is closed")

// BuildProgress says how far a BartMachineBuild is: what R's bart_machine_progress() returns.
type BuildProgress struct {
	// Iterations has what each chain has done, burn-in included, and NumIterations what each will do.
	Iterations    []int
	NumIterations int
	// NumSamplesCompleted counts the draws after the burn-in so far, of all chains; NumSamples were asked for.
	NumSamplesCompleted, NumSamples int
	// Progress is the share of the iterations that is done.
	Progress float64
	// Done: nothing runs any more. Stopped: BartMachineStop ended the build. Failed: an error did, which BartMachineWait returns.
	Done, Stopped, Failed bool
	TimeElapsedInMin      float64
	// TimeRemainingEstimate is in minutes; NaN before the first iteration, after a stop and when done.
	TimeRemainingEstimate float64
}

// A BartMachineBuild is a *Model or an *ExtendedModel that the engine is building in the background, made by BartMachineNoWait, BartMachineExtendedNoWait or
// BartMachineOrdinalNoWait (R's bartMachine(wait = FALSE)). Several goroutines can use it at once. Close, or the garbage collector some time after its last use, gives it up.
type BartMachineBuild[M any] struct {
	mu       sync.RWMutex
	build    *C.bart_build
	cleanup  runtime.Cleanup
	verbose  bool
	once     sync.Mutex // held while the model is made
	made     bool
	model    M
	complete func(s *session, build *C.bart_build) (M, error)
}

func newBuild[M any](build *C.bart_build, opts *Options, complete func(s *session, build *C.bart_build) (M, error)) *BartMachineBuild[M] {
	b := &BartMachineBuild[M]{build: build, verbose: opts.Verbose, complete: complete}
	b.cleanup = runtime.AddCleanup(b, func(build *C.bart_build) { C.bart_build_free(build) }, build)
	return b
}

// optionsNoWait are the options of a build, a copy, as the model is made of them later.
func optionsNoWait(opts *Options) (*Options, error) {
	if opts == nil {
		opts = DefaultOptions()
	}
	if opts.Progress != nil {
		return nil, invalid("Options.Progress is not called for a build in the background: ask its BartMachineProgress instead")
	}
	o := *opts
	return &o, nil
}

// BartMachineNoWait is BartMachine in the background (R's bartMachine(wait = FALSE)): it returns at once, while threads of the engine build the model. It has a name of its
// own as it returns another type. Wrong arguments are errors here. There is none for three or more classes, cross-validation, causal forests and the models built on the fits.
func BartMachineNoWait(x *Table, y Response, opts *Options) (*BartMachineBuild[*Model], error) {
	o, err := optionsNoWait(opts)
	if err != nil {
		return nil, err
	}
	var b *BartMachineBuild[*Model]
	err = problem(context.Background(), x, y, o, func(s *session, p *data) error {
		if o.Verbose {
			if err := s.say(s.fitMessages(p, y)); err != nil {
				return err
			}
		}
		var build *C.bart_build
		if err := s.check(C.bart_fit_start(p.table, p.y, p.options, p.numThreads, &build)); err != nil {
			return err
		}
		classes := Response{classification: y.classification, other: y.other, target: y.target}
		b = newBuild(build, o, func(s *session, build *C.bart_build) (*Model, error) {
			var model *C.bart_model
			if err := s.check(C.bart_build_model(build, &model)); err != nil {
				return nil, err
			}
			m, err := s.fitted(model, classes, o)
			if err != nil {
				return nil, err
			}
			if err := s.illustrate(o, model); err != nil {
				m.Close()
				return nil, err
			}
			return m, nil
		})
		return nil
	})
	return b, err
}

// completeExtended makes the model of a build of the engine's two functions for extended models.
func completeExtended(o *Options) func(s *session, build *C.bart_build) (*ExtendedModel, error) {
	return func(s *session, build *C.bart_build) (*ExtendedModel, error) {
		var model *C.bart_extended
		if err := s.check(C.bart_build_extended(build, &model)); err != nil {
			return nil, err
		}
		return s.illustratedExtended(o, newExtendedModel(model, o.NumThreads, o.Verbose))
	}
}

// BartMachineExtendedNoWait is BartMachineExtended in the background, as BartMachineNoWait.
func BartMachineExtendedNoWait(x *Table, y Response, opts *Options, e *ExtendedOptions) (*BartMachineBuild[*ExtendedModel], error) {
	o, err := optionsNoWait(opts)
	if err != nil {
		return nil, err
	}
	var b *BartMachineBuild[*ExtendedModel]
	err = problem(context.Background(), x, y, o, func(s *session, p *data) error {
		c, err := s.extendedOptions(e, y.y, x.numRows)
		if err != nil {
			return err
		}
		if o.Verbose {
			if err := s.sayExtended(p.table, p.options, c, false, y); err != nil {
				return err
			}
		}
		var labels **C.char
		if y.classification {
			labels = s.names([]string{y.target, y.other}) // that coded 1 first
		}
		var build *C.bart_build
		if err := s.check(C.bart_fit_extended_start(p.table, p.y, labels, p.options, c, p.numThreads, &build)); err != nil {
			return err
		}
		b = newBuild(build, o, completeExtended(o))
		return nil
	})
	return b, err
}

// BartMachineOrdinalNoWait is BartMachineOrdinal in the background, as BartMachineNoWait.
func BartMachineOrdinalNoWait(x *Table, labels, levels []string, opts *Options, e *ExtendedOptions) (*BartMachineBuild[*ExtendedModel], error) {
	o, err := optionsNoWait(opts)
	if err != nil {
		return nil, err
	}
	var b *BartMachineBuild[*ExtendedModel]
	err = ordinalProblem(context.Background(), x, labels, levels, o, e, func(s *session, p *ordinalData) error {
		if o.Verbose {
			if err := s.sayExtended(p.table, p.options, p.extended, true, Response{}); err != nil {
				return err
			}
		}
		var build *C.bart_build
		if err := s.check(C.bart_fit_ordinal_start(p.table, p.codes, p.names, p.numLevels, p.options, p.extended, p.numThreads, &build)); err != nil {
			return err
		}
		b = newBuild(build, o, completeExtended(o))
		return nil
	})
	return b, err
}

// use runs f with the build of C, which is not freed meanwhile.
func (b *BartMachineBuild[M]) use(ctx context.Context, f func(s *session, build *C.bart_build) error) error {
	b.mu.RLock()
	defer b.mu.RUnlock()
	if b.build == nil {
		return ErrBuildClosed
	}
	return run(ctx, func(s *session) error { return f(s, b.build) })
}

// progress gets the results of the engine and, on request, R's text of them.
func (b *BartMachineBuild[M]) progress(withText, whole bool) (r Results, text string, err error) {
	err = b.use(context.Background(), func(s *session, build *C.bart_build) error {
		var out *C.bart_results
		if err := s.check(C.bart_build_progress(build, &out)); err != nil {
			return err
		}
		var err error
		if withText {
			text, err = s.text(func(buffer *C.char, size *C.size_t) C.bart_status {
				return C.bart_build_text(out, flag(whole), buffer, size)
			})
		}
		r = takeResults(out)
		return err
	})
	return r, text, err
}

// BartMachineProgress says how far the model is (R's bart_machine_progress()). With Options.Verbose it is also printed, as R does.
func (b *BartMachineBuild[M]) BartMachineProgress() (*BuildProgress, error) {
	r, text, err := b.progress(b.verbose, false)
	if err != nil {
		return nil, err
	}
	printText(text)
	number := func(name string) float64 {
		if v := r.Values(name); len(v) > 0 {
			return v[0]
		}
		return math.NaN()
	}
	p := &BuildProgress{
		NumIterations: int(number("num_iterations")), NumSamplesCompleted: int(number("num_samples_completed")), NumSamples: int(number("num_samples")),
		Progress: number("progress"), Done: number("done") != 0, Stopped: number("stopped") != 0, Failed: number("failed") != 0,
		TimeElapsedInMin: number("time_elapsed_in_min"), TimeRemainingEstimate: number("time_remaining_estimate"),
	}
	for _, i := range r.Values("iterations") {
		p.Iterations = append(p.Iterations, int(i))
	}
	return p, nil
}

// String is what R prints of the build: how far it is.
func (b *BartMachineBuild[M]) String() string {
	_, text, err := b.progress(true, true)
	if err != nil {
		return err.Error()
	}
	return strings.TrimRight(text, "\n")
}

// BartMachineStop ends the build early, and returns at once (R's bart_machine_stop()). BartMachineWait then gives the model with the draws that were made after the burn-in,
// the same number from every chain: the chains behind the furthest one first catch up with it, and the last ones that are less than half as far are left out. It is the model that a run with
// its seed, chains and samples gives. A build that has ended stays as it is. (A context that is done, in contrast, gives a fit up.)
func (b *BartMachineBuild[M]) BartMachineStop() error {
	return b.use(context.Background(), func(s *session, build *C.bart_build) error {
		var wasRunning C.int32_t
		if err := s.check(C.bart_build_stop(build, &wasRunning)); err != nil {
			return err
		}
		if b.verbose {
			printText(C.GoString(C.bart_build_stop_text(wasRunning)))
		}
		return nil
	})
}

// BartMachineWait waits until the model is built and returns it (R's bart_machine_wait()), the same one every time. With a Seed it is the model of the function without
// NoWait. When ctx is done, the waiting ends with its error; the build goes on. It is an error if the build failed, or was stopped before the burn-in was over, as there
// are no draws then.
func (b *BartMachineBuild[M]) BartMachineWait(ctx context.Context) (M, error) {
	var model M
	err := b.use(ctx, func(s *session, build *C.bart_build) error {
		if err := s.check(C.bart_build_wait(build, -1, nil)); err != nil {
			return err
		}
		b.once.Lock()
		defer b.once.Unlock()
		if !b.made {
			m, err := b.complete(s, build)
			if err != nil {
				return err
			}
			b.model, b.made = m, true
		}
		model = b.model
		return nil
	})
	return model, err
}

// Close gives the build up, if it still runs, and frees it, at once. A model that BartMachineWait returned stays. Closing twice is fine.
func (b *BartMachineBuild[M]) Close() error {
	b.mu.Lock()
	defer b.mu.Unlock()
	if b.build != nil {
		b.cleanup.Stop()
		C.bart_build_free(b.build)
		b.build = nil
	}
	return nil
}
