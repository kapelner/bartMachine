package bartmachine

// Models that are built in the background: R's wait = FALSE of every function that builds a model, bart_machine_progress(), bart_machine_watch(), bart_machine_stop() and bart_machine_wait(). A
// thread of the engine builds them, which calls nothing of Go and has a copy of the data.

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
	"time"
)

// ErrBuildClosed is returned by the methods of a BartMachineBuild after Close.
var ErrBuildClosed = invalid("the build is closed")

// BuildDiagnostics are the numbers of a BuildConvergence, a value per quantity: R's diagnostics. NaN: not known.
type BuildDiagnostics struct {
	// Quantity: "f(x)", the largest R-hat and the smallest effective sizes of some training rows, and, if the model has a single one, "sigma^2"
	Quantity               []string
	Rhat, EssBulk, EssTail []float64
}

// BuildConvergence is the convergence of the draws after the burn-in so far, the same number from every chain.
type BuildConvergence struct {
	Diagnostics BuildDiagnostics
	// NumRows are the training rows that "f(x)" is of, and NumChains chains of NumDrawsPerChain draws were compared.
	NumRows, NumChains, NumDrawsPerChain int
	// Every: if more than 1, only 1 of every so many of these draws was used.
	Every int
	// Reason says why there are no numbers; "" if there are.
	Reason string
}

// BuildDraws are the draws so far, with an element for every iteration of every chain, the burn-in included, chain after chain: R's data frame draws.
type BuildDraws struct {
	// Chain counts from 1 and Iteration from 0, the start of the chain.
	Chain, Iteration []int
	// Sigsq is sigma^2; nil if the model has no single one.
	Sigsq []float64
	// NumLeaves is the number of leaves of all trees.
	NumLeaves []int
}

// BuildProgress says how far a BartMachineBuild is: what R's bart_machine_progress() returns.
type BuildProgress struct {
	// Iterations has what each chain has done, burn-in included, and NumIterations what each will do. With several Models, Iterations has those of all chains for the first
	// model, then those for the second one, ..., and NumIterations is the sum of NumIterationsByModel.
	Iterations    []int
	NumIterations int
	// NumIterationsByModel has one number unless there are several Models.
	NumIterationsByModel []int
	// Models are the names of the models that belong together, if there are several: propensity scores and outcome, the types of event, the two parts of a hurdle model, or
	// the binary models of the multiclass method Sequential; else nil.
	Models []string
	// CrossValidated is, of a cross-validation, about the share of it that is done; else NaN. Iterations and NumSamplesCompleted are those of the model after it.
	CrossValidated float64
	// NumSamplesCompleted counts the draws after the burn-in so far, of all chains; with several models those that all of them have, and for causal effects those of the
	// outcome model. NumSamples were asked for.
	NumSamplesCompleted, NumSamples int
	// Progress is the share of the iterations that is done; with several models or a cross-validation, about the share of all the work.
	Progress float64
	// Done: nothing runs any more. Stopped: BartMachineStop ended the build. Failed: an error did, which BartMachineWait returns.
	Done, Stopped, Failed bool
	TimeElapsedInMin      float64
	// TimeRemainingEstimate is in minutes; NaN before the first iteration, after a stop and when done.
	TimeRemainingEstimate float64
	// Convergence is only of the builds of BartMachineNoWait, BartMachineExtendedNoWait and BartMachineOrdinalNoWait, and if it was asked for; else nil.
	Convergence *BuildConvergence
	// SamplingError is that of the mean prediction, as a share of the variance of the response; NaN where it is not known, without Convergence and for ordinal models. It
	// falls as chains or draws are added and is no sign of convergence.
	SamplingError float64
	// Draws and Figure, the plot of them, are only of BartMachineWatch; else nil. Figure is nil before the first iteration too.
	Draws  *BuildDraws
	Figure *Figure
}

// A BartMachineBuild is a model that the engine is building in the background, made by the functions whose names end in NoWait (R's wait = FALSE). M is what the function
// without NoWait returns: a *Model, *ExtendedModel, *MulticlassModel, *WrapperModel, *BCFModel or, of a cross-validation, a *CVFit or one of its relatives. Several goroutines can use it at once. Close, or the garbage collector some time after its last use, gives it up.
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

// startBuild starts a build by call, a function of the engine. complete makes the model once the build is done; it must not refer to the BartMachineBuild, which could
// not be collected then.
func startBuild[M any](s *session, opts *Options, call func(out **C.bart_build) C.bart_status, complete func(s *session, build *C.bart_build) (M, error)) (*BartMachineBuild[M], error) {
	var build *C.bart_build
	if err := s.check(call(&build)); err != nil {
		return nil, err
	}
	b := &BartMachineBuild[M]{build: build, verbose: opts.Verbose, complete: complete}
	b.cleanup = runtime.AddCleanup(b, func(build *C.bart_build) { C.bart_build_free(build) }, build)
	return b, nil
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

// Each kind has a function that makes the model of a build that is done, as the function that waits does

func completePlain(o *Options, y Response) func(s *session, build *C.bart_build) (*Model, error) {
	classes := Response{classification: y.classification, other: y.other, target: y.target} // without the numbers
	return func(s *session, build *C.bart_build) (*Model, error) {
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
	}
}

func completeExtended(o *Options) func(s *session, build *C.bart_build) (*ExtendedModel, error) {
	return func(s *session, build *C.bart_build) (*ExtendedModel, error) {
		var model *C.bart_extended
		if err := s.check(C.bart_build_extended(build, &model)); err != nil {
			return nil, err
		}
		return s.illustratedExtended(o, newExtendedModel(model, o.NumThreads, o.Verbose))
	}
}

func completeMulticlass(o *Options) func(s *session, build *C.bart_build) (*MulticlassModel, error) {
	return func(s *session, build *C.bart_build) (*MulticlassModel, error) {
		var model *C.bart_multiclass
		if err := s.check(C.bart_build_multiclass(build, &model)); err != nil {
			return nil, err
		}
		return fittedMulticlass(model, o), nil
	}
}

func completeWrapper(o *Options) func(s *session, build *C.bart_build) (*WrapperModel, error) {
	return func(s *session, build *C.bart_build) (*WrapperModel, error) {
		var model *C.bart_wrapper
		if err := s.check(C.bart_build_wrapper(build, &model)); err != nil {
			return nil, err
		}
		return fittedWrapper(model, o), nil
	}
}

// completeAs makes the model by complete and turns it into another type.
func completeAs[M, N any](complete func(s *session, build *C.bart_build) (M, error), as func(M) N) func(s *session, build *C.bart_build) (N, error) {
	return func(s *session, build *C.bart_build) (N, error) {
		m, err := complete(s, build)
		if err != nil {
			var none N
			return none, err
		}
		return as(m), nil
	}
}

// completeCV gives the model that complete makes with the statistics of its cross-validation.
func completeCV[M, N any](complete func(s *session, build *C.bart_build) (M, error), as func(M, CVResults) N) func(s *session, build *C.bart_build) (N, error) {
	return func(s *session, build *C.bart_build) (N, error) {
		var none N
		stats, err := s.results(func(out **C.bart_results) C.bart_status { return C.bart_build_stats(build, out) }) // a build without a model has none, with the same error
		if err != nil {
			return none, err
		}
		m, err := complete(s, build)
		if err != nil {
			return none, err
		}
		return as(m, cvResults(stats)), nil
	}
}

// BartMachineNoWait is BartMachine in the background (R's bartMachine(wait = FALSE)): it returns at once, while threads of the engine build the model. It has a name of its
// own as it returns another type. Wrong arguments are errors here, and so is an Options.Progress. Every function that builds a model has such a one.
func BartMachineNoWait(x *Table, y Response, opts *Options) (*BartMachineBuild[*Model], error) {
	return plainNoWait(x, y, opts, func(m *Model) *Model { return m })
}

func plainNoWait[M any](x *Table, y Response, opts *Options, as func(*Model) M) (*BartMachineBuild[M], error) {
	o, err := optionsNoWait(opts)
	if err != nil {
		return nil, err
	}
	var b *BartMachineBuild[M]
	err = problem(context.Background(), x, y, o, func(s *session, p *data) error {
		if o.Verbose {
			if err := s.say(s.fitMessages(p, y)); err != nil {
				return err
			}
		}
		b, err = startBuild(s, o, func(out **C.bart_build) C.bart_status {
			return C.bart_fit_start(p.table, p.y, p.options, p.numThreads, out)
		},
			completeAs(completePlain(o, y), as))
		return err
	})
	return b, err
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
		b, err = startBuild(s, o, func(out **C.bart_build) C.bart_status {
			return C.bart_fit_extended_start(p.table, p.y, labels, p.options, c, p.numThreads, out)
		}, completeExtended(o))
		return err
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
		b, err = startBuild(s, o, func(out **C.bart_build) C.bart_status {
			return C.bart_fit_ordinal_start(p.table, p.codes, p.names, p.numLevels, p.options, p.extended, p.numThreads, out)
		}, completeExtended(o))
		return err
	})
	return b, err
}

// BartMachineMulticlassNoWait is BartMachineMulticlass in the background, as BartMachineNoWait.
func BartMachineMulticlassNoWait(x *Table, labels []string, opts *Options, m *MulticlassOptions) (*BartMachineBuild[*MulticlassModel], error) {
	return multiclassNoWait(x, labels, opts, m, func(m *MulticlassModel) *MulticlassModel { return m })
}

func multiclassNoWait[M any](x *Table, labels []string, opts *Options, m *MulticlassOptions, as func(*MulticlassModel) M) (*BartMachineBuild[M], error) {
	o, err := optionsNoWait(opts)
	if err != nil {
		return nil, err
	}
	if err := o.noIllustrations("models of three or more classes"); err != nil {
		return nil, err
	}
	var b *BartMachineBuild[M]
	err = multiclassProblem(context.Background(), x, labels, o, m, func(s *session, p *multiclassData) error {
		if o.Verbose {
			if err := s.say(p.fitMessages); err != nil {
				return err
			}
		}
		b, err = startBuild(s, o, func(out **C.bart_build) C.bart_status {
			return C.bart_fit_multiclass_start(p.table, p.codes, p.names, p.numClasses, p.options, p.multiclass, p.numThreads, out)
		}, completeAs(completeMulticlass(o), as))
		return err
	})
	return b, err
}

// BartMachineClassesNoWait is BartMachineClasses in the background, as BartMachineNoWait.
func BartMachineClassesNoWait(x *Table, labels []string, opts *Options) (*BartMachineBuild[AnyModel], error) {
	if classes, _ := classesOf(labels); len(classes) > 2 {
		return multiclassNoWait(x, labels, opts, nil, func(m *MulticlassModel) AnyModel { return m })
	}
	return plainNoWait(x, Classes(labels), opts, func(m *Model) AnyModel { return m })
}

// ---- The models built on the fits, and Bayesian causal forests

func wrapperNoWait(x *Table, kind Kind, opts *Options, w *WrapperOptions, call func(s *session, p *wrapperInput, out **C.bart_build) C.bart_status) (*BartMachineBuild[*WrapperModel], error) {
	o, err := optionsNoWait(opts)
	if err != nil {
		return nil, err
	}
	var b *BartMachineBuild[*WrapperModel]
	err = wrapperProblem(context.Background(), x, kind, o, w, func(s *session, p *wrapperInput) error {
		b, err = startBuild(s, o, func(out **C.bart_build) C.bart_status { return call(s, p, out) }, completeWrapper(o))
		return err
	})
	return b, err
}

// BartMachineCausalNoWait is BartMachineCausal in the background, as BartMachineNoWait. A stop while the propensity scores are estimated leaves no model.
func BartMachineCausalNoWait(x *Table, treatment, y []float64, opts *Options, w *WrapperOptions) (*BartMachineBuild[*WrapperModel], error) {
	if err := checkCausal(x, treatment, y, w); err != nil {
		return nil, err
	}
	return wrapperNoWait(x, KindCausal, opts, w, func(s *session, p *wrapperInput, out **C.bart_build) C.bart_status {
		return C.bart_fit_causal_start(p.table, s.numbers(treatment), s.numbers(y), p.options, p.wrapper, p.numThreads, out)
	})
}

// BartMachineSurvivalNoWait is BartMachineSurvival in the background, as BartMachineNoWait.
func BartMachineSurvivalNoWait(x *Table, time []float64, event []int32, opts *Options, w *WrapperOptions) (*BartMachineBuild[*WrapperModel], error) {
	return eventsNoWait(x, time, event, KindSurvival, opts, w)
}

// BartMachineCompetingRisksNoWait is BartMachineCompetingRisks in the background, as BartMachineNoWait.
func BartMachineCompetingRisksNoWait(x *Table, time []float64, cause []int32, opts *Options, w *WrapperOptions) (*BartMachineBuild[*WrapperModel], error) {
	return eventsNoWait(x, time, cause, KindCompetingRisks, opts, w)
}

func eventsNoWait(x *Table, time []float64, event []int32, kind Kind, opts *Options, w *WrapperOptions) (*BartMachineBuild[*WrapperModel], error) {
	if err := checkEvents(x, time, event, kind); err != nil {
		return nil, err
	}
	return wrapperNoWait(x, kind, opts, w, func(s *session, p *wrapperInput, out **C.bart_build) C.bart_status {
		return C.bart_fit_events_start(p.table, s.numbers(time), s.integers(event), p.options, p.wrapper, p.numThreads, out)
	})
}

// BartMachineRecurrentNoWait is BartMachineRecurrent in the background, as BartMachineNoWait.
func BartMachineRecurrentNoWait(x *Table, eventTimes [][]float64, endTime []float64, opts *Options, w *WrapperOptions) (*BartMachineBuild[*WrapperModel], error) {
	if x == nil {
		return nil, errNil
	}
	offsets, times, err := histories(eventTimes, endTime, x.numRows)
	if err != nil {
		return nil, err
	}
	return wrapperNoWait(x, KindRecurrent, opts, w, func(s *session, p *wrapperInput, out **C.bart_build) C.bart_status {
		return C.bart_fit_recurrent_start(p.table, s.integers(offsets), s.numbers(times), s.numbers(endTime), p.options, p.wrapper, p.numThreads, out)
	})
}

// BartMachineHurdleNoWait is BartMachineHurdle in the background, as BartMachineNoWait.
func BartMachineHurdleNoWait(x *Table, y []float64, opts *Options, w *WrapperOptions) (*BartMachineBuild[*WrapperModel], error) {
	if err := sameRows("y", len(y), x); err != nil {
		return nil, err
	}
	return wrapperNoWait(x, KindHurdle, opts, w, func(s *session, p *wrapperInput, out **C.bart_build) C.bart_status {
		return C.bart_fit_hurdle_start(p.table, s.numbers(y), p.options, p.wrapper, p.numThreads, out)
	})
}

// BartMachineCountNoWait is BartMachineCount in the background, as BartMachineNoWait.
func BartMachineCountNoWait(x *Table, y []float64, opts *Options, w *WrapperOptions) (*BartMachineBuild[*WrapperModel], error) {
	if err := checkCount(x, y, w); err != nil {
		return nil, err
	}
	return wrapperNoWait(x, KindCount, opts, w, func(s *session, p *wrapperInput, out **C.bart_build) C.bart_status {
		return C.bart_fit_count_start(p.table, s.numbers(y), p.options, p.wrapper, p.numThreads, out)
	})
}

// BartMachineBcfNoWait is BartMachineBcf in the background, as BartMachineNoWait; opts nil: DefaultBCFModelOptions. A stop while the propensity scores are estimated leaves
// no model.
func BartMachineBcfNoWait(x *Table, treatment, y []float64, opts *Options, b *BCFOptions) (*BartMachineBuild[*BCFModel], error) {
	if opts == nil {
		opts = DefaultBCFModelOptions()
	}
	o, err := optionsNoWait(opts)
	if err != nil {
		return nil, err
	}
	var build *BartMachineBuild[*BCFModel]
	err = bcfProblem(context.Background(), x, treatment, y, o, b, func(s *session, p *data, treatment *C.double, c *C.bart_bcf_options) error {
		build, err = startBuild(s, o, func(out **C.bart_build) C.bart_status {
			return C.bart_fit_bcf_start(p.table, treatment, p.y, p.options, c, p.numThreads, out)
		}, func(s *session, build *C.bart_build) (*BCFModel, error) {
			var model *C.bart_bcf
			if err := s.check(C.bart_build_bcf(build, &model)); err != nil {
				return nil, err
			}
			m := new(BCFModel)
			m.set(model, o.NumThreads, o.Verbose)
			return m, nil
		})
		return err
	})
	return build, err
}

// ---- Cross-validations

func (o *Options) sayCrossValidates() {
	if o.Verbose {
		printText("bartMachine cross-validates in the background...")
	}
}

// BartMachineCVNoWait is BartMachineCV in the background (R's bartMachineCV(wait = FALSE)), as BartMachineNoWait: BartMachineWait gives the *CVFit. A stop during the
// cross-validation leaves no model, a later one shortens the last model. With Options.Verbose it prints that it began, not the settings that are tried.
func BartMachineCVNoWait(x *Table, y Response, opts *Options, cv *CVOptions) (*BartMachineBuild[*CVFit], error) {
	return cvNoWait(x, y, opts, cv, func(fit *CVFit) *CVFit { return fit })
}

func cvNoWait[M any](x *Table, y Response, opts *Options, cv *CVOptions, as func(*CVFit) M) (*BartMachineBuild[M], error) {
	if cv == nil {
		cv = DefaultCVOptions()
	}
	noise, err := cv.noiseOf(y)
	if err != nil {
		return nil, err
	}
	return tuneNoWait(x, y, opts, cv, func(p *data, c *C.bart_cv_options, out **C.bart_build) C.bart_status {
		if noise != nil {
			return C.bart_fit_regression_cv_start(p.table, p.y, p.options, noise, c, p.numThreads, out)
		}
		return C.bart_fit_cv_start(p.table, p.y, p.options, c, p.numThreads, out)
	}, func(o *Options) func(s *session, build *C.bart_build) (M, error) {
		plain, extended := completePlain(o, y), completeExtended(o)
		return completeCV(func(s *session, build *C.bart_build) (fit *CVFit, err error) {
			fit = new(CVFit)
			// the kind is known once the cross-validation has chosen it; without a choice bart_build_model() gives the error
			if C.bart_build_kind(build) == C.BART_OF_EXTENDED {
				fit.Extended, err = extended(s, build)
			} else {
				fit.Model, err = plain(s, build)
			}
			return fit, err
		}, func(fit *CVFit, results CVResults) M {
			fit.CVResults = results
			return as(fit)
		})
	})
}

// tuneNoWait is tune in the background; complete gives what makes the model, from the options.
func tuneNoWait[M any](x *Table, y Response, opts *Options, cv *CVOptions, call func(p *data, c *C.bart_cv_options, out **C.bart_build) C.bart_status,
	complete func(o *Options) func(s *session, build *C.bart_build) (M, error)) (*BartMachineBuild[M], error) {
	o, err := optionsNoWait(opts)
	if err != nil {
		return nil, err
	}
	var b *BartMachineBuild[M]
	err = problem(context.Background(), x, y, o, func(s *session, p *data) error {
		c, err := s.cvOptions(cv, x.numRows)
		if err != nil {
			return err
		}
		o.sayCrossValidates()
		b, err = startBuild(s, o, func(out **C.bart_build) C.bart_status { return call(p, c, out) }, complete(o))
		return err
	})
	return b, err
}

// BartMachineExtendedCVNoWait is BartMachineExtendedCV in the background, as BartMachineCVNoWait.
func BartMachineExtendedCVNoWait(x *Table, y Response, opts *Options, cv *CVOptions) (*BartMachineBuild[*ExtendedCVFit], error) {
	either, err := cv.onlyExtended(y, opts)
	if err != nil {
		return nil, err
	}
	if either {
		return cvNoWait(x, y, opts, cv, func(fit *CVFit) *ExtendedCVFit { return &ExtendedCVFit{Model: fit.Extended, CVResults: fit.CVResults} })
	}
	if cv == nil {
		cv = DefaultCVOptions()
	}
	return tuneNoWait(x, y, opts, cv, func(p *data, c *C.bart_cv_options, out **C.bart_build) C.bart_status {
		return C.bart_fit_extended_cv_start(p.table, p.y, p.options, c, p.numThreads, out)
	}, func(o *Options) func(s *session, build *C.bart_build) (*ExtendedCVFit, error) {
		return completeCV(completeExtended(o), func(m *ExtendedModel, results CVResults) *ExtendedCVFit {
			return &ExtendedCVFit{Model: m, CVResults: results}
		})
	})
}

// BartMachineOrdinalCVNoWait is BartMachineOrdinalCV in the background, as BartMachineCVNoWait.
func BartMachineOrdinalCVNoWait(x *Table, labels, levels []string, opts *Options, e *ExtendedOptions, cv *CVOptions) (*BartMachineBuild[*OrdinalCVFit], error) {
	o, err := optionsNoWait(opts)
	if err != nil {
		return nil, err
	}
	if cv == nil {
		cv = DefaultCVOptions()
	}
	var b *BartMachineBuild[*OrdinalCVFit]
	err = ordinalProblem(context.Background(), x, labels, levels, o, e, func(s *session, p *ordinalData) error {
		c, err := s.cvOptions(cv, x.numRows)
		if err != nil {
			return err
		}
		c.loss = cv.LossFunction.or(RankedProbabilityLoss)
		o.sayCrossValidates()
		b, err = startBuild(s, o, func(out **C.bart_build) C.bart_status {
			return C.bart_fit_ordinal_cv_start(p.table, p.codes, p.names, p.numLevels, p.options, p.extended, c, p.numThreads, out)
		}, completeCV(completeExtended(o), func(m *ExtendedModel, results CVResults) *OrdinalCVFit {
			return &OrdinalCVFit{Model: m, CVResults: results}
		}))
		return err
	})
	return b, err
}

// BartMachineMulticlassCVNoWait is BartMachineMulticlassCV in the background, as BartMachineCVNoWait.
func BartMachineMulticlassCVNoWait(x *Table, labels []string, opts *Options, m *MulticlassOptions, cv *CVOptions) (*BartMachineBuild[*MulticlassCVFit], error) {
	return multiclassCVNoWait(x, labels, opts, m, cv, func(m *MulticlassModel, results CVResults) *MulticlassCVFit {
		return &MulticlassCVFit{Model: m, CVResults: results}
	})
}

func multiclassCVNoWait[M any](x *Table, labels []string, opts *Options, m *MulticlassOptions, cv *CVOptions, as func(*MulticlassModel, CVResults) M) (*BartMachineBuild[M], error) {
	o, err := optionsNoWait(opts)
	if err != nil {
		return nil, err
	}
	if cv == nil {
		cv = DefaultCVOptions()
	}
	if err := o.noIllustrations("models of three or more classes"); err != nil {
		return nil, err
	}
	var b *BartMachineBuild[M]
	err = multiclassProblem(context.Background(), x, labels, o, m, func(s *session, p *multiclassData) error {
		c, err := s.cvOptions(cv, x.numRows)
		if err != nil {
			return err
		}
		o.sayCrossValidates()
		b, err = startBuild(s, o, func(out **C.bart_build) C.bart_status {
			return C.bart_fit_multiclass_cv_start(p.table, p.codes, p.names, p.numClasses, p.options, p.multiclass, c, p.numThreads, out)
		}, completeCV(completeMulticlass(o), as))
		return err
	})
	return b, err
}

// BartMachineClassesCVNoWait is BartMachineClassesCV in the background, as BartMachineCVNoWait.
func BartMachineClassesCVNoWait(x *Table, labels []string, opts *Options, cv *CVOptions) (*BartMachineBuild[*ClassesCVFit], error) {
	if classes, _ := classesOf(labels); len(classes) > 2 {
		return multiclassCVNoWait(x, labels, opts, nil, cv, func(m *MulticlassModel, results CVResults) *ClassesCVFit {
			return &ClassesCVFit{Model: m, CVResults: results}
		})
	}
	return cvNoWait(x, Classes(labels), opts, cv, func(fit *CVFit) *ClassesCVFit { return &ClassesCVFit{Model: fit.Model, CVResults: fit.CVResults} })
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

// textsOf are the texts of a name in results of the engine; nil if there are none.
func textsOf(results *C.bart_results, name string) []string {
	var out []string
	for i := range C.bart_results_count(results) {
		if C.GoString(C.bart_results_name(results, i)) != name {
			continue
		}
		for j := range C.bart_results_num_texts(results, i) {
			out = append(out, C.GoString(C.bart_results_text(results, i, j)))
		}
	}
	return out
}

// buildState is what the engine says of a build: its numbers and texts and, on request, R's text of them.
type buildState struct {
	Results
	models, quantities, reason []string
	text                       string
	figure                     *Figure // of the draws, if there are any
}

// progress asks the engine; draws: also for the draws so far and their figure, with the convergence.
func (b *BartMachineBuild[M]) progress(convergence, draws, withText, whole bool) (*buildState, error) {
	state := new(buildState)
	err := b.use(context.Background(), func(s *session, build *C.bart_build) error {
		var out *C.bart_results
		var status C.bart_status
		if draws {
			status = C.bart_build_progress_draws(build, &out)
		} else if convergence {
			status = C.bart_build_progress_convergence(build, &out)
		} else {
			status = C.bart_build_progress(build, &out)
		}
		if err := s.check(status); err != nil {
			return err
		}
		var err error
		if withText {
			state.text, err = s.text(func(buffer *C.char, size *C.size_t) C.bart_status {
				return C.bart_build_text(out, flag(whole), buffer, size)
			})
		}
		if draws && err == nil {
			var figure *C.bart_figure
			if err = s.check(C.bart_plot_build(out, &figure)); figure != nil {
				state.figure = ownFigure(figure)
			}
		}
		state.models, state.quantities, state.reason = textsOf(out, "models"), textsOf(out, "convergence_quantity"), textsOf(out, "convergence_reason")
		state.Results = takeResults(out)
		return err
	})
	return state, err
}

// number is the first number of a name; NaN if there is none, as some are there for some kinds of models only.
func (state *buildState) number(name string) float64 {
	if v := state.Values(name); len(v) > 0 {
		return v[0]
	}
	return math.NaN()
}

func (state *buildState) count(name string) int { return int(state.number(name)) }

func (state *buildState) counts(name string) []int {
	var out []int
	for _, v := range state.Values(name) {
		out = append(out, int(v))
	}
	return out
}

// BartMachineProgress says how far the model is, and how well its chains agree so far (R's bart_machine_progress()). With Options.Verbose it is also printed, as R does.
// The convergence can take a second or two when there are many draws: a loop that only looks how far it is calls BartMachineProgressWith(false).
func (b *BartMachineBuild[M]) BartMachineProgress() (*BuildProgress, error) {
	return b.BartMachineProgressWith(true)
}

// BartMachineProgressWith is BartMachineProgress with R's argument convergence: whether to calculate the convergence and the sampling error. They only inform: a small
// R-hat does not prove convergence, and stopping when it looks good makes it too optimistic.
func (b *BartMachineBuild[M]) BartMachineProgressWith(convergence bool) (*BuildProgress, error) {
	r, err := b.progress(convergence, false, b.verbose, false)
	if err != nil {
		return nil, err
	}
	printText(r.text)
	return r.progress(), nil
}

func (r *buildState) progress() *BuildProgress {
	p := &BuildProgress{
		Iterations: r.counts("iterations"), NumIterationsByModel: r.counts("num_iterations"), Models: r.models, CrossValidated: r.number("cross_validated"),
		NumSamplesCompleted: r.count("num_samples_completed"), NumSamples: r.count("num_samples"),
		Progress: r.number("progress"), Done: r.number("done") != 0, Stopped: r.number("stopped") != 0, Failed: r.number("failed") != 0,
		TimeElapsedInMin: r.number("time_elapsed_in_min"), TimeRemainingEstimate: r.number("time_remaining_estimate"), SamplingError: r.number("sampling_error"),
	}
	for _, n := range p.NumIterationsByModel {
		p.NumIterations += n
	}
	if r.quantities != nil {
		p.Convergence = &BuildConvergence{
			Diagnostics: BuildDiagnostics{Quantity: r.quantities, Rhat: r.Values("convergence_rhat"), EssBulk: r.Values("convergence_ess_bulk"),
				EssTail: r.Values("convergence_ess_tail")},
			NumRows: r.count("convergence_num_rows"), NumChains: r.count("convergence_num_chains"), NumDrawsPerChain: r.count("convergence_num_draws_per_chain"),
			Every: r.count("convergence_every"), Reason: strings.Join(r.reason, ""),
		}
	}
	if r.Values("draws_num_burn_in") != nil {
		p.Draws = &BuildDraws{Chain: r.counts("draws_chain"), Iteration: r.counts("draws_iteration"), Sigsq: r.Values("draws_sigsq"), NumLeaves: r.counts("draws_num_leaves")}
		p.Figure = r.figure
	}
	return p
}

// BartMachineWatch plots the draws so far until the build has ended (R's bart_machine_watch()): sigma^2, or the number of leaves of a model without a single one, of every chain
// by iteration, with a gray line at the end of the burn-in and the convergence so far as subtitle. onPlot gets every plot, as the Figure of the progress, to show it or to write it to a file
// again and again:
//
//	last, err := build.BartMachineWatch(ctx, time.Second, func(now *bartmachine.BuildProgress) error {
//		png, err := now.Figure.PNG(800, 550, 1)
//		if err != nil {
//			return err
//		}
//		return os.WriteFile("build.png", png, 0o644)
//	})
//
// It is called in this goroutine, not before the first iteration, and may be nil. An error that it returns ends the watching, not the build, and is returned with the last progress; so does
// a ctx that is done. delay is the time between two plots, at least 0.1 seconds, 5 seconds in R; 0 plots once. With Options.Verbose the progress is also printed every time, as R does. The
// result is the last progress, with its Figure and Draws. Watching does not change the model. It is an error for the kinds of model that do not show their draws while they are built, those
// whose progress has no Convergence.
func (b *BartMachineBuild[M]) BartMachineWatch(ctx context.Context, delay time.Duration, onPlot func(now *BuildProgress) error) (*BuildProgress, error) {
	if delay != 0 && delay < 100*time.Millisecond {
		return nil, invalid("the delay must be at least 0.1 seconds, or 0 to plot once")
	}
	for {
		r, err := b.progress(true, true, b.verbose, false)
		if err != nil {
			return nil, err
		}
		printText(r.text)
		now := r.progress()
		if onPlot != nil && now.Figure != nil {
			if err := onPlot(now); err != nil {
				return now, err
			}
		}
		if now.Done || delay == 0 {
			return now, nil
		}
		if err := b.use(ctx, func(s *session, build *C.bart_build) error {
			return s.check(C.bart_build_wait(build, C.double(delay.Seconds()), nil))
		}); err != nil {
			return now, err
		}
	}
}

// String is what R prints of the build: how far it is, with the convergence so far.
func (b *BartMachineBuild[M]) String() string {
	state, err := b.progress(true, false, true, true)
	if err != nil {
		return err.Error()
	}
	return strings.TrimRight(state.text, "\n")
}

// BartMachineStop ends the build early, and returns at once (R's bart_machine_stop()). BartMachineWait then gives the model with the draws that were made after the burn-in,
// the same number from every chain: the chains behind the furthest one first catch up with it, and the last ones that are less than half as far are left out. It is the model that a run with
// its seed, chains and samples gives. A build that has ended stays as it is. (A context that is done, in contrast, gives a fit up.)
//
// The forests of all classes, of all types of event and of both parts of a hurdle model have the same draws after a stop. Causal effects need the propensity scores, and the
// model of a cross-validation the best setting: a stop before these are complete leaves no model, and one after them only shortens the outcome model, or the last model.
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
// NoWait. When ctx is done, the waiting ends with its error; the build goes on. It is an error if the build failed, or was stopped before there was a model:
// before the burn-in was over, while propensity scores were estimated or during a cross-validation.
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

// Close gives the build up, if it still runs, and frees it, at once. A model that BartMachineWait returned stays. A BartMachineWait that is waiting in another goroutine ends
// as after BartMachineStop. Closing twice is fine.
func (b *BartMachineBuild[M]) Close() error {
	if !b.mu.TryLock() { // another goroutine uses it, perhaps to wait for the end
		_ = b.use(context.Background(), func(s *session, build *C.bart_build) error { return s.check(C.bart_build_stop(build, nil)) })
		b.mu.Lock()
	}
	defer b.mu.Unlock()
	if b.build != nil {
		b.cleanup.Stop()
		C.bart_build_free(b.build)
		b.build = nil
	}
	return nil
}
