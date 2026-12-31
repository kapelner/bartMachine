#ifndef BART_BUILD_HPP
#define BART_BUILD_HPP

#include "bart_extended_models.hpp"
#include "bart_wrapper_models.hpp"

#include <cstdint>
#include <memory>
#include <string>

// Models that are built in the background (R's wait = FALSE, bart_machine_progress(), bart_machine_stop() and bart_machine_wait()), for the bindings
namespace bart {

// The class of the model that is built, with the codes of BART_OF_MODEL, ... in bart.h. undecided: a BartModel or an ExtendedModel, which depends on what the
// cross-validation of fit_regression_cv() chooses
enum class BuildKind { undecided = -1, model = 0, extended = 1, multiclass = 2, wrapper = 3, bcf = 4 };

// A model that a thread of its own builds. What starts one copies all that it is given and checks it (a wrong argument throws there), so nothing of the caller's is
// used once it returned, and the thread calls nothing of the caller's. With the options' seed the model is that of the function that waits. An object is a
// reference: copies are the same build, and the end of the last one gives the build up. It does not wait for the thread, which ends within about 0.1 seconds (or one iteration
// of the sampler, if that takes longer) and is waited for when the program ends. The functions may be called from several threads at once.
class ModelBuild {
 public:
  // Whether this library can: not in WebAssembly without threads, where starting a build throws std::runtime_error. BART_NO_BACKGROUND, defined when the library is
  // compiled, turns it off elsewhere
  static bool supported();

  static ModelBuild fit(const Table& data, const double* y, const FitOptions& options, int num_threads);                                   // as BartModel::fit()
  static ModelBuild fit_extended(const Table& data, const double* y, const ExtendedFitOptions& options, int num_threads);                  // as ExtendedModel::fit()
  static ModelBuild fit_ordinal(const Table& data, const std::int32_t* level, const ExtendedFitOptions& options, int num_threads);         // as ExtendedModel::fit_ordinal()
  // as the functions of WrapperModel, BcfModel::fit() and Multiclass::fit()
  static ModelBuild fit_causal(const Table& covariates, const double* treatment, const double* y, const CausalFitOptions& options, int num_threads);
  static ModelBuild fit_events(const Table& covariates, const double* time, const std::int32_t* event, const EventFitOptions& options, int num_threads);
  static ModelBuild fit_recurrent(const Table& covariates, const EventHistories& histories, const EventFitOptions& options, int num_threads);
  static ModelBuild fit_hurdle(const Table& covariates, const double* y, const HurdleFitOptions& options, int num_threads);
  static ModelBuild fit_count(const Table& covariates, const double* y, const CountFitOptions& options, int num_threads);
  static ModelBuild fit_bcf(const Table& covariates, const double* treatment, const double* y, const BcfFitOptions& options, int num_threads);
  static ModelBuild fit_multiclass(const Table& data, const std::int32_t* y, const std::vector<std::string>& class_labels, const MulticlassFitOptions& options,
                                   int num_threads);
  // as the functions of these names, whose stats are stats() here. fit_regression_cv() is also for what fit_extended_cv() does
  static ModelBuild fit_cv(const Table& data, const double* y, const FitOptions& options, const CvOptions& cv, int num_threads);
  static ModelBuild fit_regression_cv(const Table& data, const double* y, const ExtendedFitOptions& options, const CvOptions& cv, int num_threads);
  static ModelBuild fit_ordinal_cv(const Table& data, const std::int32_t* level, const ExtendedFitOptions& options, const CvOptions& cv, int num_threads);
  static ModelBuild fit_multiclass_cv(const Table& data, const std::int32_t* y, const std::vector<std::string>& class_labels, const MulticlassFitOptions& options,
                                      const CvOptions& cv, int num_threads);

  // R's bart_machine_progress(), an array for each of its parts: iterations (of every chain, burn-in included), num_iterations (that each will do), num_samples_completed,
  // progress (the share of the iterations), done, stopped, time_elapsed_in_min and time_remaining_estimate (NaN before the first iteration, after a stop and
  // when done). Two more: num_samples (asked for) and failed (1 if the build ended by an error, which model() throws).
  // Several models that belong together (propensity and outcome; the types of event; zero and positive; the binary models of the sequential multiclass method):
  // iterations is chains x models, num_iterations has a number per model, models are their names (texts), num_samples_completed counts the draws that all of them have
  // (for causal effects those of the outcome) and progress is about the share of the work. A cross-validation: cross_validated, about the share of it that is done;
  // iterations and num_samples_completed are then those of the model after it.
  // convergence: also that of the draws after the burn-in so far, for fit(), fit_extended() and fit_ordinal(), the kinds for which R has it: convergence_quantity
  // (texts: "f(x)" and, if the model has a single one, "sigma^2") with convergence_rhat, _ess_bulk and _ess_tail, convergence_num_rows, _num_chains, _num_draws_per_chain,
  // _every and _reason (a text, why there are no numbers; "" if there are), and, but for ordinal models, sampling_error (NaN: none) and sampling_error_reason. It can take
  // a second or two when there are many draws. Later versions may add arrays.
  // draws: also those of every iteration of every chain so far, burn-in included, for the same kinds: draws_chain (from 1), draws_iteration (from 0, the start),
  // draws_sigsq (if the model has a single sigma^2) and draws_num_leaves (of all trees), of one length, and draws_num_burn_in. plot::build_draws() makes R's plot of them.
  Results progress(bool convergence = false, bool draws = false) const;
  // What R prints of such a progress; whole: with the line of print() that says what this is
  static std::string text(const Results& progress, bool whole);
  // R's bart_machine_stop(): asks the chains to end early and returns at once; whether there was something to stop. stop_text(): what R prints then
  bool stop() const;
  static const char* stop_text(bool was_running);
  // Waits for the end, but not longer than this many seconds (negative: as long as it takes); whether the end has come. Asks set_interrupt_check()'s function meanwhile
  // and throws Interrupted if it says so, which ends the waiting and not the build.
  bool wait(double seconds) const;

  // The model of a build that is done, the same one every time, by the function for its kind; throws std::runtime_error if it is not done, if it failed, and if it was
  // stopped before there was a model: before the burn-in was over, while propensity scores were estimated or during a cross-validation. All forests of a stopped model have
  // the same draws; its propensity model and the statistics of its cross-validation are complete.
  BuildKind kind() const;
  bool is_extended() const;  // whether it is BuildKind::extended
  BartModel model() const;
  ExtendedModel extended_model() const;
  Multiclass multiclass_model() const;
  WrapperModel wrapper_model() const;
  BcfModel bcf_model() const;
  Results stats() const;  // of the cross-validation, as the member stats of what the function that waits returns; empty for the other builds

  // Gives every build of the program up and waits for their threads. For a library that is unloaded before the program ends (a MATLAB MEX file); the end of the program
  // does it by itself
  static void end_all();

  struct State;

 private:
  explicit ModelBuild(std::shared_ptr<State> state) : state_(std::move(state)) {}
  std::shared_ptr<State> state_;
};

}  // namespace bart

#endif
