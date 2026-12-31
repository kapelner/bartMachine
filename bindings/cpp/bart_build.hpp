#ifndef BART_BUILD_HPP
#define BART_BUILD_HPP

#include "bart_extended_models.hpp"

#include <cstdint>
#include <memory>
#include <string>

// Models that are built in the background (R's wait = FALSE, bart_machine_progress(), bart_machine_stop() and bart_machine_wait()), for the bindings
namespace bart {

// A model that a thread of its own builds. What starts one copies all that it is given and checks it (a wrong argument throws there), so nothing of the caller's is
// used once it returned, and the thread calls nothing of the caller's. With the options' seed the model is that of BartModel::fit() or ExtendedModel::fit(). An object is a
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

  // R's bart_machine_progress(), an array for each of its parts: iterations (of every chain, burn-in included), num_iterations (that each will do), num_samples_completed,
  // progress (the share of the iterations), done, stopped, time_elapsed_in_min and time_remaining_estimate (NaN before the first iteration, after a stop and
  // when done). Two more: num_samples (asked for) and failed (1 if the build ended by an error, which model() throws). Later versions may add arrays.
  Results progress() const;
  // What R prints of such a progress; whole: with the line of print() that says what this is
  static std::string text(const Results& progress, bool whole);
  // R's bart_machine_stop(): asks the chains to end early and returns at once; whether there was something to stop. stop_text(): what R prints then
  bool stop() const;
  static const char* stop_text(bool was_running);
  // Waits for the end, but not longer than this many seconds (negative: as long as it takes); whether the end has come. Asks set_interrupt_check()'s function meanwhile
  // and throws Interrupted if it says so, which ends the waiting and not the build.
  bool wait(double seconds) const;

  // The model of a build that is done, the same one every time; throws std::runtime_error if it is not done, if it failed, and if it was stopped before the burn-in was over
  bool is_extended() const;  // which of the two it is
  BartModel model() const;
  ExtendedModel extended_model() const;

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
