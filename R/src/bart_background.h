#ifndef BARTMACHINE_BACKGROUND_H
#define BARTMACHINE_BACKGROUND_H

#include "bart_core.h"

#include <atomic>
#include <chrono>
#include <exception>
#include <functional>
#include <memory>
#include <mutex>
#include <new>
#include <string>
#include <thread>
#include <vector>
#ifndef _WIN32
#include <unistd.h>
#endif

namespace bart {

// Work on a thread of its own, which the caller can watch and stop (R's wait = FALSE). It is in a header, which only R's layer and that of the
// other languages (bindings/cpp/bart.cpp, unless there are no threads) include, so that the engine itself starts no threads but OpenMP's: some of the platforms that the other languages run on have none. The work must not use R.
class Background {
 public:
  // report is to be called between slices of the work, with the progress of its parts; stop: whether to end early
  using Report = std::function<void(const std::vector<int>&)>;
  using Work = std::function<void(const std::atomic<bool>& stop, const Report& report)>;

  struct Status {
    bool running = false;
    std::vector<int> progress;  // as of the last report
    std::string error;          // why the work failed; empty: it did not
    double seconds = 0;         // since it started, or that it took
  };

  explicit Background(Work work) : started_(Clock::now()), ended_(started_) {
    thread_ = std::make_unique<std::thread>([this, work = std::move(work)] {
      std::string error;
      try {
        work(stop_, [this](const std::vector<int>& progress) { report(progress); });
      } catch (const std::bad_alloc&) {
        error = "out of memory";
      } catch (const std::exception& e) {
        error = e.what();
      } catch (...) {
        error = "unknown error";
      }
      const std::lock_guard<std::mutex> lock(mutex_);
      error_ = error;
      ended_ = Clock::now();
      running_ = false;
    });
  }
  Background(const Background&) = delete;
  Background& operator=(const Background&) = delete;

  // Gives the work up at its next report and waits for that
  ~Background() {
    if (elsewhere()) {
      static_cast<void>(thread_.release());  // the thread exists in the parent only, so nobody can wait for it here
      return;
    }
    given_up_.store(true);
    stop_.store(true);
    if (thread_->joinable()) {
      thread_->join();
    }
  }

  // Asks the work to end early, and returns at once
  void stop() { stop_.store(true); }

  Status status() const {
    if (elsewhere()) {
      throw std::runtime_error("this model is built by another process (the one that this one was forked from), which alone can use it");
    }
    const std::lock_guard<std::mutex> lock(mutex_);
    return {running_, progress_, error_, std::chrono::duration<double>((running_ ? Clock::now() : ended_) - started_).count()};
  }

 private:
  using Clock = std::chrono::steady_clock;

  void report(const std::vector<int>& progress) {
    if (given_up_.load()) {
      throw std::runtime_error("given up");
    }
    const std::lock_guard<std::mutex> lock(mutex_);
    progress_ = progress;
  }

  // Whether this is a fork (as by R's parallel::mclapply) of the process that runs the work
#ifdef _WIN32
  bool elsewhere() const { return false; }
#else
  bool elsewhere() const { return getpid() != process_; }
  const pid_t process_ = getpid();
#endif

  const Clock::time_point started_;
  Clock::time_point ended_;
  std::atomic<bool> stop_{false}, given_up_{false};
  mutable std::mutex mutex_;  // of all that follows
  bool running_ = true;
  std::vector<int> progress_;
  std::string error_;
  std::unique_ptr<std::thread> thread_;  // the last member: it uses the others
};

}  // namespace bart

#endif
