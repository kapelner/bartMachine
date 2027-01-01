#ifndef BARTMACHINE_PARALLEL_H
#define BARTMACHINE_PARALLEL_H

#include "bart_core.h"

#include <algorithm>
#include <atomic>
#include <chrono>
#include <exception>
#ifndef _WIN32
#include <unistd.h>
#endif

namespace bart {

// Whether this process was forked after the engine was loaded, as by R's parallel::mclapply. The threads that OpenMP keeps for the
// next region do not exist in the child, and GCC's library would wait for them for ever.
#ifdef _WIN32
inline bool forked() { return false; }
#else
inline const pid_t LOADED_IN = getpid();
inline bool forked() { return getpid() != LOADED_IN; }
#endif

// The only place of the package that uses OpenMP (checked by scripts/check_cpp_safety.py), so that its rules are kept in
// one place: no exception may leave a parallel region (the process would end), nothing in a region may call R, and what
// is computed must not depend on which thread does it.

// What looks for an interrupt by the user (R's Ctrl+C). It belongs to the thread that set it, usually the one that the language runs on, and throws
// to stop the engine. The engine calls it about every SLICE, on that thread and outside of parallel regions.
using InterruptCheck = void (*)();
inline thread_local InterruptCheck interrupt_check = nullptr;
// Set on a thread while it works on a block: what a block calls must not look for interrupts
inline thread_local bool in_block = false;
constexpr std::chrono::milliseconds SLICE{100};

inline thread_local std::chrono::steady_clock::time_point last_interrupt_check{};

// For loops that do not run in parallel but can take long: every one of them calls this in each round, or in every 1024th if a round takes less
// than a microsecond. It reads the clock and asks at most once per SLICE. (scripts/check_interrupts.py knows which functions need it.)
inline void check_for_interrupt(bool now = false) {
  if (interrupt_check == nullptr || in_block) {
    return;
  }
  const auto time = std::chrono::steady_clock::now();
  if (now || time - last_interrupt_check >= SLICE) {
    last_interrupt_check = time;
    interrupt_check();
  }
}

// How many threads the engine works on when it is given num_threads: one if it was compiled without OpenMP. For what tells the user, not for settings
// that follow num_threads, as the number of chains does by default: the results must be the same with and without OpenMP.
inline int threads_in_use(int num_threads) {
#ifdef _OPENMP
  return std::max(1, num_threads);
#else
  static_cast<void>(num_threads);
  return 1;
#endif
}

// Does blocks 0, ..., num_blocks - 1 on up to num_threads threads. make_worker() is called on every thread, again after every look for an
// interrupt, and returns a function of the block number, which can own buffers that the thread uses again for its blocks. The
// first exception is thrown again here, on the calling thread, after all threads have stopped. One thread does not
// touch OpenMP at all, and a forked process uses one thread whatever num_threads says.
template <class MakeWorker>
void parallel_blocks(int num_blocks, int num_threads, MakeWorker make_worker) {
  using Clock = std::chrono::steady_clock;
  num_threads = forked() ? 1 : std::max(1, std::min(num_threads, num_blocks));
  const bool interruptible = interrupt_check != nullptr && !in_block;
  std::atomic<int> next{0};
  std::atomic<bool> failed{false};
  std::vector<std::exception_ptr> errors(num_threads);
  // the work of one thread until all blocks are taken or the slice of time is over
  const auto work_on_blocks = [&](int t) {
    const bool was_in_block = in_block;
    in_block = true;
    try {
      auto work = make_worker();
      // the slice starts when the buffers are there, and has one block at least: they can take longer than a slice, and the blocks would never be done
      const Clock::time_point end_of_slice = Clock::now() + SLICE;
      for (bool first = true; !failed.load() && (first || !interruptible || Clock::now() < end_of_slice); first = false) {
        const int b = next.fetch_add(1);
        if (b >= num_blocks) {
          break;
        }
        work(b);
      }
    } catch (...) {
      errors[t] = std::current_exception();
      failed.store(true);
    }
    in_block = was_in_block;
  };
  while (next.load() < num_blocks) {
    if (num_threads == 1) {
      work_on_blocks(0);
    } else {
#ifdef _OPENMP
#pragma omp parallel for num_threads(num_threads) schedule(static, 1)
#endif
      for (int t = 0; t < num_threads; t++) {
        work_on_blocks(t);
      }
    }
    for (const std::exception_ptr& error : errors) {
      if (error) {
        std::rethrow_exception(error);
      }
    }
    check_for_interrupt(true);
  }
}

}  // namespace bart

#endif
