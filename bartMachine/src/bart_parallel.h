#ifndef BARTMACHINE_PARALLEL_H
#define BARTMACHINE_PARALLEL_H

#include "bart_core.h"

#include <algorithm>
#include <atomic>
#include <exception>

namespace bart {

// The only place of the package that uses OpenMP (checked by scripts/check_cpp_safety.py), so that its rules are kept in
// one place: no exception may leave a parallel region (the process would end), nothing in a region may call R, and what
// is computed must not depend on which thread does it.
//
// Does blocks 0, ..., num_blocks - 1 on up to num_threads threads. make_worker() is called once on every thread and
// returns a function of the block number, which can own buffers that the thread uses again for all its blocks. The
// first exception is thrown again here, on the calling thread, after all threads have stopped. One thread does not
// touch OpenMP at all, which keeps models built in forked R processes (parallel::mclapply) safe.
template <class MakeWorker>
void parallel_blocks(int num_blocks, int num_threads, MakeWorker make_worker) {
  num_threads = std::max(1, std::min(num_threads, num_blocks));
  if (num_threads == 1) {
    auto work = make_worker();
    for (int b = 0; b < num_blocks; b++) {
      work(b);
    }
    return;
  }
  std::atomic<int> next{0};
  std::atomic<bool> failed{false};
  std::vector<std::exception_ptr> errors(num_threads);
#ifdef _OPENMP
#pragma omp parallel for num_threads(num_threads) schedule(static, 1)
#endif
  for (int t = 0; t < num_threads; t++) {
    try {
      auto work = make_worker();
      for (int b = next.fetch_add(1); b < num_blocks && !failed.load(); b = next.fetch_add(1)) {
        work(b);
      }
    } catch (...) {
      errors[t] = std::current_exception();
      failed.store(true);
    }
  }
  for (const std::exception_ptr& error : errors) {
    if (error) {
      std::rethrow_exception(error);
    }
  }
}

}  // namespace bart

#endif
