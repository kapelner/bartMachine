#include "bart_core.h"
#include "bart_model.h"
#include "bart_parallel.h"

#include <algorithm>
#include <atomic>
#include <chrono>

namespace bart {

void run_jobs(int num_jobs, int num_threads, const std::string& noun,
              const std::function<std::unique_ptr<Job>(int)>& make_job,
              const std::function<void(const std::vector<int>&)>& between_slices, int jobs_per_thing) {
  struct Worker {
    std::unique_ptr<Job> job;
    int index = -1;
    int failed_job = -1;
    std::string error;
  };
  using Clock = std::chrono::steady_clock;
  const int num_workers = std::max(1, std::min(num_threads, num_jobs));
  std::vector<Worker> workers(num_workers);
  std::vector<int> progress(num_jobs, -1);
  std::atomic<int> next_job{0}, num_done{0};

  while (num_done.load() < num_jobs) {
    const Clock::time_point deadline = Clock::now() + SLICE;
    const auto run_until_deadline = [&](int w) {
      Worker& worker = workers[w];
      try {  // caught here to name the job that failed
        while (worker.failed_job < 0 && Clock::now() < deadline) {
          if (!worker.job) {
            const int index = next_job.fetch_add(1);
            if (index >= num_jobs) {
              break;
            }
            worker.index = index;
            worker.job = make_job(index);
          }
          const bool more = worker.job->advance();
          progress[worker.index] = worker.job->progress();
          if (!more) {
            worker.job.reset();
            num_done.fetch_add(1);
          }
        }
      } catch (const std::bad_alloc&) {
        worker.failed_job = worker.index;
        worker.error = "out of memory";
      } catch (const std::exception& e) {
        worker.failed_job = worker.index;
        worker.error = e.what();
      }
    };
    parallel_blocks(num_workers, num_workers, [&]() { return run_until_deadline; });
    const Worker* failed = nullptr;
    for (const Worker& worker : workers) {
      if (worker.failed_job >= 0 && (failed == nullptr || worker.failed_job < failed->failed_job)) {
        failed = &worker;
      }
    }
    if (failed != nullptr) {
      throw std::runtime_error(noun + " " + std::to_string(failed->failed_job / jobs_per_thing + 1) + " of " +
                               std::to_string(num_jobs / jobs_per_thing) +
                               " failed: " + failed->error);
    }
    if (between_slices) {
      between_slices(progress);
    }
  }
}

}  // namespace bart
