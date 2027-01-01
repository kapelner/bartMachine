#include "bart_core.h"
#include "bart_model.h"
#include "bart_parallel.h"

#include <algorithm>
#include <atomic>
#include <chrono>
#include <new>

namespace bart {

void Job::end_at(int, int) { throw std::logic_error("this job cannot end early"); }

namespace {

// One thread's job, and why it failed
struct Worker {
  std::unique_ptr<Job> job;
  int index = -1;
  int failed_job = -1;
  std::string error;
};

// Throws the error of the first job that failed, if any
void throw_failure(const std::vector<Worker>& workers, const std::string& noun, int num_jobs, int jobs_per_thing) {
  const Worker* failed = nullptr;
  for (const Worker& worker : workers) {
    if (worker.failed_job >= 0 && (failed == nullptr || worker.failed_job < failed->failed_job)) {
      failed = &worker;
    }
  }
  if (failed != nullptr) {
    throw std::runtime_error(noun + " " + std::to_string(failed->failed_job / jobs_per_thing + 1) + " of " + std::to_string(num_jobs / jobs_per_thing) +
                             " failed: " + failed->error);
  }
}

}  // namespace

void run_jobs(int num_jobs, int num_threads, const std::string& noun,
              const std::function<std::unique_ptr<Job>(int)>& make_job,
              const std::function<void(const std::vector<int>&)>& between_slices, int jobs_per_thing) {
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
    throw_failure(workers, noun, num_jobs, jobs_per_thing);
    if (between_slices) {
      between_slices(progress);
    }
  }
}

void run_jobs_in_step(int num_jobs, int num_threads, const std::string& noun, const std::function<std::unique_ptr<Job>(int)>& make_job,
                      const std::function<void(const std::vector<int>&)>& between_slices, int jobs_per_thing) {
  using Clock = std::chrono::steady_clock;
  const int num_workers = std::max(1, std::min(num_threads, num_jobs));
  std::vector<Worker> workers(num_workers);        // index: the job that the thread works on, -1: none
  std::vector<std::unique_ptr<Job>> jobs(num_jobs);
  std::vector<unsigned char> done(num_jobs, 0);
  std::vector<int> progress(num_jobs, -1);
  std::atomic<int> next_job{0}, num_done{0};
  // the jobs go from one common progress to the next, a round, whose length follows the time that it takes: short, for the sake of between_slices, but long
  // enough that the threads seldom wait for each other
  int target = 1, step = 1;
  Clock::time_point start_of_round = Clock::now();
  while (num_done.load() < num_jobs) {
    const Clock::time_point deadline = Clock::now() + SLICE;
    const auto run_until_deadline = [&](int w) {
      Worker& worker = workers[w];
      try {  // caught here to name the job that failed
        while (worker.failed_job < 0 && Clock::now() < deadline) {
          if (worker.index < 0) {
            const int index = next_job.fetch_add(1);
            if (index >= num_jobs) {
              break;
            }
            if (done[index] || progress[index] >= target) {
              continue;
            }
            worker.index = index;
            if (!jobs[index]) {
              jobs[index] = make_job(index);
            }
          }
          const int j = worker.index;
          const bool more = jobs[j]->advance();
          progress[j] = jobs[j]->progress();
          if (!more) {
            jobs[j].reset();
            done[j] = 1;
            num_done.fetch_add(1);
          }
          if (!more || progress[j] >= target) {
            worker.index = -1;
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
    throw_failure(workers, noun, num_jobs, jobs_per_thing);
    bool round_is_over = next_job.load() >= num_jobs;
    for (const Worker& worker : workers) {
      round_is_over = round_is_over && worker.index < 0;
    }
    if (round_is_over) {
      const Clock::time_point now = Clock::now();
      const auto took = now - start_of_round;
      step = took < SLICE / 4 ? std::min(2 * step, 1 << 20) : took > SLICE ? std::max(1, step / 2) : step;
      target = *std::max_element(progress.begin(), progress.end()) + step;
      start_of_round = now;
      next_job.store(0);
    }
    if (between_slices) {
      between_slices(progress);
    }
  }
}

EarlyEnd run_chains(const ModelSpec& spec, int num_threads, const std::function<std::unique_ptr<Job>(int)>& make_chain,
                    const std::function<void(const std::vector<int>&)>& between_slices, const std::atomic<bool>* stop, bool several_forests) {
  EarlyEnd end;  // written between the slices only, when no chain runs
  bool stopping = false;
  // A chain that looks at every step whether it is to end early
  class ChainThatEnds : public Job {
   public:
    ChainThatEnds(std::unique_ptr<Job> chain, int c, const bool& stopping, const EarlyEnd& end) : chain_(std::move(chain)), c_(c), stopping_(stopping), end_(end) {}
    bool advance() override {
      if (stopping_ && !told_) {
        if (end_.ends[c_] == 0) {
          iterations_ = chain_->progress();
          chain_.reset();
          return false;
        }
        chain_->end_at(end_.ends[c_], end_.num_kept);
        told_ = true;
      }
      return chain_->advance();
    }
    int progress() const override { return chain_ ? chain_->progress() : iterations_; }

   private:
    std::unique_ptr<Job> chain_;
    const int c_;
    const bool& stopping_;
    const EarlyEnd& end_;
    bool told_ = false;
    int iterations_ = 0;
  };
  class NoChain : public Job {
    bool advance() override { return false; }
  };
  run_jobs(spec.num_chains, num_threads, "Gibbs chain",
           [&](int c) -> std::unique_ptr<Job> {
             if (stopping && end.ends[c] == 0) {
               return std::make_unique<NoChain>();
             }
             return std::make_unique<ChainThatEnds>(make_chain(c), c, stopping, end);
           },
           [&](const std::vector<int>& progress) {
             if (stop != nullptr && stop->load() && !stopping) {
               std::vector<int> iterations = progress;
               for (int& i : iterations) {
                 i += several_forests && i >= 0;
               }
               end = early_end(spec, iterations);
               stopping = true;
             }
             if (between_slices) {
               between_slices(progress);
             }
           });
  if (!stopping) {
    for (int c = 0; c < spec.num_chains; c++) {
      end.chains.push_back(c);
    }
    end.num_kept = spec.samples_per_chain();
    end.built = spec;
  }
  return end;
}

void tell_built(ModelSpec* built, const ModelSpec& asked_for, const EarlyEnd& end) {
  if (built != nullptr) {
    *built = asked_for;
    built->num_chains = end.built.num_chains;
    built->num_samples = end.built.num_samples;
  }
}

}  // namespace bart
