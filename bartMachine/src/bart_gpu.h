#ifndef BARTMACHINE_GPU_H
#define BARTMACHINE_GPU_H

#include "bart_core.h"

#include "bart_forest.h"

namespace bart {

// Prediction on a GPU, off by default. It needs the library built from gpu/ in the repository, which is looked for only when a GPU is asked for:
//   BARTMACHINE_GPU          off (the default), auto (the first of NVIDIA, AMD, Apple and Intel that is there, but not one that is part of an Intel processor), nvidia, amd, apple or intel
//   BARTMACHINE_GPU_LIBRARY  the path of the library; without it the system looks for libbartmachine_gpu.so (.dylib, bartmachine_gpu.dll)
// Whatever is missing or fails, the CPU does the work instead, and gpu_status() says why.

struct GpuDevice {
  std::string name, vendor, backend;
  bool has_double = false, integrated = false;
  double memory = 0;  // bytes
};
// All GPUs that the library finds, best first; empty without the library
std::vector<GpuDevice> gpu_devices();

// Chooses as BARTMACHINE_GPU does, for this process, and forgets earlier failures; "" goes back to the variable. False for an unknown choice.
bool use_gpu(const std::string& choice);
// The GPU that was used last, or why it was the CPU; before the first use, what would be used. One line for people to read
std::string gpu_status();
// Whether one is asked for, and there are enough rows for it to be worth preparing the data
bool gpu_may_help(int num_rows);
// From how many trees times rows on the GPU is used; negative: the default. For tests and measurements
void set_gpu_least_work(std::int64_t trees_times_rows);

// Predictions made while one of these exists on the thread are the CPU's: for what a seeded fit depends on, as the GPU's may differ in the last bits
class CpuOnly {
 public:
  CpuOnly();
  ~CpuOnly();
  CpuOnly(const CpuOnly&) = delete;
  CpuOnly& operator=(const CpuOnly&) = delete;
};

// What predict() and credible_intervals() compute, on the GPU. False: not done, so the caller must do it on the CPU and write all results again.
// Draws and regression's results from a GPU with double precision are those of the CPU bit for bit; on others the trees are summed in float.
bool gpu_predict(const ForestView& forest, const ResponseScale& scale, const double* x, int n, int num_threads, double* draws, double* mean);
bool gpu_credible_intervals(const ForestView& forest, const ResponseScale& scale, const double* x, int n, double coverage, int num_threads,
                            double* intervals);

// The rest needs a GPU with double precision, and agrees with the CPU to rounding (about 1e-9 for the quantiles of prediction intervals, else about 1e-13).
// The exact intervals of prediction_intervals()
bool gpu_prediction_intervals(const ForestView& forest, const ResponseScale& scale, const double* x, int n, const double* sigsqs, double coverage, int num_threads,
                              double* intervals);

// A multiclass probit model, as multinomial_probabilities() has it
struct ProbitClasses {
  const std::vector<ForestView>& forests;
  int num_classes;
  const int* column_class;           // where the probabilities of each class go
  double below, above, step;         // the grid of the integral
  int num_normals;
  const std::vector<double>& normals;  // of every sample; empty: independent utilities
};
bool gpu_class_probabilities(const ProbitClasses& classes, const double* x, int n, int num_threads, double* draws, double* mean);
// out: values x samples x classes, the averages over the rows with the column set to each value
bool gpu_class_partial_dependence(const ProbitClasses& classes, const double* x, int n, int column, const std::vector<double>& values, int num_threads, double* out);

// What the summaries of an effect need: draws (n x samples) of the response at the rows of x_1 less that at those of x_0, their summaries, and those of the two responses
struct EffectSummaries {
  double *draws, *mean, *sd, *lower, *upper, *mean_0, *sd_0, *mean_1, *sd_1;
};
bool gpu_effects(const ForestView& forest, const ResponseScale& scale, const double* x_0, const double* x_1, int n, double coverage, int num_threads, const EffectSummaries& out);

// weights: n_star x n: for every pair of rows, the sum over these trees of counts / (the rows of x in the leaf) if both are in one leaf, as projection_weights() adds them
bool gpu_leaf_weights(const ForestView& forest, const double* x, int n, const double* x_star, int n_star, const std::vector<int>& trees, const std::vector<double>& counts,
                      int num_threads, double* weights);

}  // namespace bart

#endif
