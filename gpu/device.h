// The parts of the library: kernels.h is compiled twice, with double and with float, as a device without double must never see the kernels with it.
#ifndef BARTMACHINE_GPU_DEVICE_H
#define BARTMACHINE_GPU_DEVICE_H

#include "bart_gpu_api.h"

#include <stdexcept>
#include <string>

namespace bart_gpu {

// A forest on a device. Every function throws std::runtime_error if the device fails. The thread's current device is the session's.
class Session {
 public:
  virtual ~Session() = default;
  virtual void tree_sums(const int32_t* codes, int num_rows, double* sums) = 0;
  virtual void mean_probabilities(const int32_t* codes, int num_rows, double* means) = 0;
  virtual void order_statistics(const int32_t* codes, int num_rows, const int32_t* at, double* out) = 0;
  // as in bart_gpu_api.h; only with double
  virtual void set_normals(const double*, int64_t) { no_double(); }
  virtual void class_probabilities(const int32_t*, int, const bart_gpu_classes&, double*, double*, double*) { no_double(); }
  virtual void prediction_intervals(const int32_t*, int, const bart_gpu_response&, const double*, const double*, const double*, double*) { no_double(); }
  virtual void effects(const int32_t*, const int32_t*, int, const bart_gpu_response&, const int32_t*, double*, double*) { no_double(); }
  virtual void leaf_weights(const int32_t*, int, const int32_t*, int, const int32_t*, const double*, int, double*) { no_double(); }

 private:
  [[noreturn]] static void no_double() { throw std::runtime_error("this GPU has no double precision"); }
};
Session* new_session_double(const bart_gpu_forest& forest, int max_rows);
Session* new_session_float(const bart_gpu_forest& forest, int max_rows);

}  // namespace bart_gpu

#endif
