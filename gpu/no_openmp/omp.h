// Stands in for OpenMP's header when AdaptiveCpp is built for the prebuilt GPU libraries (gpu/build_adaptivecpp.sh). AdaptiveCpp always has a part for the CPU,
// which bartMachine never uses. Without OpenMP that part runs on one thread, and the packages need no OpenMP library: LLVM's libomp ends the process when
// the program (Python with scikit-learn or PyTorch, ...) has loaded a copy of its own.
#ifndef BARTMACHINE_GPU_NO_OPENMP_H
#define BARTMACHINE_GPU_NO_OPENMP_H

#include <thread>

inline int omp_get_num_procs() {
  const unsigned int n = std::thread::hardware_concurrency();
  return n > 0 ? static_cast<int>(n) : 1;
}

#endif
