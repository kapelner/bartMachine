// What the library exports: the GPUs of all vendors that AdaptiveCpp finds, and the C interface of bart_gpu_api.h.
#include <pcuda.hpp>

#include "hipSYCL/runtime/device_id.hpp"
#include "hipSYCL/runtime/hardware.hpp"
#include "hipSYCL/runtime/pcuda/pcuda_device_topology.hpp"
#include "hipSYCL/runtime/pcuda/pcuda_runtime.hpp"

#include "device.h"

#include <algorithm>
#include <cctype>
#include <cstdlib>
#include <cstring>
#include <memory>
#include <stdexcept>
#include <vector>

#ifdef _WIN32
#define BART_EXPORT extern "C" __declspec(dllexport)
#else
#define BART_EXPORT extern "C" __attribute__((visibility("default")))
#endif

namespace {

namespace rt = hipsycl::rt;

thread_local std::string error;

// Runs f and returns 0, or 1 with the message of what it threw
template <class F>
int32_t guarded(F f) noexcept {
  try {
    error.clear();
    pcudaGetLastError();  // forgets an error of an earlier call
    f();
    return 0;
  } catch (const std::exception& e) {
    error = e.what();
  } catch (...) {
    error = "unknown error";
  }
  return 1;
}

struct Found {
  int backend, platform, device;
  bart_gpu_device is;
};

const char* name_of(rt::backend_id id) {
  switch (id) {
    case rt::backend_id::cuda: return "cuda";
    case rt::backend_id::hip: return "hip";
    case rt::backend_id::metal: return "metal";
    case rt::backend_id::level_zero: return "level_zero";
    case rt::backend_id::ocl: return "opencl";
    case rt::backend_id::vk: return "vulkan";
    default: return "cpu";
  }
}

// Through CUDA, HIP and Metal it is known; OpenCL, Level Zero and Vulkan have GPUs of several vendors, which say their names
const char* vendor_of(rt::backend_id id, std::string says) {
  std::transform(says.begin(), says.end(), says.begin(), [](unsigned char c) { return std::tolower(c); });
  const auto has = [&](const char* s) { return says.find(s) != std::string::npos; };
  if (id == rt::backend_id::cuda || has("nvidia")) return "nvidia";
  if (id == rt::backend_id::hip || has("advanced micro") || has("amd") || has("radeon")) return "amd";
  if (id == rt::backend_id::metal || has("apple")) return "apple";
  if (has("intel")) return "intel";
  return "other";
}

// OpenCL no longer says whether a GPU is part of the processor. Intel's cards are named Arc A770, Arc B580, Arc Pro or Data Center GPU; those of its processors
// UHD, Iris, Graphics or Arc with a number first (Arc 140V).
bool is_intel_card(const std::string& name) {
  for (const char* s : {"Arc(TM) A", "Arc(TM) B", "Arc(TM) Pro", "Arc A", "Arc B", "Arc Pro", "Data Center"}) {
    if (name.find(s) != std::string::npos) {
      return true;
    }
  }
  return false;
}

void copy_name(const std::string& from, char* to, std::size_t size) {
  const std::size_t n = std::min(from.size(), size - 1);
  std::memcpy(to, from.data(), n);
  to[n] = 0;
}

std::vector<Found> find_devices() {
  std::vector<Found> out;
  for (const auto& backend : rt::pcuda::pcuda_application::get().pcuda_rt().get_topology().all_backends()) {
    if (backend.id == rt::backend_id::omp) {
      continue;
    }
    for (std::size_t p = 0; p < backend.platforms.size(); p++) {
      for (std::size_t d = 0; d < backend.platforms[p].devices.size(); d++) {  // pcudaSetDeviceExt takes these positions; pcuda_device_id counts from 1
        const auto& device = backend.platforms[p].devices[d];
        if (!device.dev->is_gpu()) {
          continue;
        }
        Found f{backend.pcuda_backend_index, static_cast<int>(p), static_cast<int>(d), {}};
        const std::string name = device.dev->get_device_name();
        copy_name(name, f.is.name, sizeof f.is.name);
        copy_name(vendor_of(backend.id, device.dev->get_vendor_name() + " " + name), f.is.vendor, sizeof f.is.vendor);
        copy_name(name_of(backend.id), f.is.backend, sizeof f.is.backend);
        f.is.has_double = device.dev->has(rt::device_support_aspect::fp64) ? 1 : 0;
        f.is.integrated = std::strcmp(f.is.vendor, "intel") == 0 && !is_intel_card(name) ? 1 : 0;
        f.is.memory = static_cast<int64_t>(device.dev->get_property(rt::device_uint_property::global_mem_size));
        out.push_back(f);
      }
    }
  }
  return out;
}

const std::vector<Found>& devices() {
  static const std::vector<Found> all = find_devices();
  return all;
}

struct Opened {
  const Found* on;
  std::unique_ptr<bart_gpu::Session> session;
};

void select(const Found& f) {
  if (pcudaSetDeviceExt(f.backend, f.platform, f.device) != pcudaSuccess) {
    pcudaGetLastError();
    throw std::runtime_error("the GPU cannot be selected");
  }
}

bart_gpu::Session& session_of(void* s) {
  const Opened& opened = *static_cast<Opened*>(s);
  select(*opened.on);
  return *opened.session;
}

int32_t num_devices() {
  int32_t n = 0;
  return guarded([&] { n = static_cast<int32_t>(devices().size()); }) == 0 ? n : 0;
}

int32_t device(int32_t i, bart_gpu_device* out) {
  return guarded([&] { *out = devices().at(i).is; });
}

void* open(int32_t i, const bart_gpu_forest* forest, int32_t max_rows) {
  Opened* out = nullptr;
  guarded([&] {
    auto opened = std::make_unique<Opened>();
    opened->on = &devices().at(i);
    select(*opened->on);
    opened->session.reset((opened->on->is.has_double ? bart_gpu::new_session_double : bart_gpu::new_session_float)(*forest, max_rows));
    out = opened.release();
  });
  return out;
}

void close(void* s) {
  guarded([&] {
    const std::unique_ptr<Opened> opened(static_cast<Opened*>(s));
    select(*opened->on);
  });
}

int32_t tree_sums(void* s, const int32_t* codes, int32_t n, double* sums) {
  return guarded([&] { session_of(s).tree_sums(codes, n, sums); });
}

int32_t mean_probabilities(void* s, const int32_t* codes, int32_t n, double* means) {
  return guarded([&] { session_of(s).mean_probabilities(codes, n, means); });
}

int32_t order_statistics(void* s, const int32_t* codes, int32_t n, const int32_t* at, double* out) {
  return guarded([&] { session_of(s).order_statistics(codes, n, at, out); });
}

int32_t set_normals(void* s, const double* normals, int64_t size) {
  return guarded([&] { session_of(s).set_normals(normals, size); });
}

int32_t class_probabilities(void* s, const int32_t* codes, int32_t n, const bart_gpu_classes* classes, double* means, double* draws, double* sums) {
  return guarded([&] { session_of(s).class_probabilities(codes, n, *classes, means, draws, sums); });
}

int32_t prediction_intervals(void* s, const int32_t* codes, int32_t n, const bart_gpu_response* response, const double* precisions, const double* p, const double* start,
                             double* ends) {
  return guarded([&] { session_of(s).prediction_intervals(codes, n, *response, precisions, p, start, ends); });
}

int32_t effects(void* s, const int32_t* codes_0, const int32_t* codes_1, int32_t n, const bart_gpu_response* response, const int32_t* at, double* draws, double* summaries) {
  return guarded([&] { session_of(s).effects(codes_0, codes_1, n, *response, at, draws, summaries); });
}

int32_t leaf_weights(void* s, const int32_t* codes, int32_t n, const int32_t* codes_star, int32_t n_star, const int32_t* trees, const double* counts, int32_t num_trees,
                     double* weights) {
  return guarded([&] { session_of(s).leaf_weights(codes, n, codes_star, n_star, trees, counts, num_trees, weights); });
}

const char* last_error() { return error.c_str(); }

const bart_gpu_api API{BART_GPU_API_VERSION, num_devices, device, open, close, tree_sums, mean_probabilities, order_statistics, last_error, set_normals,
                       class_probabilities, prediction_intervals, effects, leaf_weights};

}  // namespace

BART_EXPORT const bart_gpu_api* bart_gpu_get_api(void) { return &API; }
