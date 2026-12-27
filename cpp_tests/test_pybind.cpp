// A minimal Python module made with pybind11 directly on the C++ interface (bindings/cpp/bart.hpp), to test that it can be bound that way. It
// is a start for the Python package planned under 2.5.0, not that package.
#include "bart.hpp"

#include <pybind11/functional.h>
#include <pybind11/numpy.h>
#include <pybind11/pybind11.h>
#include <pybind11/stl.h>

namespace py = pybind11;

namespace {

using Array = py::array_t<double, py::array::f_style | py::array::forcecast>;  // a row-major array is transposed, a column-major one is used as it is

bart::Table table(const Array& x) {
  bart::Table t;
  t.num_rows = static_cast<int>(x.shape(0));
  for (py::ssize_t j = 0; j < x.shape(1); j++) {
    t.columns.push_back({"x" + std::to_string(j), x.data(0, j), nullptr, {}});
  }
  return t;
}

// Python's own answer to Ctrl+C: it sets a flag, which PyErr_CheckSignals turns into KeyboardInterrupt. That exception stays set while the
// engine winds down, and is thrown when the call is over.
class StopOnCtrlC {
 public:
  StopOnCtrlC() {
    bart::set_interrupt_check([] {
      const py::gil_scoped_acquire lock;
      return PyErr_CheckSignals() == 0;
    });
  }
  ~StopOnCtrlC() { bart::set_interrupt_check(nullptr); }
};

// Runs f without Python's lock
template <class F>
auto run(F f) -> decltype(f()) {
  const StopOnCtrlC stop;
  try {
    const py::gil_scoped_release release;
    return f();
  } catch (const bart::Interrupted&) {
    if (PyErr_Occurred()) {
      throw py::error_already_set();
    }
    throw;
  }
}

}  // namespace

PYBIND11_MODULE(bart_pybind_test, m) {
  py::register_exception<bart::Interrupted>(m, "Interrupted");
  py::class_<bart::BartModel>(m, "BartModel")
      .def(py::init([](const Array& x, const Array& y, int num_trees, int num_chains, int num_samples, int seed, int num_threads,
                       const std::function<bool(double)>& progress) {
             if (x.ndim() != 2 || y.ndim() != 1 || y.shape(0) != x.shape(0)) {
               throw std::invalid_argument("x must be a matrix and y a vector with an element per row of x");
             }
             bart::FitOptions options;
             options.num_trees = num_trees;
             options.num_chains = num_chains;
             options.num_samples = num_samples;
             options.has_seed = true;
             options.seed = seed;
             const bart::Table data = table(x);
             bart::ShareDone with_lock;
             if (progress) {
               with_lock = [&progress](double share) {
                 const py::gil_scoped_acquire lock;
                 return progress(share);
               };
             }
             const double* response = y.data();
             return run([&] { return bart::BartModel::fit(data, response, options, num_threads, with_lock); });
           }),
           py::arg("x"), py::arg("y"), py::arg("num_trees") = 50, py::arg("num_chains") = 0, py::arg("num_samples") = 1000, py::arg("seed") = 1, py::arg("num_threads") = 1,
           py::arg("progress") = std::function<bool(double)>())
      .def("predict",
           [](const bart::BartModel& model, const Array& x, int num_threads) {
             py::array_t<double> out(x.shape(0));
             const bart::Table data = table(x);
             double* mean = out.mutable_data();
             run([&] { model.predict(data, num_threads, mean); });  // into NumPy's memory
             return out;
           },
           py::arg("x"), py::arg("num_threads") = 1)
      .def_property_readonly("sigsqs", [](const py::object& self) {  // a view of the model's memory
        const auto& model = self.cast<const bart::BartModel&>();
        return py::array_t<double>(model.sigsqs().size(), model.sigsqs().data(), self);
      })
      .def(py::pickle(
          [](const bart::BartModel& model) {
            const std::vector<unsigned char> bytes = model.serialize();
            return py::bytes(reinterpret_cast<const char*>(bytes.data()), bytes.size());
          },
          [](const py::bytes& state) {
            const std::string bytes = state;
            return bart::BartModel::deserialize(reinterpret_cast<const unsigned char*>(bytes.data()), bytes.size());
          }));
}
