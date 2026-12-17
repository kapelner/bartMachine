// Arbitrary arrays as a model's trees, as a damaged or hostile file can hold (they reach the engine through readRDS and
// bart_machine_import): the validation must refuse whatever the other functions cannot handle.
#include "bart_core.h"

#include "bart_forest.h"
#include "fuzz_input.h"

#include <algorithm>
#include <cmath>

extern "C" int LLVMFuzzerTestOneInput(const std::uint8_t* data, std::size_t size) {
  FuzzedDataProvider in(data, size);
  const int num_samples = in.ConsumeIntegralInRange<int>(0, 3), num_trees = in.ConsumeIntegralInRange<int>(0, 3);
  const int p = in.ConsumeIntegralInRange<int>(0, 4), n = in.ConsumeIntegralInRange<int>(1, 70);
  const bool plausible = in.ConsumeIntegralInRange<int>(0, 3) > 0;
  std::vector<int> tree_start{plausible ? 0 : in.ConsumeIntegralInRange<int>(-1, 1)}, split_attribute, left_child;
  std::vector<double> value;
  std::vector<unsigned char> missing_right;
  for (int k = 0; k < num_samples * num_trees; k++) {
    const int nodes = in.ConsumeIntegralInRange<int>(plausible ? 1 : 0, 12);
    for (int i = 0, next = 1; i < nodes; i++) {
      const bool split = plausible ? next + 2 <= nodes && in.ConsumeBool() : in.ConsumeBool();
      split_attribute.push_back(split ? in.ConsumeIntegralInRange<int>(0, plausible && p > 0 ? p - 1 : 5) : -1);
      left_child.push_back(plausible ? (split ? next : -1) : in.ConsumeIntegralInRange<int>(-2, 13));
      next += split && plausible ? 2 : 0;
      value.push_back(any_number(in));
      missing_right.push_back(in.ConsumeBool());
    }
    tree_start.push_back(plausible ? static_cast<int>(value.size()) : in.ConsumeIntegralInRange<int>(-1, 40));
  }
  if (in.ConsumeIntegralInRange<int>(0, 7) == 0) {
    tree_start.push_back(0);
  }
  const bart::ForestView view = {num_samples, num_trees, p, tree_start.data(), split_attribute.data(), value.data(), left_child.data(), missing_right.data()};
  try {
    view.validate(value.size(), tree_start.size());
  } catch (const std::invalid_argument&) {
    return 0;
  }
  std::vector<double> x(static_cast<std::size_t>(n) * p);
  for (double& v : x) {
    v = any_number(in);
  }
  bart::ResponseScale scale;
  scale.classification = in.ConsumeBool();
  const std::size_t total = static_cast<std::size_t>(num_samples) * n;
  std::vector<double> draws(total), mean(n);
  bart::predict(view, scale, x.data(), n, 1, draws.data(), mean.data());
  // evaluated as for a great many records, with ranks instead of split values, the results are the same
  const bart::ForestEvaluator ranked(view, scale, 1e9);
  bart::ForestEvaluator::Buffers buffers;
  std::vector<double> ranked_draws(total), ranked_mean(n);
  for (int first = 0; first < n && num_samples > 0; first += bart::BLOCK) {
    ranked.evaluate(x.data() + first, n, std::min(bart::BLOCK, n - first), buffers, ranked_draws.data() + first, n, ranked_mean.data() + first);
  }
  const auto same = [](double a, double b) { return a == b || (std::isnan(a) && std::isnan(b)); };
  for (std::size_t i = 0; i < total; i++) {
    require(same(draws[i], ranked_draws[i]), "ranks give the same predictions");
  }
  std::vector<int> leaf(n), counts(static_cast<std::size_t>(num_samples) * p), pairs(static_cast<std::size_t>(p) * p),
      depths(static_cast<std::size_t>(num_samples) * num_trees), nodes(depths.size());
  for (int k = 0; k < view.num_total_trees(); k++) {
    bart::find_leaves(view, k, x.data(), n, leaf.data());
    for (int l : leaf) {
      require(l >= 0 && l < tree_start[k + 1] - tree_start[k] && split_attribute[tree_start[k] + l] < 0, "every row reaches a leaf");
    }
  }
  bart::count_splits(view, true, counts.data());
  bart::count_interactions(view, pairs.data());
  bart::tree_shapes(view, depths.data(), nodes.data());
  for (double v : draws) {
    require(!scale.classification || std::isnan(v) || (v > 0 && v < 1), "probabilities are between 0 and 1");
  }
  return 0;
}
