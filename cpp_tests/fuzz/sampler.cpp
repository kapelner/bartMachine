// Small arbitrary data and settings: the sampler must refuse them with an exception or run, and then keep its state
// right after every iteration (chain_inspector.h) and give finite results.
#include "bart_core.h"

#include "../chain_inspector.h"
#include "fuzz_input.h"

extern "C" int LLVMFuzzerTestOneInput(const std::uint8_t* data, std::size_t size) {
  FuzzedDataProvider in(data, size);
  const int n = in.ConsumeIntegralInRange<int>(1, 24), p = in.ConsumeIntegralInRange<int>(1, 4);
  bart::Settings s;
  s.classification = in.ConsumeBool();
  s.num_trees = in.ConsumeIntegralInRange<int>(1, 4);
  s.num_burn_in = in.ConsumeIntegralInRange<int>(0, 3);
  s.thin = in.ConsumeIntegralInRange<int>(1, 3);
  s.num_cuts = in.ConsumeBool() ? 0 : in.ConsumeIntegralInRange<int>(1, 9);
  s.alpha = in.ConsumeFloatingPointInRange<double>(0.01, 0.999);
  s.beta = in.ConsumeFloatingPointInRange<double>(0, 3);
  s.k = in.ConsumeFloatingPointInRange<double>(0.01, 100);
  s.nu = in.ConsumeFloatingPointInRange<double>(0.1, 50);
  s.chisq_quantile = in.ConsumeFloatingPointInRange<double>(1e-6, 60);
  s.sample_var_y = in.ConsumeBool() ? bart::NaN : in.ConsumeFloatingPointInRange<double>(0, 1);
  s.prob_grow = in.ConsumeFloatingPointInRange<double>(0.01, 0.49);
  s.prob_prune = in.ConsumeFloatingPointInRange<double>(0.01, 0.49);
  s.dispersed_starts = in.ConsumeBool();
  s.cache_splits = in.ConsumeBool();
  s.change_any_node = in.ConsumeBool();
  s.sample_k = in.ConsumeBool();
  s.sparse = in.ConsumeBool();
  s.num_warm_start = in.ConsumeIntegralInRange(0, 3);
  if (in.ConsumeBool()) {
    for (int j = 0; j < p; j++) {
      s.cov_split_prior.push_back(in.ConsumeFloatingPointInRange<double>(1e-3, 1e3));
    }
  }
  for (int g = in.ConsumeIntegralInRange<int>(0, 3); g > 0; g--) {
    std::vector<int> group;
    for (int i = in.ConsumeIntegralInRange<int>(0, 3); i > 0; i--) {
      group.push_back(in.ConsumeIntegralInRange<int>(0, p));  // p is no predictor
    }
    s.interaction_groups.push_back(group);
  }
  const bool special_response = in.ConsumeIntegralInRange<int>(0, 7) == 0;
  const std::uint32_t seed = in.ConsumeIntegral<std::uint32_t>();
  std::vector<double> y(n), x(static_cast<std::size_t>(n) * p);
  for (double& v : y) {
    v = special_response ? any_number(in) : s.classification ? (in.ConsumeBool() ? 1 : 0) : finite_number(in);
  }
  for (double& v : x) {
    v = any_number(in);
  }
  const int kept = 12, iterations = s.num_burn_in + s.thin * kept;
  try {
    auto response = std::make_shared<const bart::Response>(y, s);
    bart::Chain chain(std::make_shared<const bart::Predictors>(x, n, p), response, s, iterations, kept, bart::Rng(seed));
    chain.accumulate_in_sample();
    if (in.remaining_bytes() > 0 && in.ConsumeBool()) {  // from arbitrary trees, some of them damaged
      bart::ChainStart start;
      start.scale = response->scale;
      start.sigsq = any_number(in);
      start.k = any_number(in);
      any_number(in);  // not used: the inputs of the corpus have a number here
      for (int m = 0; m < s.num_trees; m++) {
        int nodes = 1;
        for (int i = 0; i < nodes; i++) {
          const bool split = nodes < 15 && in.ConsumeBool();
          start.trees.split_attribute.push_back(split ? in.ConsumeIntegralInRange<int>(0, in.ConsumeIntegralInRange<int>(0, 15) == 0 ? p : p - 1) : -1);
          start.trees.value.push_back(split ? any_number(in) : finite_number(in) / 1e6);
          start.trees.left_child.push_back(split ? nodes : -1);
          start.trees.missing_right.push_back(in.ConsumeBool());
          nodes += split ? 2 : 0;
        }
        start.trees.tree_start.push_back(static_cast<int>(start.trees.value.size()));
      }
      chain.start_from(start);
    }
    bool more = true;
    while (more) {
      more = chain.iterate();
      const std::string wrong = bart::ChainInspector::check(chain);
      require(wrong.empty(), wrong.c_str());
    }
    for (double v : chain.in_sample_sum_hi()) {
      require(std::isfinite(v), "finite fits");
    }
  } catch (const std::invalid_argument&) {
    // refused
  }
  return 0;
}
