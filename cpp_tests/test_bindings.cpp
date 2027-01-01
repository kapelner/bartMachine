// The statistics and the number formatting of the bindings' own C++ files, against numbers from R 4.7.0 (shapiro.test(), signif() and format())
#include "bart_core.h"

#include "bart_plot.hpp"
#include "catch_amalgamated.hpp"

// for its helpers without external linkage, such as text_signif()
#include "../bindings/cpp/bart_wrapper_models.cpp"

#include <cmath>
#include <fstream>
#include <functional>
#include <limits>
#include <map>
#include <sstream>
#include <vector>

using bart::plot::shapiro_wilk;
using bart::plot::ShapiroWilk;

namespace {

std::vector<double> sample(int n, const std::function<double(int)>& f) {
  std::vector<double> x(n);
  for (int i = 0; i < n; i++) {
    x[i] = f(i + 1);
  }
  return x;
}
double curve(int i) { return std::pow(i, 1.5); }

void same_as_r(const std::vector<double>& x, double w, double p) {
  const ShapiroWilk test = shapiro_wilk(x);
  CAPTURE(x.size());
  CHECK_THAT(test.w, Catch::Matchers::WithinRel(w, 1e-10));
  CHECK_THAT(test.p_value, Catch::Matchers::WithinRel(p, 1e-10));
}

}  // namespace

TEST_CASE("the Shapiro-Wilk test gives the numbers of shapiro.test()") {
  struct Reference {
    int n;
    double curve_w, curve_p, heavy_w, heavy_p;
  };
  // (1:n)^1.5, and with t = (1:n - 0.5) / n - 0.5 the heavy-tailed t / (0.2501 - t^2)
  const Reference references[] = {
      {3, 0.99452417603677923, 0.85854338276221143, 1, 0.99999999999999334},
      {4, 0.98358312175230755, 0.92269609307282274, 0.99311560454408121, 0.9728419835467923},
      {5, 0.97473517564911172, 0.90468181363056777, 0.98131752844791609, 0.94154364274082891},
      {6, 0.96790223729839975, 0.8780581721410321, 0.96703748498291742, 0.87197578627994499},
      {7, 0.9625362650134146, 0.84017712375518927, 0.95174758432014017, 0.74557738294532616},
      {11, 0.9494908107657164, 0.63745302640260659, 0.89109390314425696, 0.14350898733738598},
      {12, 0.94747551165704824, 0.60042103474001141, 0.8769654203304158, 0.080151748815380688},
      {13, 0.94576124745859014, 0.53566400804561431, 0.86335587405133607, 0.042666134055331012},
      {50, 0.93178698973870877, 0.0064610884052196133, 0.58579964674693674, 1.2055974619680019e-10},
      {500, 0.92971317501873818, 1.4399233947093623e-14, 0.20988157921263895, 2.310354532990837e-41},
      {5000, 0.9297628701589804, 1.8846565931214754e-43, 0.088337694111787379, 1.1272444190908374e-93},
  };
  for (const Reference& r : references) {
    same_as_r(sample(r.n, curve), r.curve_w, r.curve_p);
    const auto heavy = [&r](int i) {
      const double t = (i - 0.5) / r.n - 0.5;
      return t / (0.2501 - t * t);
    };
    same_as_r(sample(r.n, heavy), r.heavy_w, r.heavy_p);
  }
  same_as_r({1, 1, 2, 2, 2, 3, 3, 3, 3, 4, 4, 9}, 0.76007301337804867, 0.003411544151504956);
  same_as_r({1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 1e4}, 0.34588407356339856, 2.2974262958939551e-08);
}

TEST_CASE("the p-value of three numbers keeps its digits when it is small") {
  // Exact values (60 digits, from W = 3 / (4 (1 - e + e^2)) for the numbers 0, e and 1). R's differ from them by up to 5e-15, a relative
  // 3e-10 for the first and 3e-8 for the second.
  CHECK_THAT(shapiro_wilk({0, 1e-5, 1}).p_value, Catch::Matchers::WithinRel(1.6539949561988073e-05, 1e-10));
  CHECK_THAT(shapiro_wilk({0, 1e-7, 1}).p_value, Catch::Matchers::WithinAbs(1.6539867689647103e-07, 1e-15));
}

TEST_CASE("the Shapiro-Wilk test does not depend on order, sign, location and scale") {
  const double w = 0.94576124745859014, p = 0.53566400804561431;
  std::vector<double> x = sample(13, curve);
  std::reverse(x.begin(), x.end());
  std::swap(x[2], x[9]);
  same_as_r(x, w, p);
  same_as_r(sample(13, [](int i) { return -curve(i); }), w, p);
  same_as_r(sample(13, [](int i) { return 1e-17 * curve(i); }), w, p);
  same_as_r(sample(13, [](int i) { return 1e300 * curve(i); }), w, p);
  same_as_r(sample(13, [](int i) { return 3.8e306 * (curve(i) - 23); }), w, p);  // the range overflows
  x.push_back(std::numeric_limits<double>::quiet_NaN());  // left out
  x.push_back(std::numeric_limits<double>::infinity());
  same_as_r(x, w, p);
}

TEST_CASE("the Shapiro-Wilk test refuses what it cannot test") {
  const double nan = std::numeric_limits<double>::quiet_NaN();
  CHECK_THROWS_WITH(shapiro_wilk({1, 2}), Catch::Matchers::ContainsSubstring("3 to 5000 numbers"));
  CHECK_THROWS_WITH(shapiro_wilk({1, 2, nan}), Catch::Matchers::ContainsSubstring("3 to 5000 numbers"));
  CHECK_THROWS_WITH(shapiro_wilk(sample(5001, curve)), Catch::Matchers::ContainsSubstring("3 to 5000 numbers"));
  CHECK_THROWS_WITH(shapiro_wilk({4, 4, 4, 4}), Catch::Matchers::ContainsSubstring("all the same"));
}

TEST_CASE("text_signif() rounds as signif()") {
  using bart::text_signif;
  CHECK(text_signif(1.23456, 4) == 1.235);
  CHECK(text_signif(-98765.4, 4) == -98770);
  CHECK(text_signif(3.14159, 1) == 3);
  CHECK(text_signif(9.99999, 4) == 10);
  CHECK(text_signif(1.23456789e-300, 4) == 1.235e-300);
  CHECK(text_signif(-1.23456789e300, 4) == -1.235e300);
  CHECK(text_signif(1.23456789e-307, 4) == 1.235e-307);
  // ties go to the even digit, also those that a double does not hold exactly
  CHECK(text_signif(12345, 4) == 12340);
  CHECK(text_signif(12355, 4) == 12360);
  CHECK(text_signif(1.2345, 4) == 1.234);
  CHECK(text_signif(100.35, 4) == 100.4);
  CHECK(text_signif(100.45, 4) == 100.4);
  CHECK(text_signif(0.00012345, 4) == 0.0001234);
  CHECK(text_signif(0.00012355, 4) == 0.0001236);
  CHECK(text_signif(9.9995, 4) == 10);
  // nothing to round
  CHECK(text_signif(0, 4) == 0);
  CHECK(std::isnan(text_signif(std::numeric_limits<double>::quiet_NaN(), 4)));
  CHECK(text_signif(-std::numeric_limits<double>::infinity(), 4) == -std::numeric_limits<double>::infinity());
}

TEST_CASE("text_format() writes numbers as format()") {
  using bart::INF;
  using bart::NaN;
  struct Reference {
    std::vector<double> x;
    int digits;
    std::vector<std::string> texts;
  };
  // format(x, digits = digits) of R 4.7.0
  const Reference references[] = {
      {{95}, 15, {"95"}},
      {{95}, 7, {"95"}},
      {{1e+05}, 7, {"1e+05"}},
      {{1e+05}, 1, {"1e+05"}},
      {{123456}, 7, {"123456"}},
      {{1e-05}, 7, {"1e-05"}},
      {{0.0001}, 7, {"1e-04"}},
      {{0.00012345}, 7, {"0.00012345"}},
      {{1e+15}, 7, {"1e+15"}},
      {{1e+15}, 15, {"1e+15"}},
      {{1e+16}, 15, {"1e+16"}},
      {{123456.7}, 7, {"123456.7"}},
      {{123456.7}, 4, {"123457"}},
      {{1234567.8}, 7, {"1234568"}},
      {{0.30000000000000004}, 15, {"0.3"}},
      {{0.3333333333333333}, 7, {"0.3333333"}},
      {{0.6666666666666666}, 1, {"0.7"}},
      {{9.9995}, 4, {"9.999"}},
      {{9.9996}, 4, {"10"}},
      {{99.99996}, 7, {"99.99996"}},
      {{0.99999999}, 7, {"1"}},
      {{99999.96}, 6, {"1e+05"}},
      {{0.15}, 1, {"0.1"}},
      {{0.25}, 1, {"0.2"}},
      {{2.5}, 1, {"2"}},
      {{-0.35}, 1, {"-0.3"}},
      {{100.35}, 4, {"100.3"}},
      {{-0.0}, 7, {"0"}},
      {{0}, 7, {"0"}},
      {{NaN}, 7, {"NaN"}},
      {{INF}, 7, {"Inf"}},
      {{-INF}, 7, {"-Inf"}},
      {{1.7976931348623157e+308}, 7, {"1.797693e+308"}},
      {{5e-324}, 7, {"4.940656e-324"}},
      {{2.2250738585072014e-308}, 15, {"2.2250738585072e-308"}},
      {{1e+100}, 7, {"1e+100"}},
      {{1e-100}, 4, {"1e-100"}},
      {{-1e-15}, 7, {"-1e-15"}},
      {{1, 1e+01, 1e+02}, 7, {"  1", " 10", "100"}},
      {{1.5, NaN, -INF}, 7, {" 1.5", " NaN", "-Inf"}},
      {{NaN, INF}, 4, {"NaN", "Inf"}},
      {{1e-10, 1}, 7, {"1e-10", "1e+00"}},
      {{1e+10, 1}, 7, {"1e+10", "1e+00"}},
      {{123456, 0.001}, 7, {"123456.000", "     0.001"}},
      {{1e+100, 1}, 7, {"1e+100", " 1e+00"}},
      {{-1, 1e+05}, 7, {"    -1", "100000"}},
      {{1e-05, 123456}, 7, {"1.00000e-05", "1.23456e+05"}},
      {{9.9996, 0.012345}, 4, {" 9.99960", " 0.01235"}},
      {{-9.9996, 1.2345678}, 4, {"-10.000", "  1.235"}},
      {{99999}, 1, {"99999"}},
      {{99999, 1.4789395}, 2, {"99999.0", "    1.5"}},
      {{9999999950, 478991.5}, 7, {"9999999950.0", "    478991.5"}},
      {{-96350, 4412}, 1, {"-96350", "  4412"}},
      {{96.4, 0.5}, 1, {"96.4", " 0.5"}},
      {{99.9996, -0.5, 0}, 4, {"100.0", " -0.5", "  0.0"}},
      {{2.123456, 31.98765, 0.000321}, 4, {" 2.123456", "31.987650", " 0.000321"}},
      {{1e+05, 1e-05, NaN}, 4, {"1e+05", "1e-05", "  NaN"}},
      {{-0.0, 0.5}, 7, {"0.0", "0.5"}},
      {{1e-300, 1e+300}, 4, {"1e-300", "1e+300"}},
      {{3.14159265, 2718.28182, -0.57721566}, 7, {"   3.1415927", "2718.2818200", "  -0.5772157"}},
  };
  for (const Reference& r : references) {
    CAPTURE(r.x, r.digits);
    CHECK(bart::text_format(r.x, r.digits) == r.texts);
  }
  CHECK(bart::text_format({}, 7).empty());
  CHECK(bart::text_number(1234.5678) == "1234.568");
  CHECK(bart::text_number(0.1, 15) == "0.1");
}

TEST_CASE("the bindings read the files of the log-linear models") {
  // a stump per tree: 1 tree, 2 samples
  const auto stumps = [] {
    bart::StoredForest f;
    f.num_samples = 2;
    f.y_min = -0.5;
    f.y_max = 0.5;
    f.features = {"x1"};
    f.forest.tree_start = {0, 1, 2};
    f.forest.split_attribute = {-1, -1};
    f.forest.value = {0.1, -0.2};
    f.forest.left_child = {-1, -1};
    f.forest.missing_right = {0, 0};
    f.kept_sigsqs = {1, 1};
    return f;
  };
  bart::StoredModel count;
  count.kind = bart::ModelKind::count;
  count.columns = {{"x1", false, {}}};
  count.forests.emplace_back("intensity", stumps());
  count.numbers["ln_base_rate"] = {0.5};
  count.numbers["dispersion"] = {};
  bart::StoredModel logit;
  logit.kind = bart::ModelKind::multiclass_logit;
  logit.columns = count.columns;
  for (int k = 1; k <= 3; k++) {
    logit.forests.emplace_back("forest_" + std::to_string(k), stumps());
  }
  logit.numbers["forest_class"] = {0, 1, 2};
  logit.numbers["last_class"] = {-1};
  logit.texts["class_labels"] = {"a", "b", "c"};
  const std::vector<std::uint8_t> count_file = bart::serialize_model(count), logit_file = bart::serialize_model(logit);
  CHECK(bart::model_kind_of(count_file.data(), count_file.size()) == 15);
  CHECK(bart::kind_name(23) == "multiclass_logit");
  const double x[] = {0.3, 0.6}, exposure[] = {1, 2};
  bart::Table rows;
  rows.num_rows = 2;
  bart::Column column;
  column.name = "x1";
  column.numbers = x;
  rows.columns = {column};
  // log f(x) is the leaf value itself: 0.1 in the first sample, -0.2 in the second
  const bart::WrapperModel counts = bart::WrapperModel::deserialize(count_file.data(), count_file.size());
  CHECK(counts.kind() == bart::KIND_COUNT);
  CHECK(counts.serialize() == count_file);
  const bart::Results r = counts.count(rows, exposure, 0.95, true, 1);
  const std::vector<double> draws = bart::find(r, "mean_draws").values;
  REQUIRE(draws.size() == 4);
  CHECK(draws[0] == Catch::Approx(std::exp(0.6)).epsilon(1e-14));
  CHECK(draws[1] == Catch::Approx(2 * std::exp(0.6)).epsilon(1e-14));
  CHECK(draws[2] == Catch::Approx(std::exp(0.3)).epsilon(1e-14));
  CHECK(bart::find(r, "prob_zero").values[0] == Catch::Approx((std::exp(-draws[0]) + std::exp(-draws[2])) / 2).epsilon(1e-14));
  CHECK_THROWS_WITH(counts.hurdle(rows, 0.95, nullptr, false, 1), Catch::Matchers::ContainsSubstring("another kind"));
  CHECK_THROWS_WITH(bart::Multiclass::deserialize(count_file.data(), count_file.size()), Catch::Matchers::ContainsSubstring("a count model, not a multiclass one"));
  const bart::Multiclass classes = bart::Multiclass::deserialize(logit_file.data(), logit_file.size());
  CHECK(classes.kind() == bart::KIND_MULTICLASS_LOGIT);
  CHECK(classes.method() == bart::MulticlassType::logit);
  std::vector<double> mean(6);
  classes.probabilities(rows, 1, mean.data());
  CHECK(mean[0] == Catch::Approx(1.0 / 3).epsilon(1e-14));  // the three forests are the same
}

namespace {

// The draws and the convergence of make_watch_reference.R, in the form of ModelBuild::progress(true, true). last: the last iteration of every chain, -1: it has not begun
struct Watched {
  std::vector<int> last;
  bool sigsq;
  int burn_in;
  std::vector<double> rhat, ess_bulk;  // of f(x) and sigma^2; empty: no convergence
  int num_draws, every;
  std::string reason;
};
bart::Results progress_of(const Watched& w) {
  std::vector<double> chain, iteration, sigsq, num_leaves;
  for (int c = 1; c <= static_cast<int>(w.last.size()); c++) {
    for (int t = 0; t <= w.last[c - 1]; t++) {
      const int wave = (t * 37 + c * 11) % 64;
      chain.push_back(c);
      iteration.push_back(t);
      sigsq.push_back(1 + c / 8.0 + 32.0 / (1 + t) + wave / 64.0);
      num_leaves.push_back(50 + 10 * c + wave);
    }
  }
  bart::Results out = {{"draws_chain", chain, {}}, {"draws_iteration", iteration, {}}, {"draws_num_leaves", num_leaves, {}},
                       {"draws_num_burn_in", {static_cast<double>(w.burn_in)}, {}}};
  if (w.sigsq) {
    out.push_back({"draws_sigsq", sigsq, {}});
  }
  if (!w.rhat.empty()) {
    out.push_back({"convergence_quantity", {}, {}, w.rhat.size() == 2 ? std::vector<std::string>{"f(x)", "sigma^2"} : std::vector<std::string>{"f(x)"}});
    out.push_back({"convergence_rhat", w.rhat, {}});
    out.push_back({"convergence_ess_bulk", w.ess_bulk, {}});
    out.push_back({"convergence_num_chains", {static_cast<double>(w.last.size())}, {}});
    out.push_back({"convergence_num_draws_per_chain", {static_cast<double>(w.num_draws)}, {}});
    out.push_back({"convergence_every", {static_cast<double>(w.every)}, {}});
    out.push_back({"convergence_reason", {}, {}, {w.reason}});
  }
  return out;
}

}  // namespace

TEST_CASE("the plot of a build that is watched is that of R's bart_machine_watch()") {
  const double nan = std::numeric_limits<double>::quiet_NaN();
  const std::map<std::string, Watched> cases = {
      {"thinned", {{2600, 2300}, true, 250, {1.0123, 1.0049}, {812.4, 1502.6}, 2051, 1, ""}},
      {"burning_in", {{40, 12, -1, 33}, false, 250, {nan}, {nan}, 0, 1, "too few draws after the burn-in"}},
      {"at_the_end_of_the_burn_in", {{250}, true, 250, {}, {}, 0, 1, ""}},
      {"last_unthinned", {{999}, true, 0, {1, nan}, {1234567, nan}, 999, 1, ""}},
      {"first_thinned", {{1000}, true, 100, {1.1, 1.2}, {11, 12}, 901, 1, ""}},
      {"many", {std::vector<int>(8, 12345), true, 1000, {1.0004, 1.0312}, {16000.4, 912.5}, 11346, 5, ""}},
  };
  std::ifstream file(std::string(BART_REFERENCE) + "/watch/plots.txt");
  REQUIRE(file.good());
  std::map<std::string, std::size_t> chains;  // of the case so far
  int num_plots = 0;
  const auto near = [](double x) { return Catch::Matchers::WithinRel(x, 1e-12); };
  for (std::string row; std::getline(file, row);) {
    if (!row.empty() && row.back() == '\r') {
      row.pop_back();
    }
    std::vector<std::string> f;
    std::istringstream fields(row + "\t");
    for (std::string field; std::getline(fields, field, '\t');) {
      f.push_back(field);
    }
    CAPTURE(row);
    REQUIRE(f.size() >= 4);
    const bart::plot::Figure figure = bart::plot::build_draws(progress_of(cases.at(f[1])));
    REQUIRE(figure.panels.size() == 1);
    const bart::plot::Panel& p = figure.panels[0];
    const auto color = [](std::uint32_t c) {
      char text[8];
      std::snprintf(text, sizeof text, "#%06X", static_cast<unsigned>(c));
      return std::string(text);
    };
    if (f[0] == "text") {
      std::string subtitle = p.subtitle;
      for (std::size_t at; (at = subtitle.find('\n')) != std::string::npos;) {
        subtitle.replace(at, 1, "\\n");
      }
      CHECK(p.title == f[2]);
      CHECK(subtitle == f[3]);
      CHECK(p.x_label == f[4]);
      CHECK(p.y_label == f[5]);
      CHECK(p.legend.title == f[6]);
      num_plots++;
    } else if (f[0] == "ylim") {
      CHECK_THAT(p.y_min, near(std::stod(f[2])));
      CHECK_THAT(p.y_max, near(std::stod(f[3])));
    } else if (f[0] == "chain") {
      const std::size_t c = chains[f[1]]++;
      REQUIRE(c < p.legend.labels.size());
      const bart::plot::Layer& l = p.layers.at(c);
      CHECK(l.kind == bart::plot::Layer::Kind::line);
      CHECK((l.size == 0.3 && l.alpha == 0.7));
      CHECK(p.legend.labels[c] == f[2]);
      CHECK((color(l.color) == f[3] && color(p.legend.colors[c]) == f[3]));
      REQUIRE(l.x.size() == std::stoul(f[4]));
      CHECK((l.x[0] == std::stod(f[5]) && l.x[1] == std::stod(f[6]) && l.x.back() == std::stod(f[7])));
      double sum = 0;
      for (double y : l.y) {
        sum += y;
      }
      CHECK_THAT(sum, near(std::stod(f[8])));
    } else {
      REQUIRE(f[0] == "vline");  // the last line of a case
      const bool has_line = f[2] != "none";
      CHECK(p.legend.labels.size() == chains[f[1]]);
      REQUIRE(p.layers.size() == chains[f[1]] + (has_line ? 1 : 0));
      if (has_line) {
        CHECK(p.layers.back().kind == bart::plot::Layer::Kind::vlines);
        CHECK(p.layers.back().x == std::vector<double>{std::stod(f[2])});
        CHECK(p.layers.back().color == 0xBEBEBE);  // R's "gray"
      }
    }
  }
  CHECK(num_plots == static_cast<int>(cases.size()));
  CHECK(bart::plot::build_draws(progress_of({{-1, -1}, true, 250, {}, {}, 0, 1, ""})).panels.empty());
  CHECK_THROWS_WITH(bart::plot::build_draws({}), "There is nothing to plot: this kind of model does not show its draws while it is built.");
}

TEST_CASE("a causal forest imputes its covariates and keeps the name of one that is called as its own column") {
  const int n = 60;
  std::vector<double> named(n), other(n), y(n), treatment(n);
  std::vector<std::int32_t> codes(n);
  for (int i = 0; i < n; i++) {
    named[i] = (i * 37 % n) / 60.0;
    other[i] = i % 7 == 0 ? std::nan("") : named[i] + 0.01 * (i % 5);
    codes[i] = i % 9 == 0 ? -1 : (named[i] > 0.66) + (named[i] > 0.33);
    treatment[i] = i % 2;
    y[i] = named[i] + treatment[i] + 0.1 * (i % 3);
  }
  bart::Table t;
  t.num_rows = n;
  t.columns = {{"propensity", named.data(), nullptr, {}}, {"other", other.data(), nullptr, {}}, {"g", nullptr, codes.data(), {"a", "b", "c"}}};
  bart::BcfFitOptions o;
  o.num_trees = 5, o.num_effect_trees = 3, o.num_burn_in = 10, o.num_samples = 10, o.num_chains = 1, o.has_seed = true, o.seed = 3;
  const bart::BcfModel m = bart::BcfModel::fit(t, treatment.data(), y.data(), o, 2);
  CHECK(m.columns()[0].name == "propensity");
  CHECK(m.fit_warning().find("\"x_propensity\"") != std::string::npos);
  CHECK(m.new_data_warning(t).empty());
  CHECK(m.summary_text().find("missing values imputed: 9 of other, 7 of g\n") != std::string::npos);
  CHECK(m.serialize() == bart::BcfModel::fit(t, treatment.data(), y.data(), o, 1).serialize());
  const bart::Results fitted = m.effects(t, nullptr, 0.95, 1);
  const std::vector<double>&draws = bart::find(fitted, "cate_draws").values, &in_sample = bart::find(m.fit_results(), "cate_draws").values;
  REQUIRE(draws.size() == in_sample.size());
  for (std::size_t i = 0; i < draws.size(); i++) {
    CHECK(std::fabs(draws[i] - in_sample[i]) < 1e-12);  // computed in two ways, whose last bits differ
  }

  const std::vector<unsigned char> file = m.serialize();
  const bart::BcfModel loaded = bart::BcfModel::deserialize(file.data(), file.size());
  CHECK_THROWS_WITH(loaded.effects(t, nullptr, 0.95, 1), Catch::Matchers::ContainsSubstring("no models to impute"));
  bart::Table complete = t;
  std::vector<double> without(n, 0.5);
  std::vector<std::int32_t> level(n, 1);
  complete.columns[1].numbers = without.data(), complete.columns[2].codes = level.data();
  CHECK(loaded.columns()[0].name == "propensity");
  CHECK(bart::find(loaded.effects(complete, nullptr, 0.95, 1), "cate_draws").values == bart::find(m.effects(complete, nullptr, 0.95, 1), "cate_draws").values);
  o.impute = false;
  CHECK_THROWS(bart::BcfModel::fit(t, treatment.data(), y.data(), o, 1));
}
