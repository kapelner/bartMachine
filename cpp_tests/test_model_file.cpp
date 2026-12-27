#include "bart_core.h"

#include "bart_model.h"
#include "bart_model_file.h"
#include "bart_rng.h"
#include "bart_wrappers.h"

#include "catch_amalgamated.hpp"

#include <cstdlib>
#include <fstream>
#include <iterator>
#include <string>
#include <vector>

namespace {

std::vector<std::uint8_t> read_file(const std::string& path) {
  std::ifstream in(path, std::ios::binary);
  return std::vector<std::uint8_t>((std::istreambuf_iterator<char>(in)), std::istreambuf_iterator<char>());
}

// the reference models of the bindings, where this checkout has them (or BART_REFERENCE_DIR says)
std::string reference_dir() {
  const char* given = std::getenv("BART_REFERENCE_DIR");
  return given != nullptr ? given : std::string(BART_SOURCE_DIR) + "/bindings/reference";
}

struct Columns {
  int n;
  std::vector<double> x1, x2;
  std::vector<bart::DataColumn> columns() const {
    bart::DataColumn a, b;
    a.name = "x1";
    a.numbers = x1.data();
    b.name = "x2";
    b.numbers = x2.data();
    return {a, b};
  }
  explicit Columns(int n) : n(n), x1(n), x2(n) {
    bart::Rng rng(4);
    for (int i = 0; i < n; i++) {
      x1[i] = rng.uniform();
      x2[i] = rng.uniform();
    }
  }
  std::vector<double> matrix() const {
    std::vector<double> x = x1;
    x.insert(x.end(), x2.begin(), x2.end());
    return x;
  }
};

template <class O>
O small() {
  O o;
  o.num_trees = 8;
  o.num_burn_in = 40;
  o.num_samples = 60;
  o.num_chains = 2;
  o.has_seed = true;
  o.seed = 5;
  return o;
}

std::vector<double> draws(const bart::ModelView& v, const std::vector<double>& x, int n) {
  std::vector<double> d(static_cast<std::size_t>(n) * v.forest.num_samples);
  bart::predict(v.forest, v.scale, x.data(), n, 1, d.data(), nullptr);
  return d;
}

bart::StoredModel reread(const bart::StoredModel& m) {
  const std::vector<std::uint8_t> bytes = bart::serialize_model(m);
  const bart::StoredModel back = bart::deserialize_model(bytes.data(), bytes.size());
  REQUIRE(bart::serialize_model(back) == bytes);
  return back;
}

const std::vector<bart::StoredColumn> COLUMNS = {{"x1", false, {}}, {"x2", false, {}}};

}  // namespace

TEST_CASE("versions 1 and 2: a regression and a classification model read back to the same bytes and the same predictions") {
  const Columns d(100);
  for (const bool classes : {false, true}) {
    std::vector<double> y(d.n);
    for (int i = 0; i < d.n; i++) {
      y[i] = classes ? d.x1[i] > 0.5 : 3 * d.x1[i] + d.x2[i];
    }
    bart::ModelSpec spec;
    spec.settings.classification = classes;
    spec.settings.num_trees = 6;
    spec.num_samples = 40;
    spec.num_chains = 2;
    spec.has_seed = true;
    spec.seed = 3;
    bart::FittedModel fit;
    fit.spec = spec;
    fit.p = 2;
    fit.result = bart::build_model(spec, std::make_shared<const bart::Predictors>(d.matrix(), d.n, 2), y, false, 1, nullptr);
    bart::StoredModel m;
    m.kind = classes ? bart::ModelKind::classification : bart::ModelKind::regression;
    m.columns = COLUMNS;
    m.forests.emplace_back("model", bart::stored_forest(fit, {"x1", "x2"}));
    const std::vector<std::uint8_t> bytes = bart::serialize_model(m, 1);
    CHECK(bart::model_file_version(bytes.data(), bytes.size()) == 1);
    const bart::StoredModel back = bart::deserialize_model(bytes.data(), bytes.size());
    CHECK(bart::serialize_model(back, 1) == bytes);
    CHECK(back.kind == m.kind);
    CHECK(back.forest("model").kept_sigsqs == m.forest("model").kept_sigsqs);
    CHECK(draws(bart::view_of(back.forest("model")), d.matrix(), d.n) == draws(bart::view_of(fit), d.matrix(), d.n));
    // version 2, the default: the same model with compact trees, smaller, and read back to the same model
    const std::vector<std::uint8_t> compact = bart::serialize_model(m);
    CHECK(bart::model_file_version(compact.data(), compact.size()) == 2);
    CHECK(compact.size() < bytes.size());
    const bart::StoredModel from_compact = bart::deserialize_model(compact.data(), compact.size());
    CHECK(bart::serialize_model(from_compact, 1) == bytes);
    CHECK(bart::serialize_model(from_compact) == compact);
    // the bindings' interface: SavedModel in versions 1 and 2, and the compact trees alone
    const bart::SavedModel saved = bart::read_model_file(bytes.data(), bytes.size());
    CHECK(bart::write_model_file(saved, 1) == bytes);
    CHECK(bart::write_model_file(saved) == compact);
    const std::vector<unsigned char> trees = bart::encode_forest(back.forest("model").view());
    const bart::ForestArrays decoded = bart::decode_forest(trees.data(), trees.size(), 40, 6, 2);
    CHECK(decoded.value == back.forest("model").forest.value);
    CHECK(decoded.left_child == back.forest("model").forest.left_child);
    // a damaged or cut-short file is refused, never read past its end
    std::vector<std::uint8_t> cut(bytes.begin(), bytes.end() - 3);
    CHECK_THROWS(bart::deserialize_model(cut.data(), cut.size()));
    std::vector<std::uint8_t> bad = bytes;
    bad[bad.size() / 2] ^= 0x40;
    try {
      bart::deserialize_model(bad.data(), bad.size());  // may read (a value changed) or be refused, but must not crash
    } catch (const std::invalid_argument&) {
    }
  }
}

namespace {

// the smallest classification: one tree of one leaf
bart::StoredModel small_classification() {
  bart::StoredForest f;
  f.classification = true;
  f.features = {"x1", "x2"};
  f.forest.tree_start = {0, 1};
  f.forest.split_attribute = {-1};
  f.forest.left_child = {-1};
  f.forest.missing_right = {0};
  f.forest.value = {0.25};
  bart::StoredModel m;
  m.kind = bart::ModelKind::classification;
  m.columns = COLUMNS;
  m.forests.emplace_back("model", f);
  return m;
}

std::vector<std::uint8_t> with_length(std::vector<std::uint8_t> bytes, std::int64_t length) {
  for (int b = 0; b < 8; b++) {
    bytes.push_back(static_cast<std::uint8_t>((static_cast<std::uint64_t>(length) >> (8 * b)) & 255));
  }
  return bytes;
}

// the file of small_classification() with any labels, which serialize_model() would refuse
std::vector<std::uint8_t> file_with_labels(const std::vector<std::string>& labels) {
  bart::StoredModel m = small_classification();
  m.texts["y_levels"] = {"b", "a"};
  std::vector<std::uint8_t> bytes = bart::serialize_model(m);
  bytes.resize(bytes.size() - 2 * (8 + 1) - 8);  // the texts are the last of the file
  bytes = with_length(bytes, static_cast<std::int64_t>(labels.size()));
  for (const std::string& label : labels) {
    bytes = with_length(bytes, static_cast<std::int64_t>(label.size()));
    bytes.insert(bytes.end(), label.begin(), label.end());
  }
  return bytes;
}

}  // namespace

TEST_CASE("a classification with the labels of its classes is version 3, without them version 2 with the same bytes as ever") {
  const bart::StoredModel plain = small_classification();
  const std::vector<std::uint8_t> without = bart::serialize_model(plain);
  CHECK(bart::model_file_version(without.data(), without.size()) == 2);
  CHECK(bart::model_file_kind_code(without.data(), without.size()) == 0);
  CHECK(bart::serialize_model(plain, 2) == without);
  CHECK_THROWS_WITH(bart::serialize_model(plain, 3), Catch::Matchers::ContainsSubstring("version 1 or 2"));
  CHECK_THROWS(bart::serialize_model(plain, 4));

  for (const std::vector<std::string>& labels : std::vector<std::vector<std::string>>{
           {"yes", "no"}, {"no", "yes"}, {"", " "}, {"S\xC3\xAD", "\xE5\x90\xA6 \xF0\x9F\x8C\xB3"}, {std::string(300000, 'x'), "x"}}) {
    bart::StoredModel m = plain;
    m.texts["y_levels"] = labels;
    const bart::StoredModel back = reread(m);
    CHECK(back.kind == bart::ModelKind::classification);
    CHECK(back.texts.at("y_levels") == labels);
    const std::vector<std::uint8_t> bytes = bart::serialize_model(m);
    CHECK(bart::model_file_version(bytes.data(), bytes.size()) == 3);
    CHECK(bart::model_file_kind_code(bytes.data(), bytes.size()) == 2);
    CHECK(file_with_labels(labels) == bytes);
    CHECK(bart::serialize_model(m, 3) == bytes);
    CHECK(bart::serialize_model(m, 2) == without);  // on request, without the labels
    CHECK(bart::serialize_model(m, 1) == bart::serialize_model(plain, 1));
    const bart::SavedModel saved = bart::read_model_file(bytes.data(), bytes.size());
    CHECK(saved.labels == labels);
    CHECK(bart::write_model_file(saved) == bytes);
    for (std::size_t size = 0; size < bytes.size(); size += bytes.size() > 1000 ? 9973 : 1) {
      CHECK_THROWS_AS(bart::deserialize_model(bytes.data(), size), std::invalid_argument);  // cut short anywhere
    }
  }
  CHECK(bart::read_model_file(without.data(), without.size()).labels.empty());
}

TEST_CASE("damaged labels of a classification are refused, when read and when written") {
  const std::string bad_utf8[] = {"\x80",         "\xC3",             "\xC3(",             "\xC0\xAF",         "\xE0\x80\xAF", "\xED\xA0\x80",
                                  "\xE5\x90",     "\xF0\x80\x80\x80", "\xF4\x90\x80\x80", "\xF5\x80\x80\x80", "\xFF",         std::string("a\0b", 3)};
  std::vector<std::vector<std::string>> bad = {{}, {"a"}, {"a", "b", "c"}, {"a", "a"}, {"", ""}};
  for (const std::string& text : bad_utf8) {
    bad.push_back({text, "a"});
    bad.push_back({"a", text});
  }
  for (const std::vector<std::string>& labels : bad) {
    const std::vector<std::uint8_t> bytes = file_with_labels(labels);
    CHECK_THROWS_WITH(bart::deserialize_model(bytes.data(), bytes.size()), Catch::Matchers::ContainsSubstring("label"));
    CHECK_THROWS_AS(bart::read_model_file(bytes.data(), bytes.size()), std::invalid_argument);
    bart::StoredModel m = small_classification();
    m.texts["y_levels"] = labels;
    CHECK_THROWS_AS(bart::serialize_model(m), std::invalid_argument);
  }
  // a text that claims to be longer than the file
  std::vector<std::uint8_t> bytes = file_with_labels({"yes", "no"});
  for (const std::int64_t length : {std::int64_t{3}, std::int64_t{1} << 40, std::int64_t{-1}}) {
    std::vector<std::uint8_t> longer(bytes.begin(), bytes.end() - 10);
    longer = with_length(longer, length);
    longer.insert(longer.end(), {'n', 'o'});
    CHECK_THROWS_WITH(bart::deserialize_model(longer.data(), longer.size()), Catch::Matchers::ContainsSubstring("damaged or cut short"));
  }
  // no labels, a regression in version 3, a second forest
  bart::StoredModel m = small_classification();
  m.texts["y_levels"] = {"yes", "no"};
  m.forests.emplace_back("other", m.forests[0].second);
  CHECK_THROWS(bart::serialize_model(m));
  bytes[16] = 1;
  CHECK_THROWS_WITH(bart::deserialize_model(bytes.data(), bytes.size()), Catch::Matchers::ContainsSubstring("does not know"));
  bart::StoredModel regression = small_classification();
  regression.kind = bart::ModelKind::regression;
  regression.forests[0].second.classification = false;
  regression.forests[0].second.kept_sigsqs = {1};
  CHECK_NOTHROW(bart::serialize_model(regression));
  regression.texts["y_levels"] = {"yes", "no"};
  CHECK_THROWS(bart::serialize_model(regression));
}

TEST_CASE("the reference models of the bindings: version 1 reads back to its own bytes, the other versions are those of the bindings, with the same predictions") {
  for (const char* kind : {"regression", "classification"}) {
    const std::vector<std::uint8_t> bytes = read_file(reference_dir() + "/" + kind + "/model_v1.bart");
    if (bytes.empty()) {
      WARN("no reference model at " << reference_dir() << " (set BART_REFERENCE_DIR)");
      continue;
    }
    const bart::StoredModel m = bart::deserialize_model(bytes.data(), bytes.size());
    CHECK(bart::serialize_model(m, 1) == bytes);  // the bytes of bindings/reference/SHA256SUMS
    CHECK(m.kind == (std::string(kind) == "classification" ? bart::ModelKind::classification : bart::ModelKind::regression));
    const std::vector<std::uint8_t> v2 = bart::serialize_model(m);
    CHECK(bart::model_file_version(v2.data(), v2.size()) == 2);
    const bool classification = m.kind == bart::ModelKind::classification;
    // the file that the bindings' save writes, of a classification without labels
    CHECK(v2 == read_file(reference_dir() + "/" + kind + (classification ? "/model_v2.bart" : "/model.bart")));
    if (classification) {  // and with them
      bart::StoredModel labelled = m;
      labelled.texts["y_levels"] = {"1", "0"};
      CHECK(bart::serialize_model(labelled) == read_file(reference_dir() + "/" + kind + "/model.bart"));
    }
    const bart::StoredModel back = bart::deserialize_model(v2.data(), v2.size());
    const bart::StoredForest& a = m.forest("model");
    const bart::StoredForest& b = back.forest("model");
    // predictions at arbitrary rows of the model matrix: the same draws, bit for bit
    const int p = static_cast<int>(a.features.size()), n = 25;
    std::vector<double> x(static_cast<std::size_t>(n) * p);
    bart::Rng rng(13);
    for (double& v : x) {
      v = rng.uniform() * 10 - 2;
    }
    CHECK(draws(bart::view_of(b), x, n) == draws(bart::view_of(a), x, n));
    CHECK(b.kept_sigsqs == a.kept_sigsqs);
    CHECK(bart::serialize_model(back, 1) == bytes);
  }
}

TEST_CASE("version 3: every kind of the wrappers reads back to the same bytes and predicts the same") {
  const Columns d(120);
  const std::vector<bart::DataColumn> cols = d.columns();
  bart::Rng rng(8);
  std::vector<double> z(d.n), y(d.n), time(d.n), y_hurdle(d.n);
  std::vector<int> event(d.n);
  for (int i = 0; i < d.n; i++) {
    z[i] = d.x1[i] + 0.3 * rng.uniform() > 0.6;
    y[i] = d.x1[i] + z[i] + 0.1 * rng.gaussian();
    time[i] = 1 + static_cast<int>(8 * rng.uniform());
    event[i] = rng.uniform() < 0.6 ? (d.x2[i] > 0.5 ? 1 : 2) : 0;
    y_hurdle[i] = rng.uniform() < d.x1[i] ? 1 + d.x2[i] : 0;
  }

  // causal
  const bart::CausalFit causal = bart::fit_causal(cols, d.n, z.data(), y.data(), small<bart::CausalOptions>(), 1, nullptr);
  bart::StoredModel c;
  c.kind = bart::ModelKind::causal;
  c.columns = COLUMNS;
  c.forests.emplace_back("outcome", bart::stored_forest(causal.outcome, {"x1", "x2", "treatment", "propensity_score"}));
  c.forests.emplace_back("propensity", bart::stored_forest(causal.propensity_model, causal.features));
  c.numbers["binary"] = {0};
  c.numbers["ate_draws"] = causal.ate_draws;
  c.texts["features"] = causal.features;
  const bart::StoredModel c2 = reread(c);
  CHECK(bart::model_file_version(bart::serialize_model(c).data(), bart::serialize_model(c).size()) == 3);
  CHECK(c2.numbers.at("ate_draws") == causal.ate_draws);
  const bart::ModelView outcome = bart::view_of(c2.forest("outcome")), propensity = bart::view_of(c2.forest("propensity"));
  CHECK(bart::causal_effects(outcome, &propensity, nullptr, causal.features, cols, d.n, 0.95, 1).cate_draws == causal.effects.cate_draws);

  // survival and competing risks
  bart::EventOptions eo = small<bart::EventOptions>();
  eo.num_time_points = 5;
  const bart::EventFit events = bart::fit_events(cols, d.n, time.data(), event.data(), eo, 1, nullptr);
  bart::StoredModel e;
  e.kind = bart::ModelKind::competing_risks;
  e.columns = COLUMNS;
  std::vector<bart::ModelView> fitted;
  for (std::size_t k = 0; k < events.models.size(); k++) {
    e.forests.emplace_back("event_" + std::to_string(k + 1), bart::stored_forest(events.models[k], {"x1", "x2", "time"}));
    fitted.push_back(bart::view_of(events.models[k]));
  }
  e.numbers["times"] = events.times;
  const bart::StoredModel e2 = reread(e);
  std::vector<bart::ModelView> loaded;
  for (const auto& f : e2.forests) {
    loaded.push_back(bart::view_of(f.second));
  }
  CHECK(bart::event_curves_at(loaded, events.features, e2.numbers.at("times"), cols, 10, bart::NaN, 0.9, 1).survival_mean ==
        bart::event_curves_at(fitted, events.features, events.times, cols, 10, bart::NaN, 0.9, 1).survival_mean);

  // hurdle
  const bart::HurdleFit hurdle = bart::fit_hurdle(cols, d.n, y_hurdle.data(), small<bart::HurdleOptions>(), 1, nullptr);
  bart::StoredModel h;
  h.kind = bart::ModelKind::hurdle;
  h.columns = COLUMNS;
  h.forests.emplace_back("zero", bart::stored_forest(hurdle.zero_model, hurdle.features));
  h.forests.emplace_back("positive", bart::stored_forest(hurdle.positive_model, hurdle.features));
  h.numbers["log_transform"] = {1};
  const bart::StoredModel h2 = reread(h);
  CHECK(bart::hurdle_at(bart::view_of(h2.forest("zero")), bart::view_of(h2.forest("positive")), true, hurdle.features, cols, d.n, 0.9, 2, true, 1).draws.predictive ==
        bart::hurdle_at(bart::view_of(hurdle.zero_model), bart::view_of(hurdle.positive_model), true, hurdle.features, cols, d.n, 0.9, 2, true, 1).draws.predictive);

  // a kind needs its forests and numbers
  bart::StoredModel incomplete = h;
  incomplete.numbers.clear();
  CHECK_THROWS(bart::serialize_model(incomplete));

  // a later version, an unknown kind: refused with a message, as a reader of version 1 refuses version 2 by its version number
  std::vector<std::uint8_t> bytes = bart::serialize_model(h);
  CHECK(bytes[8] == 3);
  std::vector<std::uint8_t> later = bytes;
  later[8] = 4;
  CHECK_THROWS_WITH(bart::deserialize_model(later.data(), later.size()), Catch::Matchers::ContainsSubstring("later version"));
  std::vector<std::uint8_t> unknown = bytes;
  unknown[16] = 99;
  CHECK_THROWS_WITH(bart::deserialize_model(unknown.data(), unknown.size()), Catch::Matchers::ContainsSubstring("does not know"));
  CHECK_THROWS_WITH(bart::read_model_file(bytes.data(), bytes.size()), Catch::Matchers::ContainsSubstring("deserialize_model"));
  const std::vector<std::uint8_t> not_a_model = {'h', 'e', 'l', 'l', 'o'};
  CHECK_THROWS(bart::deserialize_model(not_a_model.data(), not_a_model.size()));
}

#include <filesystem>

TEST_CASE("the fuzzing corpus of the bindings' reader: every file is refused or reads back to its own bytes") {
  const std::filesystem::path corpus = std::filesystem::path(BART_SOURCE_DIR) / "cpp_tests" / "fuzz" / "corpus" / "model_file";
  if (!std::filesystem::exists(corpus)) {
    WARN("no corpus at " << corpus.string());
    return;
  }
  int read = 0, refused = 0;
  for (const auto& entry : std::filesystem::directory_iterator(corpus)) {
    const std::vector<std::uint8_t> bytes = read_file(entry.path().string());
    try {
      const bart::StoredModel m = bart::deserialize_model(bytes.data(), bytes.size());
      CHECK(bart::serialize_model(m, bart::model_file_version(bytes.data(), bytes.size())) == bytes);  // in the file's own version
      read++;
    } catch (const std::invalid_argument&) {
      refused++;
    }
  }
  CHECK(read + refused > 0);
  WARN("corpus: " << read << " read back, " << refused << " refused");
}
