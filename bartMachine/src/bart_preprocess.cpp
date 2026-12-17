#include "bart_core.h"
#include "bart_parallel.h"
#include "bart_preprocess.h"

#include <algorithm>
#include <unordered_map>
#include <unordered_set>

namespace bart {

namespace {

// Where the values of a column of the matrix come from
struct Source {
  std::string name;
  const DataColumn* column;
  int level;  // of a factor, 0 else
  bool missing_indicator;

  double value(int i) const {
    if (column->numbers != nullptr) {
      return column->numbers[i];
    }
    const int v = column->integers[i];
    const bool missing = v == DataColumn::MISSING_INTEGER;
    if (!column->is_factor) {
      return missing ? NaN : v;
    }
    if (missing || v == column->missing_level || level == column->missing_level) {
      return NaN;
    }
    return v == level ? 1 : 0;
  }
};

}  // namespace

ModelMatrix model_matrix(const std::vector<DataColumn>& columns, int n, bool missing_indicators,
                         const std::vector<std::string>* features) {
  ModelMatrix out;
  out.n = n;
  std::vector<Source> sources;
  for (const DataColumn& c : columns) {
    if (!c.is_factor) {
      sources.push_back({c.name, &c, 0, false});
    }
  }
  for (const DataColumn& c : columns) {
    if (c.is_factor) {
      const int num_levels = static_cast<int>(c.levels.size());
      for (int l = 1; l <= num_levels; l++) {
        sources.push_back({c.name + "_" + c.levels[l - 1], &c, l, false});
      }
      out.factor_lengths.push_back(num_levels);
    }
  }
  if (missing_indicators) {
    const std::size_t num = sources.size();
    for (std::size_t s = 0; s < num; s++) {
      check_for_interrupt();
      bool any = false;
      for (int i = 0; i < n && !any; i++) {
        any = std::isnan(sources[s].value(i));
      }
      if (any) {
        sources.push_back({"M_" + sources[s].name, sources[s].column, sources[s].level, true});
      }
    }
  }

  std::vector<const Source*> wanted;
  if (features == nullptr) {
    for (const Source& s : sources) {
      out.names.push_back(s.name);
      wanted.push_back(&s);
    }
  } else {
    out.names = *features;
    std::unordered_map<std::string, const Source*> by_name;
    for (const Source& s : sources) {
      by_name.emplace(s.name, &s);  // the first of a name
    }
    std::unordered_set<std::string> known(features->begin(), features->end());
    for (const Source& s : sources) {
      if (known.insert(s.name).second) {
        out.ignored.push_back(s.name);
      }
    }
    for (const std::string& name : *features) {
      const auto found = by_name.find(name);
      wanted.push_back(found == by_name.end() ? nullptr : found->second);
    }
  }
  out.x.assign(static_cast<std::size_t>(n) * wanted.size(), 0.0);
  for (std::size_t j = 0; j < wanted.size(); j++) {
    const bool of_level = wanted[j] != nullptr && wanted[j]->level > 0;
    out.data_column.push_back(wanted[j] == nullptr ? -1 : static_cast<int>(wanted[j]->column - columns.data()));
    out.num_levels.push_back(of_level ? static_cast<int>(wanted[j]->column->levels.size()) : 0);
    if (wanted[j] == nullptr) {
      continue;
    }
    check_for_interrupt();
    double* col = out.x.data() + j * n;
    for (int i = 0; i < n; i++) {
      const double v = wanted[j]->value(i);
      col[i] = wanted[j]->missing_indicator ? (std::isnan(v) ? 1 : 0) : v;
    }
  }
  return out;
}

}  // namespace bart
