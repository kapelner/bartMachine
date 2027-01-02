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
  int order = 0;  // of a factor: the values are the places of its levels in this random order
  std::vector<double> places;  // by level

  double value(int i) const {
    if (column->numbers != nullptr) {
      return column->numbers[i];
    }
    const int v = column->integers[i];
    const bool missing = v == DataColumn::MISSING_INTEGER;
    if (!column->is_factor) {
      return missing ? NaN : v;
    }
    if (missing || v == column->missing_level || (order == 0 && level == column->missing_level)) {
      return NaN;
    }
    if (order > 0) {
      return places[v - 1];
    }
    return v == level ? 1 : 0;
  }
};

// The place of a level in the order number `order` of a factor: a number in (0, 1) that only depends on their names, so that it is the same in the training data, in new data and for
// another program (inst/export_format.md). FNV-1a over the bytes of the two names, then the mixing of SplitMix64
double place_of_level(const std::string& factor, const std::string& level, int order) {
  std::uint64_t h = 14695981039346656037ULL;
  const auto add = [&h](const std::string& name) {
    for (const char c : name) {
      h = (h ^ static_cast<unsigned char>(c)) * 1099511628211ULL;
    }
    h = (h ^ 255) * 1099511628211ULL;
  };
  add(factor);
  add(level);
  h += static_cast<std::uint64_t>(order) * 0x9E3779B97F4A7C15ULL;
  h = (h ^ (h >> 30)) * 0xBF58476D1CE4E5B9ULL;
  h = (h ^ (h >> 27)) * 0x94D049BB133111EBULL;
  h ^= h >> 31;
  return (static_cast<double>(h >> 12) + 0.5) / 4503599627370496.0;
}

std::string name_of_order(const DataColumn& c, int order) { return c.name + "_order_" + std::to_string(order); }

}  // namespace

ModelMatrix model_matrix(const std::vector<DataColumn>& columns, int n, bool missing_indicators,
                         const std::vector<std::string>* features, int factor_orders) {
  ModelMatrix out;
  out.n = n;
  std::vector<Source> sources;
  for (const DataColumn& c : columns) {
    if (!c.is_factor) {
      sources.push_back({c.name, &c, 0, false, 0, {}});
    }
  }
  std::unordered_map<std::string, int> asked_for;  // how often each name is among the features
  if (features != nullptr) {
    for (const std::string& name : *features) {
      asked_for[name]++;
    }
  }
  std::unordered_map<std::string, int> numbers;  // how often each name is that of a column of numbers
  for (const Source& s : sources) {
    numbers[s.name]++;
  }
  for (const DataColumn& c : columns) {
    if (c.is_factor) {
      const int num_levels = static_cast<int>(c.levels.size());
      int orders = num_levels > 2 ? factor_orders : 0;
      if (features != nullptr) {  // as in the training data
        const auto has_order = [&](int order) {  // a column of numbers can have the name of an order
          const std::string name = name_of_order(c, order);
          const auto asked = asked_for.find(name), number = numbers.find(name);
          return asked != asked_for.end() && asked->second > (number == numbers.end() ? 0 : number->second);
        };
        orders = 0;
        while (has_order(orders + 1)) {
          orders++;
        }
      }
      for (int order = 1; order <= orders; order++) {
        Source s{name_of_order(c, order), &c, 1, false, order, {}};
        for (const std::string& level : c.levels) {
          s.places.push_back(place_of_level(c.name, level, order));
        }
        sources.push_back(std::move(s));
      }
      if (orders > 0) {
        out.factor_lengths.push_back(orders);
        continue;
      }
      for (int l = 1; l <= num_levels; l++) {
        sources.push_back({c.name + "_" + c.levels[l - 1], &c, l, false, 0, {}});
      }
      out.factor_lengths.push_back(num_levels);
    }
  }
  if (missing_indicators) {
    const std::size_t num = sources.size();
    std::unordered_map<std::string, int> num_of_name;
    for (std::size_t s = 0; s < num; s++) {
      num_of_name[sources[s].name]++;
    }
    for (std::size_t s = 0; s < num; s++) {
      check_for_interrupt();
      // of columns that share a name, all of which had an indicator in training, each keeps its own whether it has missing values here or not
      const int same_name = num_of_name[sources[s].name];
      const auto indicators = same_name > 1 ? asked_for.find("M_" + sources[s].name) : asked_for.end();
      bool any = indicators != asked_for.end() && indicators->second == same_name;
      for (int i = 0; i < n && !any && sources[s].order <= 1; i++) {  // once for all orders of a factor
        any = std::isnan(sources[s].value(i));
      }
      if (any) {
        Source indicator = sources[s];
        indicator.name = "M_" + indicator.name;
        indicator.missing_indicator = true;
        sources.push_back(std::move(indicator));
      }
    }
  }

  std::vector<int> num_columns(columns.size(), 0);  // of the factors
  for (const Source& s : sources) {
    num_columns[s.column - columns.data()] += s.level > 0 && !s.missing_indicator ? 1 : 0;
  }

  std::vector<const Source*> wanted;
  if (features == nullptr) {
    for (const Source& s : sources) {
      out.names.push_back(s.name);
      wanted.push_back(&s);
    }
  } else {
    out.names = *features;
    // Columns can share a name: a number "g_a" and the level "a" of the factor "g", or two columns of the data. The sources are in the order
    // of training (the caller has the data's columns in that order), so the k-th feature of a name is the k-th source of it
    std::unordered_map<std::string, std::vector<const Source*>> by_name;
    for (const Source& s : sources) {
      by_name[s.name].push_back(&s);
    }
    std::unordered_set<std::string> known(features->begin(), features->end());
    for (const Source& s : sources) {
      if (known.insert(s.name).second) {
        out.ignored.push_back(s.name);
      }
    }
    std::unordered_map<std::string, std::size_t> taken;
    for (const std::string& name : *features) {
      const std::vector<const Source*>& of_name = by_name[name];
      const std::size_t k = taken[name]++;
      wanted.push_back(k < of_name.size() ? of_name[k] : nullptr);
    }
  }
  out.x.assign(static_cast<std::size_t>(n) * wanted.size(), 0.0);
  for (std::size_t j = 0; j < wanted.size(); j++) {
    const bool of_level = wanted[j] != nullptr && wanted[j]->level > 0;
    out.data_column.push_back(wanted[j] == nullptr ? -1 : static_cast<int>(wanted[j]->column - columns.data()));
    out.num_levels.push_back(of_level ? num_columns[wanted[j]->column - columns.data()] : 0);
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

namespace {

std::string name_beside(const std::string& name, const std::vector<DataColumn>& columns) {
  std::string out = name;
  do {
    out = "x_" + out;
  } while (std::any_of(columns.begin(), columns.end(), [&](const DataColumn& c) { return c.name == out; }));
  return out;
}

bool has(const std::vector<std::string>& names, const std::string& name) { return std::find(names.begin(), names.end(), name) != names.end(); }

}  // namespace

std::vector<DataColumn> beside_added_columns(std::vector<DataColumn> columns, const std::vector<std::string>& reserved) {
  const std::vector<DataColumn> given = columns;
  for (DataColumn& c : columns) {
    if (!c.is_factor && has(reserved, c.name)) {
      c.name = name_beside(c.name, given);
    }
  }
  return columns;
}

std::vector<DataColumn> beside_added_columns_as_in(std::vector<DataColumn> columns, const std::vector<std::string>& features) {
  const std::vector<DataColumn> given = columns;
  for (DataColumn& c : columns) {
    if (!c.is_factor && !has(features, c.name)) {
      const std::string name = name_beside(c.name, given);
      if (has(features, name)) {
        c.name = name;
      }
    }
  }
  return columns;
}

std::vector<int> match_columns(const std::vector<std::string>& training_names, const std::vector<std::string>& given_names) {
  struct Places {  // of the given columns with a name: the first that is not taken, and the last
    int next, last;
  };
  std::unordered_map<std::string, Places> places;
  places.reserve(given_names.size());
  std::vector<int> after(given_names.size(), -1);  // the next column of the same name
  for (int j = 0; j < static_cast<int>(given_names.size()); j++) {
    const auto found = places.emplace(given_names[j], Places{j, j});
    if (!found.second) {
      Places& p = found.first->second;
      after[p.last] = j;
      p.last = j;
    }
  }
  std::vector<int> out;
  out.reserve(training_names.size());
  for (const std::string& name : training_names) {
    const auto found = places.find(name);
    const int j = found == places.end() ? -1 : found->second.next;
    if (j >= 0) {
      found->second.next = after[j];
    }
    out.push_back(j);
  }
  return out;
}

std::string renamed_columns_warning(const std::vector<DataColumn>& columns, const std::vector<DataColumn>& renamed) {
  std::string out;
  for (std::size_t j = 0; j < columns.size(); j++) {
    if (columns[j].name != renamed[j].name) {
      out += (out.empty() ? "" : "\n") + ("The model adds a column \"" + columns[j].name + "\" of its own, so the covariate \"" + columns[j].name + "\" is called \"" + renamed[j].name +
                                         "\" in the model (its trees and variable importances). New data keep the name \"" + columns[j].name + "\".");
    }
  }
  return out;
}

}  // namespace bart
