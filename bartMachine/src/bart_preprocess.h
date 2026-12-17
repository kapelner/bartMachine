#ifndef BARTMACHINE_PREPROCESS_H
#define BARTMACHINE_PREPROCESS_H

#include "bart_core.h"

namespace bart {

// A column of a data frame: numbers, integers (also R's logicals) or a factor
struct DataColumn {
  static constexpr int MISSING_INTEGER = std::numeric_limits<int>::min();  // R's NA
  std::string name;
  const double* numbers = nullptr;
  const int* integers = nullptr;  // of a factor: 1, 2, ..., the number of the level
  bool is_factor = false;
  std::vector<std::string> levels;
  int missing_level = 0;  // the number of the level that means missing, if the factor has one
};

struct ModelMatrix {
  int n = 0;
  std::vector<std::string> names;
  std::vector<double> x;             // n x names.size(), column-major
  std::vector<int> factor_lengths;   // the number of columns of every factor
  std::vector<int> data_column;      // the number (0-based) of the column of the data behind each column; -1: none
  std::vector<int> num_levels;       // for a column of a factor, the number of its levels; else 0
  std::vector<std::string> ignored;  // columns the data give that are not among the features asked for
};

// The numeric matrix the trees split on: the numeric columns, then an indicator "<factor>_<level>" for each level of each factor,
// then, if missing_indicators, "M_<column>" for each of these columns that has missing values. With features (the columns
// of the training data) the matrix has exactly those, in their order; what the data do not give is 0.
ModelMatrix model_matrix(const std::vector<DataColumn>& columns, int n, bool missing_indicators,
                         const std::vector<std::string>* features);

}  // namespace bart

#endif
