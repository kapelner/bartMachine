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
  std::vector<int> num_levels;       // for a column of a factor, the number of columns of this factor; else 0
  std::vector<std::string> ignored;  // columns the data give that are not among the features asked for
};

// The numeric matrix the trees split on: the numeric columns, then an indicator "<factor>_<level>" for each level of each factor,
// then, if missing_indicators, "M_<column>" for each of these columns that has missing values. With features (the columns
// of the training data) the matrix has exactly those, in their order; what the data do not give is 0.
// With factor_orders, a factor with more than two levels has that many columns "<factor>_order_<k>" instead, each with a random number for every level (the same in all records), so that a cut
// sends two random subsets of the levels to the two sides. With features, their names say which factors have them.
ModelMatrix model_matrix(const std::vector<DataColumn>& columns, int n, bool missing_indicators,
                         const std::vector<std::string>* features, int factor_orders = 0);

// Which of the given names is each of the training data's: its index (0-based), -1 if none. Of several columns with the same name the first is the first, and so on
std::vector<int> match_columns(const std::vector<std::string>& training_names, const std::vector<std::string>& given_names);

// A covariate of numbers with the name of a column that the model adds (reserved) is called "x_<name>" in the matrix, with more "x_" if the data have such a column: the
// columns with these names. Only the names in the matrix change: the data, also new data, keep theirs.
std::vector<DataColumn> beside_added_columns(std::vector<DataColumn> columns, const std::vector<std::string>& reserved);
// The same at new rows, for the features of a fit: a column is renamed if the features have its new name and not its own
std::vector<DataColumn> beside_added_columns_as_in(std::vector<DataColumn> columns, const std::vector<std::string>& features);
// What the user is told of it, a line per renamed column; "" if there are none. renamed: what one of the two functions made of the columns
std::string renamed_columns_warning(const std::vector<DataColumn>& columns, const std::vector<DataColumn>& renamed);

}  // namespace bart

#endif
