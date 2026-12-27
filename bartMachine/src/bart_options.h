#ifndef BARTMACHINE_OPTIONS_H
#define BARTMACHINE_OPTIONS_H

#include "bart_core.h"

#include "bart_model.h"
#include "bart_preprocess.h"

namespace bart {

// The weight of every column of the model matrix in the prior of the split variables when the user gives none: the dummies of a
// factor share the weight of one predictor. Empty (all equal) without factors.
std::vector<double> default_weights(const ModelMatrix& matrix);

// The columns of the model matrix that come from a column of the data
std::vector<int> columns_of(const ModelMatrix& matrix, int data_column);

// What the sampler needs to know, from the options and the model matrix. sample_var_y is left to be set from the data.
ModelSpec model_spec(const Options& options, const ModelMatrix& matrix, bool classification, int num_threads);

// The options of a multiclass model (bart_multiclass.h, bart_multinomial.h), whose forests are built with the settings of classification:
// sample_k = -1 (the default) keeps k fixed there, as drawing it was studied for binary classification only. Pass these to model_spec.
inline Options multiclass_options(Options options) {
  if (options.sample_k < 0) {
    options.sample_k = 0;
  }
  return options;
}

// Options::num_samples, with its default filled in
inline int num_samples_of(const Options& options, bool classification_with_sampled_k) {
  return options.num_samples > 0 ? options.num_samples : classification_with_sampled_k ? 1500 : 1000;
}

// The quantile that sets the scale of the prior of sigma^2. Throws if it is numerically zero.
double sigsq_prior_quantile(double nu, double q);

}  // namespace bart

#endif
