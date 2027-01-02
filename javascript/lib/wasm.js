// The engine as WebAssembly behind the interface of the addon: every function works on the calling thread, so it has finished when its promise is made.
import { createApi } from "./api.js";

const unwrap = (result) => {
  if ("error" in result) throw Object.assign(new Error(result.error), { code: result.code });
  return result.value;
};
// { promise, stop } of work that is already done
const job = (work) => {
  let promise;
  try {
    promise = Promise.resolve(unwrap(work()));
  } catch (e) {
    promise = Promise.reject(e);
  }
  return { promise, stop() {} };
};

class CoreModel {
  #model;
  constructor(model) {
    this.#model = model;
  }
  free() {
    this.#model.delete();
  }
  check(...args) {
    return job(() => this.#model.check(...args));
  }
  info() {
    return this.#model.info();
  }
  set_labels(labels) {
    unwrap(this.#model.set_labels(labels));
  }
  serialize(version = 0) {
    return unwrap(this.#model.serialize(version));
  }
  sigsqs() {
    return this.#model.sigsqs();
  }
  inclusion_counts(countTrees) {
    return this.#model.inclusion_counts(countTrees);
  }
  inclusion_shares(countTrees) {
    return this.#model.inclusion_shares(countTrees);
  }
  split_probabilities() {
    return this.#model.split_probabilities();
  }
  split_concentrations() {
    return this.#model.split_concentrations();
  }
  new_data_warning(table, rows) {
    return unwrap(this.#model.new_data_warning(table, rows));
  }
  interaction_counts() {
    return this.#model.interaction_counts();
  }
  convergence() {
    return this.#model.convergence();
  }
  predict(...args) {
    return job(() => this.#model.predict(...args));
  }
  posterior(...args) {
    return job(() => this.#model.posterior(...args));
  }
  credible_intervals(...args) {
    return job(() => this.#model.credible_intervals(...args));
  }
  prediction_intervals(...args) {
    return job(() => this.#model.prediction_intervals(...args));
  }
  partial_dependence(...args) {
    return job(() => this.#model.partial_dependence(...args));
  }
  tree_illustration(sample) {
    return unwrap(this.#model.tree_illustration(sample));
  }
  tree_illustrations_message() {
    return this.#model.tree_illustrations_message();
  }
  tree_shapes() {
    return this.#model.tree_shapes();
  }
  record() {
    return this.#model.record();
  }
  summary(labels, probRule) {
    return unwrap(this.#model.summary(labels, probRule));
  }
  num_rows() {
    return this.#model.num_rows();
  }
  summary_values(probRule) {
    return unwrap(this.#model.summary_values(probRule));
  }
  held_out_errors(...args) {
    return unwrap(this.#model.held_out_errors(...args));
  }
  check_homoskedasticity(...args) {
    return job(() => this.#model.check_homoskedasticity(...args));
  }
  check_independence(...args) {
    return job(() => this.#model.check_independence(...args));
  }
  check_error_normality() {
    return unwrap(this.#model.check_error_normality());
  }
  convergence_diagnostics(...args) {
    return job(() => this.#model.convergence_diagnostics(...args));
  }
  leaves(...args) {
    return job(() => this.#model.leaves(...args));
  }
  same_leaf(...args) {
    return job(() => this.#model.same_leaf(...args));
  }
  projection_weights(...args) {
    return job(() => this.#model.projection_weights(...args));
  }
  node_table(...args) {
    return job(() => this.#model.node_table(...args));
  }
  raw() {
    return this.#model;
  }
}

// A model of the models built on the existing fits
class CoreWrapper {
  #model;
  constructor(model) {
    this.#model = model;
  }
  free() {
    this.#model.delete();
  }
  check(...args) {
    return job(() => this.#model.check(...args));
  }
  info() {
    return this.#model.info();
  }
  serialize() {
    return this.#model.serialize();
  }
  summary() {
    return this.#model.summary();
  }
  summary_text() {
    return unwrap(this.#model.summary_text());
  }
  fit_warning() {
    return unwrap(this.#model.fit_warning());
  }
  fit_results() {
    return this.#model.fit_results();
  }
  new_data_warning(table, rows) {
    return unwrap(this.#model.new_data_warning(table, rows));
  }
  causal_effects(...args) {
    return job(() => this.#model.causal_effects(...args));
  }
  event_curves(...args) {
    return job(() => this.#model.event_curves(...args));
  }
  hazard_ratio(...args) {
    return job(() => this.#model.hazard_ratio(...args));
  }
  recurrent(...args) {
    return job(() => this.#model.recurrent(...args));
  }
  hurdle(...args) {
    return job(() => this.#model.hurdle(...args));
  }
  count(...args) {
    return job(() => this.#model.count(...args));
  }
}

// A multiclass model
class CoreMulticlass {
  #model;
  constructor(model) {
    this.#model = model;
  }
  free() {
    this.#model.delete();
  }
  check(...args) {
    return job(() => this.#model.check(...args));
  }
  info() {
    return this.#model.info();
  }
  serialize() {
    return this.#model.serialize();
  }
  fit_results() {
    return this.#model.fit_results();
  }
  new_data_warning(table, rows) {
    return unwrap(this.#model.new_data_warning(table, rows));
  }
  summary() {
    return unwrap(this.#model.summary());
  }
  summary_values() {
    return this.#model.summary_values();
  }
  held_out_errors(...args) {
    return unwrap(this.#model.held_out_errors(...args));
  }
  covariances() {
    return this.#model.covariances();
  }
  inclusion(countTrees) {
    return unwrap(this.#model.inclusion(countTrees));
  }
  partial_dependence(...args) {
    return job(() => this.#model.partial_dependence(...args));
  }
  convergence_diagnostics(...args) {
    return job(() => this.#model.convergence_diagnostics(...args));
  }
  convergence_text(results, maxRowsShown) {
    return unwrap(this.#model.convergence_text(results, maxRowsShown));
  }
  probabilities(...args) {
    return job(() => this.#model.probabilities(...args));
  }
  credible_intervals(...args) {
    return job(() => this.#model.credible_intervals(...args));
  }
}

// A model whose sampler does more than the trees
class CoreExtended {
  #model;
  constructor(model) {
    this.#model = model;
  }
  free() {
    this.#model.delete();
  }
  check(...args) {
    return job(() => this.#model.check(...args));
  }
  info() {
    return this.#model.info();
  }
  serialize() {
    return this.#model.serialize();
  }
  trees() {
    return new CoreModel(this.#model.trees());
  }
  predict(...args) {
    return job(() => this.#model.predict(...args));
  }
  aft_survival(...args) {
    return job(() => this.#model.aft_survival(...args));
  }
  convergence_diagnostics(...args) {
    return job(() => this.#model.convergence_diagnostics(...args));
  }
  partial_dependence(...args) {
    return job(() => this.#model.partial_dependence(...args));
  }
  error_density(...args) {
    return job(() => this.#model.error_density(...args));
  }
  linear_part() {
    return unwrap(this.#model.linear_part());
  }
  cutpoints() {
    return unwrap(this.#model.cutpoints());
  }
  fit_results() {
    return this.#model.fit_results();
  }
  summary() {
    return unwrap(this.#model.summary());
  }
  summary_values() {
    return this.#model.summary_values();
  }
  held_out_errors(...args) {
    return unwrap(this.#model.held_out_errors(...args));
  }
  new_data_warning(table, rows) {
    return unwrap(this.#model.new_data_warning(table, rows));
  }
}

// A Bayesian causal forest
class CoreBcf {
  #model;
  constructor(model) {
    this.#model = model;
  }
  free() {
    this.#model.delete();
  }
  check(...args) {
    return job(() => this.#model.check(...args));
  }
  info() {
    return this.#model.info();
  }
  serialize() {
    return this.#model.serialize();
  }
  summary() {
    return this.#model.summary();
  }
  fit_results() {
    return this.#model.fit_results();
  }
  effects(...args) {
    return job(() => this.#model.effects(...args));
  }
  summary_text() {
    return unwrap(this.#model.summary_text());
  }
  fit_warning() {
    return unwrap(this.#model.fit_warning());
  }
  new_data_warning(table, rows) {
    return unwrap(this.#model.new_data_warning(table, rows));
  }
}

// [model, results, text] of a fit by cross-validation, with the model in its class here
const chosen = (done, Model) => ({ promise: done.promise.then(([model, ...more]) => [new Model(model), ...more]), stop() {} });
const fitted = (done, Model = CoreWrapper) => ({ promise: done.promise.then((model) => new Model(model)), stop() {} });

// A figure of the module, whose methods give { value } or { error }
class CoreFigure {
  #figure;
  constructor(figure) {
    this.#figure = figure;
  }
  json() {
    return this.#figure.json();
  }
  render(...args) {
    return unwrap(this.#figure.render(...args));
  }
  png(...args) {
    return unwrap(this.#figure.png(...args));
  }
}

/** module: what the factory of wasm/bartmachine.mjs resolved to */
export function createWasmApi(module, io) {
  const core = {
    synchronous: true,
    engine_version: module.engine_version,
    default_options: () => module.default_options(),
    deserialize: (bytes) => new CoreModel(unwrap(module.deserialize(bytes))),
    fit(...args) {
      const done = job(() => module.fit(...args));
      return { promise: done.promise.then((model) => new CoreModel(model)), stop() {} };
    },
    replicates(...args) {
      const done = job(() => module.replicates(...args));
      return { promise: done.promise.then((models) => Array.from(models, (model) => new CoreModel(model))), stop() {} };
    },
    k_fold_cv: (...args) => job(() => module.k_fold_cv(...args)),
    regression_k_fold_cv: (...args) => job(() => module.regression_k_fold_cv(...args)),
    fit_cv: (...args) => chosen(job(() => module.fit_cv(...args)), CoreModel),
    fit_extended_cv: (...args) => chosen(job(() => module.fit_extended_cv(...args)), CoreExtended),
    fit_regression_cv(...args) {
      const done = job(() => module.fit_regression_cv(...args));
      return {
        promise: done.promise.then(([model, entries, said, extended]) => [new (extended ? CoreExtended : CoreModel)(model), entries, said, extended]),
        stop() {},
      };
    },
    fit_multiclass_cv: (...args) => chosen(job(() => module.fit_multiclass_cv(...args)), CoreMulticlass),
    select_variables_cv: (...args) => job(() => module.select_variables_cv(...args)),
    fit_messages: (...args) => unwrap(module.fit_messages(...args)),
    cv_try_messages: (...args) => unwrap(module.cv_try_messages(...args)),
    multiclass_fit_messages: (...args) => unwrap(module.multiclass_fit_messages(...args)),
    multiclass_cv_try_messages: (...args) => unwrap(module.multiclass_cv_try_messages(...args)),
    unreliable_means_warning: (...args) => unwrap(module.unreliable_means_warning(...args)),
    permutations_warning: (...args) => unwrap(module.permutations_warning(...args)),
    permutation_test: (...args) => job(() => module.permutation_test(...args)),
    multiclass_permutation_test: (...args) => job(() => module.multiclass_permutation_test(...args)),
    linearity_test: (...args) => job(() => module.linearity_test(...args)),
    select_variables: (...args) => job(() => module.select_variables(...args)),
    replicate_inclusion: (...args) => job(() => module.replicate_inclusion(...args)),
    replicate_interactions: (...args) => job(() => module.replicate_interactions(...args)),
    rmse_by_num_trees: (...args) => job(() => module.rmse_by_num_trees(...args)),
    figure: (kind, a) => new CoreFigure(unwrap(module.figure(kind, a.model ? { ...a, model: a.model.raw() } : a))),
    png_of: (pixels, width, height) => unwrap(module.png_of(pixels, width, height)),
    reduce: (x, n, m, ofRows, mean, skipNan) => unwrap(module.reduce(x, n, m, ofRows, mean, skipNan)),
    average_prediction: (models, table, rows, threads) => job(() => module.average_prediction(models.map((m) => m.raw()), table, rows, threads)),
    regression_errors: (y, prediction) => unwrap(module.regression_errors(y, prediction)),
    quantile_errors: (y, prediction, quantile) => unwrap(module.quantile_errors(y, prediction, quantile)),
    classification_errors: (y, prob, probRule) => unwrap(module.classification_errors(y, prob, probRule)),
    default_wrapper_options: () => module.default_wrapper_options(),
    kind_of: (bytes) => unwrap(module.kind_of(bytes)),
    deserialize_wrapper: (bytes) => new CoreWrapper(unwrap(module.deserialize_wrapper(bytes))),
    fit_causal: (...args) => fitted(job(() => module.fit_causal(...args))),
    fit_events: (...args) => fitted(job(() => module.fit_events(...args))),
    fit_recurrent: (...args) => fitted(job(() => module.fit_recurrent(...args))),
    fit_hurdle: (...args) => fitted(job(() => module.fit_hurdle(...args))),
    fit_count: (...args) => fitted(job(() => module.fit_count(...args))),
    fit_multiclass(...args) {
      const done = job(() => module.fit_multiclass(...args));
      return { promise: done.promise.then((model) => new CoreMulticlass(model)), stop() {} };
    },
    deserialize_multiclass: (bytes) => new CoreMulticlass(unwrap(module.deserialize_multiclass(bytes))),
    fit_extended: (...args) => fitted(job(() => module.fit_extended(...args)), CoreExtended),
    fit_ordinal: (...args) => fitted(job(() => module.fit_ordinal(...args)), CoreExtended),
    ordinal_function: (...args) => job(() => module.ordinal_function(...args)),
    fit_ordinal_cv: (...args) => chosen(job(() => module.fit_ordinal_cv(...args)), CoreExtended),
    ordinal_cv_try_messages: (...args) => unwrap(module.ordinal_cv_try_messages(...args)),
    deserialize_extended: (bytes) => new CoreExtended(unwrap(module.deserialize_extended(bytes))),
    fit_bcf: (...args) => fitted(job(() => module.fit_bcf(...args)), CoreBcf),
    deserialize_bcf: (bytes) => new CoreBcf(unwrap(module.deserialize_bcf(bytes))),
    multiclass_errors: (...args) => unwrap(module.multiclass_errors(...args)),
    check_text: (results, digits) => unwrap(module.check_text(results, digits)),
    check_figures: (results) => unwrap(module.check_figures(results)).map((f) => new CoreFigure(f)),
    finish_posterior_predictive: (...args) => unwrap(module.finish_posterior_predictive(...args)),
    convergence_text: (results, maxRowsShown) => unwrap(module.convergence_text(results, maxRowsShown)),
    summary_with_held_out: (summary, heldOut) => unwrap(module.summary_with_held_out(summary, heldOut)),
    extended_fit_messages: (...args) => unwrap(module.extended_fit_messages(...args)),
    bcf_fit_messages: (options, bcf) => unwrap(module.bcf_fit_messages(options, bcf)),
    assumption_tests: () => module.assumption_tests(),
    summarize_draws: (...args) => unwrap(module.summarize_draws(...args)),
    build_info: () => module.build_info(),
    set_gpu: (gpu) => unwrap(module.set_gpu(gpu)),
    gpu_status: () => module.gpu_status(),
    gpu_devices: () => module.gpu_devices(),
    ols_residuals: (table, y) => unwrap(module.ols_residuals(table, y)),
    model_matrix: (...args) => unwrap(module.model_matrix(...args)),
    permutation_stop_after: (stopAlpha, numPermutations) => unwrap(module.permutation_stop_after(stopAlpha, numPermutations)),
  };
  return createApi(core, io);
}
