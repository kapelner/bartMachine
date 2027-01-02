#ifndef BART_PLOT_HPP
#define BART_PLOT_HPP

#include "bart.hpp"

#include <cstdint>
#include <string>
#include <vector>

// The plots of the R package, for every language. A builder turns results into a Figure: panels of layers (points, lines, bars, ...) with titles
// and limits, as the R package draws them with ggplot2. A language with graphics of its own draws a figure from its description (to_json());
// the others take the pixels (render()) or a PNG file (png()). Nothing here computes a model: the builders take what the engine gives.
namespace bart {
namespace plot {

enum class Shape { circle, open_circle, cross, star, none };  // R's pch 16, 1, 4 and 8; none: in a legend, a line alone

// One kind of mark. Sizes are ggplot2's: of points in mm (its "size"), of lines in mm (its "linewidth").
struct Layer {
  enum class Kind {
    points,     // at (x, y)
    line,       // through (x, y), in order
    hlines,     // at every y
    vlines,     // at every x
    abline,     // y = intercept + slope x
    segments,   // from (x, y) to (x_end, y_end)
    bars,       // centered at x, from 0 to y, bar_width wide (in units of x)
    errorbars,  // at x, from y to y_end, with caps bar_width wide
    ribbon,     // the area between y and y_end over x
    texts       // labels, centered over the points (x, y)
  };
  Kind kind = Kind::points;
  std::vector<double> x, y, x_end, y_end;
  double intercept = 0, slope = 1;
  std::uint32_t color = 0x000000;       // 0xRRGGBB, of points, lines and outlines
  std::vector<std::uint32_t> colors;    // of every point, if they differ
  std::uint32_t fill = 0x595959;        // of bars and ribbons
  bool outline = false;                 // bars: drawn in color
  Shape shape = Shape::circle;
  std::vector<Shape> shapes;            // of every point, if they differ
  double size = 0.5;
  double alpha = 1;
  bool dashed = false;
  double bar_width = 0.9;
  std::vector<std::string> labels = {};  // of the texts
};

struct Legend {
  std::string title;
  std::vector<std::string> labels;
  std::vector<std::uint32_t> colors;
  std::vector<Shape> shapes;
  bool lines = false;  // the keys show a line too
  std::vector<bool> dashed = {};  // which of them are dashed; empty: none
};

struct Panel {
  std::string title, subtitle, x_label, y_label;  // "\n" breaks a line
  bool minimal = false;                           // ggplot2's theme_minimal(); else theme_gray()
  // limits of the axes before ggplot2's 5% on either side; NaN: from the data
  double x_min = NaN, x_max = NaN, y_min = NaN, y_max = NaN;
  // a discrete x axis: these labels at x = 1, 2, ..., turned by 90 degrees
  std::vector<std::string> categories;
  // a discrete y axis: these labels at y = 1, 2, ..., from below; "\n" breaks a line
  std::vector<std::string> y_categories = {};
  bool y_absolute = false;  // the y axis shows the numbers without their sign
  std::vector<Layer> layers;
  Legend legend;
};

struct Figure {
  std::vector<Panel> panels;  // one above the other

  // The description, for languages that draw it themselves (see bindings/plot/README.md)
  std::string to_json() const;
  // width x height pixels, 4 bytes each (red, green, blue, alpha), row by row from the top. scale enlarges text, marks and lines (2 for screens of
  // high density).
  std::vector<std::uint8_t> render(int width, int height, double scale = 1) const;
  std::vector<std::uint8_t> png(int width, int height, double scale = 1) const;
};

// A PNG file of such pixels
std::vector<std::uint8_t> png_of(const std::uint8_t* rgba, int width, int height);

// The Shapiro-Wilk test of normality (Royston 1995, as R's shapiro.test), for 3 to 5000 numbers
struct ShapiroWilk {
  double w = NaN, p_value = NaN;
};
ShapiroWilk shapiro_wilk(std::vector<double> x);

// ---- The figures of the R package, named after its functions ---------------------------------------------------------------------------

// check_assumption_error_normality(): the normal QQ plot of the residuals, with the p-value of the Shapiro-Wilk test (of 5000 of them, evenly spaced
// in their order, if there are more), and the residuals against the fitted values (x_is_fitted) or against the response
Figure residuals_qq(const std::vector<double>& residuals);
Figure residuals_vs(const std::vector<double>& x, const std::vector<double>& residuals, bool x_is_fitted);

// plot_convergence_diagnostics(): need the record of the sampler (see BartModel::num_iterations)
Figure sigsq_trace(const BartModel& model);
Figure acceptance(const BartModel& model);
Figure tree_num_nodes(const BartModel& model);
Figure tree_depths(const BartModel& model);
// bart_machine_watch(): sigma^2, or the number of leaves of a model without a single one, of every iteration so far, from what ModelBuild::progress(convergence, true)
// gives; the convergence, if it is there, is the subtitle. At most 1000 points per chain. No panels: no chain has begun
Figure build_draws(const Results& progress);

// plot_y_vs_yhat(): intervals 0 none, 1 credible, 2 prediction, with lower and upper their ends
Figure y_vs_yhat(const std::vector<double>& y, const std::vector<double>& y_hat, const std::vector<double>& lower, const std::vector<double>& upper,
                 int intervals, double conf_level, bool in_sample);

// get_sigsqs(plot_hist = TRUE): of the kept draws, or of their square roots
Figure sigsq_histogram(const BartModel& model, double conf_level, bool sigma);

// investigate_var_importance(): the mean and standard deviation over num_replicates models of the inclusion of each feature (replicate_inclusion);
// the num_plot largest (in all three: num_plot 0 or less shows all)
Figure var_importance(const std::vector<std::string>& features, const std::vector<double>& mean, const std::vector<double>& sd, int num_replicates,
                      int num_plot);

// interaction_investigator(): the matrices of replicate_interactions
Figure interactions(const std::vector<std::string>& features, const Interactions& counts, int num_replicates, int num_plot);

// pd_plot(): averages, values.size() x num_samples, of BartModel::partial_dependence at the values (R: quantiles of the feature)
Figure partial_dependence(const std::vector<double>& values, const std::vector<double>& averages, int num_samples, double conf_level,
                          const std::string& feature, bool classification);

// pd_plot() of a multiclass model: averages, values.size() x num_samples x classes, of Multiclass::partial_dependence; a panel per class, one above the other
Figure multiclass_partial_dependence(const std::vector<double>& values, const std::vector<double>& averages, int num_samples,
                                     const std::vector<std::string>& class_labels, double conf_level, const std::string& feature);
// investigate_var_importance() of a multiclass model: mean of Multiclass::inclusion
Figure multiclass_var_importance(const std::vector<std::string>& features, const std::vector<double>& mean, int num_plot);
// cov_importance_test() of a multiclass model: the result of multiclass_permutation_test; title as for permutation_test
Figure multiclass_permutation_test(const PermutationTest& test, const std::string& title);
// and of an ordinal model: of ordinal_permutation_test
Figure ordinal_permutation_test(const PermutationTest& test, const std::string& title);

// rmse_by_num_trees(): rmses, num_replicates x tree_counts.size()
Figure rmse_by_num_trees(const std::vector<int>& tree_counts, const std::vector<double>& rmses, int num_replicates, bool in_sample);

// cov_importance_test() and linearity_test(): title is the first line of R's, e.g. "bartMachine omnibus test for covariate importance"
Figure permutation_test(const PermutationTest& test, bool classification, int num_rows, const std::string& title);

// var_selection_by_permute(): the local and the global procedures, of the num_plot features of largest inclusion that are above 0
Figure variable_selection(const SelectedVariables& selection, int num_plot);

// ---- Of the checks of models (bart_model_checks.hpp; check_figure() calls them with its results): the columns of the tables that bart.h lists -------------

// check_calibration() of classes: the points of the levels one after the other, with the level of each; a panel per level of `levels`
Figure probability_calibration(const std::vector<std::string>& point_level, const std::vector<double>& predicted, const std::vector<double>& observed,
                               const std::vector<double>& lower, const std::vector<double>& upper, const std::vector<std::string>& levels, double conf_level);
// and of other models: the density of the PIT in equal parts of (0, 1) with its band, the coverage of the central intervals, and that of the intervals of
// coverage_level in groups by the size of the prediction (from, to)
Figure predictive_calibration(const std::vector<double>& density, double density_lower, double density_upper, const std::vector<double>& level,
                              const std::vector<double>& coverage, const std::vector<double>& lower, const std::vector<double>& upper, const std::vector<double>& from,
                              const std::vector<double>& to, const std::vector<double>& group_coverage, const std::vector<double>& group_lower,
                              const std::vector<double>& group_upper, double coverage_level, double conf_level);
// check_posterior_predictive(): replicated, sets x statistics; a panel per statistic
Figure posterior_predictive(const std::vector<std::string>& statistic, const std::vector<double>& observed, const std::vector<double>& p_value,
                            const std::vector<double>& replicated);
// check_survival_predictions()
Figure brier_scores(const std::vector<double>& time, const std::vector<double>& brier, const std::vector<double>& brier_km);
Figure risk_groups(const std::vector<std::string>& group, const std::vector<double>& time, const std::vector<double>& predicted, const std::vector<double>& observed,
                   const std::vector<double>& lower, const std::vector<double>& upper, double conf_level);
// check_causal_assumptions()
Figure propensity_overlap(const std::vector<double>& propensity, const std::vector<double>& treatment, const std::string& source);
Figure covariate_balance(const std::vector<std::string>& covariate, const std::vector<double>& difference, const std::vector<double>& weighted_difference,
                         const std::string& estimand);
Figure confounding_sensitivity(const std::string& estimand, double bias_estimate, double bias_interval, double strength_estimate, double sd_y,
                               const std::vector<std::string>& covariate, const std::vector<double>& difference, const std::vector<double>& effect, const std::vector<double>& bias);
// check_systematic_error_regions()
Figure error_regions(const std::vector<std::string>& region, const std::vector<double>& n, const std::vector<double>& mean_error, const std::vector<double>& lower,
                     const std::vector<double>& upper, const std::vector<double>& p_value, double conf_level);
// check_extrapolation()
Figure extrapolation(const std::vector<double>& dissimilarity, const std::vector<double>& flagged, const std::vector<double>& training, double threshold);

// ---- bartMachine(print_tree_illustrations = TRUE): the trees of a posterior sample, side by side ------------------------------------------
// Not a Figure: boxes, lines and labels at places that follow from the trees, in a picture whose size does too.

// Where R draws the nodes, and what it writes at them: a row per node, in the order of BartModel::node_table()
struct TreeLayout {
  std::vector<int> tree, node;     // 0, ..., num_trees - 1, and the position in the tree (0: the root)
  std::vector<double> x;           // the leaves of a tree are at 1, 2, ... from left to right, a split node midway between its daughters
  std::vector<int> depth;          // 0 for the root
  std::vector<int> left;           // the position of the left daughter (the right one is the next); -1 for a leaf
  std::vector<std::string> label;  // the rule "<feature> <= <value>", which sends a row to the left; of a leaf its value, on the scale of the response
                                   // (probit for classification); numbers to 3 significant digits
  int num_trees = 0, deepest = 0;
  int width = 0, height = 0;  // of the picture in pixels, R's: 90 per leaf and one more per tree, at most 30000; 90 per level and two more

  std::string to_json() const;  // bart_tree_layout_json() of bart.h
};
TreeLayout tree_layout(const BartModel& model, int sample);
// The picture as a PNG file (compressed: a file per posterior sample adds up), sample from 0
std::vector<std::uint8_t> tree_illustration(const BartModel& model, int sample);
// R's file name of it: BART_sample_00001.png for sample 0
std::string tree_illustration_name(int sample);
// Writes the pictures of all kept samples into the directory (which exists; files of these names are overwritten). progress gets the share of them done.
void print_tree_illustrations(const BartModel& model, const std::string& directory, const ShareDone& progress = nullptr);
// The line that R prints before, with verbose = TRUE
std::string tree_illustrations_message(const BartModel& model);

}  // namespace plot
}  // namespace bart

#endif
