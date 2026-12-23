# The plots of every language

The R package draws its plots with ggplot2. The other languages draw the same figures from the same numbers, made by one builder per figure in
`bindings/cpp/bart_plot.cpp` (`bart_plot_*()` in `bindings/c/bart.h`). A figure can then be had in three forms:

| Form | Function | For |
|---|---|---|
| a description in JSON | `bart_figure_json()`, `Figure::to_json()` | Python (matplotlib), MATLAB and Octave, Julia (recipes), Stata: drawn with the language's own graphics |
| pixels, RGBA | `bart_figure_render()`, `Figure::render()` | languages without graphics: wrapped in their native image type (Java `BufferedImage`, Go `image.Image`, Rust `image::RgbaImage`, PHP `GdImage`, ...) |
| a PNG file | `bart_figure_png()`, `Figure::png()` | everyone, to save without an image library |

`cpp_tests/plot_gallery.c` draws every figure to PNG and JSON files (`plot_gallery <directory>`); look at them after a change to the renderer.

| Figure | R function | Builder |
|---|---|---|
| QQ plot of the residuals, with the Shapiro-Wilk p-value | `check_assumption_error_normality()` | `bart_plot_residuals_qq` |
| residuals against fitted values or the response | `check_assumption_homoskedasticity()` | `bart_plot_residuals_vs` |
| sigma^2 by iteration | `plot_convergence_diagnostics()` | `bart_plot_sigsqs` |
| share of trees accepting, by iteration and chain | `plot_convergence_diagnostics()` | `bart_plot_acceptance` |
| nodes and depths of the trees | `plot_convergence_diagnostics()` | `bart_plot_tree_num_nodes`, `bart_plot_tree_depths` |
| fitted against actual values, with credible or prediction intervals | `plot_y_vs_yhat()` | `bart_plot_y_vs_yhat` |
| histogram of sigma^2 or sigma | `get_sigsqs(plot_hist = TRUE)` | `bart_plot_sigsq_histogram` |
| inclusion proportions | `investigate_var_importance()` | `bart_plot_var_importance` |
| interactions | `interaction_investigator()` | `bart_plot_interactions` |
| partial dependence | `pd_plot()` | `bart_plot_partial_dependence` |
| the three of a multiclass model: partial dependence (a panel per class), inclusion proportions, permutation test | `pd_plot()`, `investigate_var_importance()`, `cov_importance_test()` | `bart_plot_multiclass_partial_dependence`, `bart_plot_multiclass_var_importance`, `bart_plot_multiclass_permutation_test` |
| RMSE by number of trees | `rmse_by_num_trees()` | `bart_plot_rmse_by_num_trees` |
| null distribution of a permutation test | `cov_importance_test()`, `linearity_test()` | `bart_plot_permutation_test` |
| local and global selection procedures (two panels) | `var_selection_by_permute()` | `bart_plot_variable_selection` |

The convergence plots need the record of the sampler, which a model has only in the program that built it (`bart_num_iterations()` is 0 after
`bart_load()`), as an imported model in R has none.

## The description

```json
{"panels": [{"title": "...", "subtitle": "...", "x_label": "...", "y_label": "...", "theme": "gray",
             "x_limits": [null, null], "y_limits": [0, 1], "categories": [],
             "layers": [{"type": "points", "x": [...], "y": [...], ...}, ...],
             "legend": null}]}
```

- `panels`: drawn one above the other, sharing the width (the variable selection has two, the partial dependence of a multiclass model one per class).
- Texts may hold `\n`, which breaks the line. Titles are left-aligned, axis labels centered, as in ggplot2.
- `theme`: `"gray"` is ggplot2's `theme_gray()` (gray panel `#EBEBEB`, white grid, tick marks), `"minimal"` its `theme_minimal()` (white, light gray grid,
  no tick marks).
- `x_limits`, `y_limits`: the limits of the axes, `null` where they come from the data. As ggplot2 does, add 5% of the range on either side,
  whether given or from the data.
- `categories`: if not empty, the x axis is discrete: category i (from 1) is at x = i, its label under it turned by 90 degrees, and the axis runs
  from 0.4 to the number of categories + 0.6.
- `legend`: `null`, or `{"title", "lines", "entries": [{"label", "color", "shape"}]}`, to the right of the panel; `lines` true: the keys show a line
  through the mark.

Every layer has all the fields below; each type uses some of them. Colors are `"#RRGGBB"`. Sizes are ggplot2's: `size` of points is their
diameter in mm, of lines and outlines their width in mm (1 mm = 2.845 points, so matplotlib's `markersize` is `2.845 * size` and its `linewidth`
`2.845 * size`). `alpha` is the opacity.

| `type` | Draws | Fields |
|---|---|---|
| `points` | a mark at every (x, y) | `x`, `y`, `color` or `colors` (one per point, if not empty), `shape` or `shapes`, `size`, `alpha` |
| `line` | a line through the points, in order | `x`, `y`, `color`, `size`, `alpha`, `dashed` |
| `hlines` | a horizontal line across the panel at every y | `y`, `color`, `size`, `dashed` |
| `vlines` | a vertical line at every x | `x`, `color`, `size`, `dashed` |
| `abline` | y = intercept + slope x across the panel | `intercept`, `slope`, `color`, `size`, `dashed` |
| `segments` | from (x, y) to (x_end, y_end); an infinite y_end goes to the edge of the panel | `x`, `y`, `x_end`, `y_end`, `color`, `size` |
| `bars` | bars centered at x from 0 to y, `bar_width` wide (in units of x) | `x`, `y`, `bar_width`, `fill`, `outline` (if true, edged in `color` of width `size`) |
| `errorbars` | a vertical line from y to y_end at x, with caps `bar_width` wide | `x`, `y`, `y_end`, `bar_width`, `color`, `size` |
| `ribbon` | the area between y and y_end over x | `x`, `y`, `y_end`, `fill`, `alpha` |

Shapes: `circle` (R's pch 16, filled), `open_circle` (pch 1), `cross` (pch 4, an x), `star` (pch 8, an asterisk). Numbers that are not finite are
`null`; skip such points.

Draw the layers in their order, inside the panel (clipped to it), then the axes and the texts. Every language's tests should draw each figure of the
gallery's JSON files once, so that a change of the description is noticed.

## The renderer

The pixels come from a small rasterizer in `bart_plot.cpp` with anti-aliased lines, marks and bars, and text in DejaVu Sans
(`bindings/cpp/bart_font.h`, made by `make_font.py`; its license is in that file). `scale` (2 for screens of high density) enlarges text, marks and
lines. PNG files are written with stored, uncompressed deflate blocks, which every reader reads; a language that has a PNG encoder may compress the
pixels itself.

The Shapiro-Wilk p-value in the QQ plot is that of R's `shapiro.test()` (Royston's algorithm, `bart_shapiro_wilk()`), the same to all printed digits
in `plot_gallery`. With more than 5000 residuals, 5000 evenly spaced in their order are tested; R samples 5000 at random.
