# Plots

The plots of the R package are made by the engine, one function per figure. A [`Figure`](@ref) shows itself as a picture in a notebook, VS Code or
Pluto; `png_bytes` gives a PNG file and `pixels` an array. With Plots.jl loaded, `plot(figure)` draws it with Plots, from its description, with the
marks, colors and titles that R's plots have, and it can be changed like any other plot.

```@example plots
using BartMachine

part(i, by) = mod(i * by, 1)
X = (x1 = part.(1:200, 0.6180339887), x2 = part.(1:200, 0.7548776662))
y = 5 .* X.x1 .+ part.(1:200, 0.3247179572) .- 0.5
options = (num_chains = 4, seed = 1, num_threads = 1)
model = fit(BartModel, X, y; options...)
fitted = predict(model, X)

figure = plot_y_vs_yhat(y, fitted; intervals = credible_intervals(model, X))
```

```@example plots
file = png_bytes(figure; width = 800, height = 600)     # write("fit.png", file)
length(file), size(pixels(figure; width = 400, height = 300))
```

```@example plots
[panel["title"] for panel in description(figure)["panels"]]
```

| Figure | Function | In R |
|---|---|---|
| QQ plot of the residuals, with the Shapiro-Wilk p-value | [`plot_residuals_qq`](@ref) | `check_assumption_error_normality()` |
| residuals against fitted values or the response | [`plot_residuals`](@ref) | `check_assumption_homoskedasticity()` |
| sigma^2 by iteration | [`plot_sigsqs`](@ref) | `plot_convergence_diagnostics()` |
| share of trees accepting, by iteration and chain | [`plot_acceptance`](@ref) | `plot_convergence_diagnostics()` |
| nodes and depths of the trees | [`plot_tree_num_nodes`](@ref), [`plot_tree_depths`](@ref) | `plot_convergence_diagnostics()` |
| fitted against actual values, with intervals | [`plot_y_vs_yhat`](@ref) | `plot_y_vs_yhat()` |
| histogram of sigma^2 or sigma | [`plot_sigsq_histogram`](@ref) | `get_sigsqs(plot_hist = TRUE)` |
| inclusion proportions | [`plot_var_importance`](@ref) | `investigate_var_importance()` |
| interactions | [`plot_interactions`](@ref) | `interaction_investigator()` |
| partial dependence | [`plot_partial_dependence`](@ref) | `pd_plot()` |
| RMSE by number of trees | [`plot_rmse_by_num_trees`](@ref) | `rmse_by_num_trees()` |
| null distribution of a permutation test | [`plot_permutation_test`](@ref) | `cov_importance_test()` |
| local and global selection procedures | [`plot_variable_selection`](@ref) | `var_selection_by_permute()` |

```@example plots
residuals = y .- fitted
shapiro_wilk(residuals)
```

[`check_assumption_error_normality`](@ref) and [`check_assumption_homoskedasticity`](@ref) make the first two of these plots themselves, of the residuals of the
model at its training data, as the `figure` of their result.

```@example plots
inclusion = replicate_inclusion(X, y; num_replicates = 3, options..., num_samples = 200)
plot_var_importance(inclusion)
```
