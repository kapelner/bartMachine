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
model = bart_machine(X, y; options...)
fitted = predict(model, X)

figure = plot_y_vs_yhat(y, fitted; intervals = calc_credible_intervals(model, X))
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
| QQ plot of the residuals, with the Shapiro-Wilk p-value | [`plot_check_assumption_error_normality`](@ref) | `check_assumption_error_normality()` |
| residuals against fitted values or the response | [`plot_check_assumption_homoskedasticity`](@ref) | `check_assumption_homoskedasticity()` |
| sigma^2 by iteration, the share of trees accepting, the nodes and the depths of the trees: four figures | [`plot_convergence_diagnostics`](@ref) | `plot_convergence_diagnostics()` |
| fitted against actual values, with intervals | [`plot_y_vs_yhat`](@ref) | `plot_y_vs_yhat()` |
| histogram of sigma^2 or sigma | [`plot_sigsqs_histogram`](@ref) | `get_sigsqs(plot_hist = TRUE)` |
| inclusion proportions | [`plot_investigate_var_importance`](@ref) | `investigate_var_importance()` |
| interactions | [`plot_interaction_investigator`](@ref) | `interaction_investigator()` |
| partial dependence | the `figure` of [`pd_plot`](@ref) | `pd_plot()` |
| RMSE by number of trees | [`plot_rmse_by_num_trees`](@ref) | `rmse_by_num_trees()` |
| null distribution of a permutation test | [`plot_cov_importance_test`](@ref) | `cov_importance_test()` |
| local and global selection procedures | [`plot_var_selection_by_permute`](@ref) | `var_selection_by_permute()` |
| calibration of the predictions | [`plot_check_calibration`](@ref) | `check_calibration()` |
| statistics of simulated and observed responses | [`plot_check_posterior_predictive`](@ref) | `check_posterior_predictive()` |
| Brier score over time, survival by risk group: two figures | [`plot_check_survival_predictions`](@ref) | `check_survival_predictions()` |
| overlap, balance, sensitivity: three figures | [`plot_check_causal_assumptions`](@ref) | `check_causal_assumptions()` |
| mean errors of the regions | [`plot_check_systematic_error_regions`](@ref) | `check_systematic_error_regions()` |
| dissimilarity of new and of training rows | [`plot_check_extrapolation`](@ref) | `check_extrapolation()` |

```@example plots
residuals = y .- fitted
shapiro_wilk(residuals)
```

[`check_assumption_error_normality`](@ref) and [`check_assumption_homoskedasticity`](@ref) make the first two of these plots themselves, of the residuals
that they test, as the `figure` of their result. So do the checks of a fitted model, such as [`check_calibration`](@ref).

```@example plots
inclusion = investigate_var_importance(X, y; num_replicates = 3, options..., num_samples = 200)
plot_investigate_var_importance(inclusion)
```
