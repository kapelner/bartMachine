# The drawing helpers of the language packages take R's names

## FINISHED: 2.3.0, The other languages
- [x] **The drawing helpers have R's names too** (asked by the user, 2026-12-23): a function that draws a result, or numbers that one has already, is named after the R function whose plot it draws:
      `Plots.covImportanceTest`, `Plots.investigateVarImportance`, `Plots.interactionInvestigator`, `Plots.varSelectionByPermute`, `Plots.checkAssumptionErrorNormality`,
      `Plots.checkAssumptionHomoskedasticity` and `Plots.sigsqsHistogram` in Java, C#, PHP and Swift; the same in Rust's `plot::`; `plot_cov_importance_test`, ... in Julia and Erlang;
      `PlotCheckAssumption...` and `PlotSigsqsHistogram` in Go; and the kinds of Stata's `bartmachine_graph`. Python, JavaScript, Ruby and MATLAB draw by a method of the result.
