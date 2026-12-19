{smcl}
{* *! version 2.3.0-beta  18dec2026}{...}
{* Made by stata/tests/vignette_run.py from stata/tests/vignette_help.smcl and the outputs of bartmachine_vignette.do: do not edit.}{...}
{vieweralsosee "bartmachine" "help bartmachine"}{...}
{viewerjumpto "Features for regression" "bartmachine_vignette##regression"}{...}
{viewerjumpto "Features for classification" "bartmachine_vignette##classification"}{...}
{pstd}
{err:BETA: this package and this vignette run in StataNow 19.5 MP on Linux, where the vignette's numbers equal R's;}
{err:not yet tried in Stata 16 to 18, on Windows or on macOS.} The outputs below are those of the commands of
{cmd:bartmachine_vignette.do} through the Python layer that the ado files call ({cmd:bartmachine_stata.py}), run with a stand-in for Stata's module
{cmd:sfi} by {cmd:stata/tests/vignette_run.py}. The outputs of Stata's own commands (import, generate, summarize, regress, swilk, ttest, tabulate, list)
were computed by that script in Python and are shown in a plain form, not in Stata's layout. Please report what fails, and what works, at {browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 29 31 2}{...}
{p2col:{cmd:bartmachine_vignette} {hline 2}}The vignette of bartMachine in Stata: BART for data analysis, with the examples of R's article{p_end}
{p2colreset}{...}


{title:Introduction}

{pstd}
This is the counterpart, for Stata, of the vignette of the R package bartMachine: Kapelner, A. and J. Bleich (2016), bartMachine: Machine
learning with Bayesian additive regression trees, {it:Journal of Statistical Software} 70(4), {browse "https://doi.org/10.18637/jss.v070.i04"},
brought up to date for version 2.3.0. It has the same sections, data, settings and seeds, with Stata commands. The engine is the same C++ code in
every language, so the numbers below equal those that R's vignette prints; {cmd:stata/tests/vignette_run.py} compares them.{p_end}

{pstd}
Bayesian additive regression trees (BART; Chipman, George and McCulloch 2010) rest on a Bayesian probability model rather than a pure algorithm.
bartMachine adds many features for data analysis: credible and prediction intervals, convergence diagnostics, variable importance and permutation
tests, interaction detection, variable selection, informed priors on covariates, missing data, and models that every language of the package reads.
{help bartmachine} describes the commands of the Stata package; installing it needs Stata 16 or later with its Python integration and the Python
package bartmachine.{p_end}

{pstd}
The code is in {cmd:bartmachine_vignette.do} ({cmd:net get bartmachine} copies it). Run it from the folder {cmd:stata} of a checkout of the
repository, which has the data of R's vignette as CSV files in {cmd:../bindings/vignette/data}: R wrote them with 17 significant digits, and the
simulated data were drawn with R's random numbers, which no other language has. To cite the package or this vignette, cite the article above.{p_end}


{title:Overview of BART}

{pstd}
BART models a response as a sum of many small regression trees plus normal noise, y = T_1(x) + ... + T_m(x) + e. Priors keep every tree small
(a node at depth d splits with probability alpha(1 + d)^(-beta)), shrink the leaf values toward the center of the response (k sets how much), and
put an inverse gamma prior on the variance sigma^2 of the noise (nu and q). A Gibbs sampler draws each tree in turn, given the others, by
Metropolis-Hastings steps that grow, prune or change it, and then sigma^2. The draws after a burn-in are the posterior: their average is the
prediction, and their spread gives credible intervals. For two classes the trees model the probit of the probability of one of them.{p_end}

{pstd}
SMCL cannot show formulas. The overview of BART of R's vignette, with its formulas, is in the Markdown file
{browse "https://github.com/kapelner/bartMachine/blob/master/stata/bartmachine_vignette_theory.md":bartmachine_vignette_theory.md}, beside this
file in the repository (copied there from R's vignette by a script), together with the appendix on the Metropolis-Hastings steps.{p_end}


{title:Speed, threads and chains}

{pstd}
The engine runs a model's Gibbs chains on separate threads, and also the predictions and the many models of cross-validation, the permutation
tests and variable selection. Each chain draws {cmd:samples()}/{cmd:chains()} (rounded up) posterior samples after its own burn-in of
{cmd:burnin()} iterations; the samples of all chains are pooled.{p_end}

{pstd}
In R, the number of cores is set once ({cmd:set_bart_machine_num_cores(4)}), and a model built without {cmd:num_chains} gets one chain per core. In
Stata every command that computes takes {cmd:threads()} (by default all processors), and the number of chains is the option {cmd:chains()}, 1 unless
given. {bf:The number of threads never changes a result; the number of chains does.} R's vignette runs on 4 cores, so every model that R builds with
its default number of chains is built here with {cmd:chains(4)}, and the models that R's functions build with one chain (the models of the folds of
cross-validation for a regression, the models of permuted responses of variable selection) get {cmd:chains(1)}. With {cmd:seed()} and
{cmd:chains()}, a model is the same on every machine, for any number of threads, and in every language. The Break key stops a fit if Stata passes it
to Python (not checked).{p_end}


{marker regression}{...}
{title:Features for regression}

{pstd}
{bf:Computing parameters.} The automobile data (UCI Machine Learning Repository, n = 201) have 25 features and the log price of each car. As R's
vignette, we drop the 41 cars with missing values for now. String variables are factors; a factor has only the levels that its observations have,
as R's after {cmd:na.omit()}.{p_end}

{p 8 12 2}{cmd:. version 16}{p_end}
{p 8 12 2}{cmd:. clear all}{p_end}
{p 8 12 2}{cmd:. set type double}{p_end}
{p 8 12 2}{cmd:. local data "../bindings/vignette/data"}{p_end}
{p 8 12 2}{cmd:. local threads 4}{p_end}
{p 8 12 2}{cmd:. import delimited using "`data'/automobile.csv", clear}{p_end}
{p 8 12 2}{cmd:. egen nmiss = rowmiss(_all)}{p_end}
{p 8 12 2}{cmd:. drop if nmiss > 0}{p_end}
{p 8 12 2}{cmd:. drop nmiss}{p_end}
{p 8 12 2}{cmd:. ds log_price, not}{p_end}
{p 8 12 2}{cmd:. local predictors `r(varlist)'}{p_end}

{pstd}
{bf:Model building.} The defaults: 50 trees, alpha = 0.95, beta = 2, k = 2, q = 0.9, nu = 3, 250 burn-in iterations and 1,000 posterior samples.{p_end}

{p 8 12 2}{cmd:. bartmachine log_price `predictors', seed(1) threads(4) nolog}{p_end}
{p 8 12 2}{cmd:. local features_complete `e(features)'}{p_end}
{p 8 12 2}{cmd:. estimates store default}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      160
    Response: log_price
    Predictors: symboling normalized_losses fuel_type aspiration num_doors body_style wheel_drive engine_location wheel_base length width height curb_weight engine_type num_cylinders engine_size fuel_system bore stroke compression_ratio horsepower peak_rpm city_mpg highway_mpg
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.259   ESS bulk =     12   ESS tail =     77
    note: R-hat is above 1.05; the chains may not agree. Consider a longer burnin() or more samples().
    Model bartmachine is in memory (engine 2.3.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.3.0 for regression
    
    training data size: n = 160 and p = 41 
    built in 0.1 secs on 4 cores, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 0.014 
    avg sigsq estimate after burn-in: 0.00756 
    split R-hat for sigsq: 1.259 (4 chains)  > 1.01: the chains disagree, see bart_machine_convergence_diagnostics() 
    
    in-sample statistics:
     L1 = 7.99 
     L2 = 0.64 
     rmse = 0.06 
     Pseudo-Rsq = 0.9792
    p-val for shapiro-wilk test of normality of residuals: 0.03686 
    p-val for zero-mean noise: 0.98717 


{pstd}
The output of {cmd:bartmachine} ends with R's {cmd:print} of the model, line for line, from the engine: the estimate of sigma^2 by least squares that
sets its prior, the average of the sigma^2 draws, their split R-hat, the errors in the training data, and two tests of the residuals. {cmd:bartmachine}
without a varlist shows it again. The model has 41 features: the numeric variables and one indicator per level of each factor.{p_end}

{p 8 12 2}{cmd:. foreach v of varlist fuel_type aspiration body_style wheel_drive engine_location engine_type fuel_system {c -(}}{p_end}
{p 8 12 2}{cmd:    encode `v', generate(`v'_n)}{p_end}
{p 8 12 2}{cmd:. {c )-}}{p_end}
{p 8 12 2}{cmd:. estimates restore default}{p_end}
{p 8 12 2}{cmd:. bartmachine}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      160
    Response: log_price
    Predictors: symboling normalized_losses fuel_type aspiration num_doors body_style wheel_drive engine_location wheel_base length width height curb_weight engine_type num_cylinders engine_size fuel_system bore stroke compression_ratio horsepower peak_rpm city_mpg highway_mpg
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.259   ESS bulk =     12   ESS tail =     77
    note: R-hat is above 1.05; the chains may not agree. Consider a longer burnin() or more samples().
    Model bartmachine is in memory (engine 2.3.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.3.0 for regression
    
    training data size: n = 160 and p = 41 
    built in 0.1 secs on 4 cores, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 0.014 
    avg sigsq estimate after burn-in: 0.00756 
    split R-hat for sigsq: 1.259 (4 chains)  > 1.01: the chains disagree, see bart_machine_convergence_diagnostics() 
    
    in-sample statistics:
     L1 = 7.99 
     L2 = 0.64 
     rmse = 0.06 
     Pseudo-Rsq = 0.9792
    p-val for shapiro-wilk test of normality of residuals: 0.03686 
    p-val for zero-mean noise: 0.98717 


{pstd}
The split R-hat above 1.01 says that the chains disagree. Normality of the residuals is rejected at the 5% level. (The runner computed swilk's
p-value with R's algorithm; Stata's own swilk may differ slightly.){p_end}

{pstd}
Out-of-sample errors come from cross-validation: {helpb bartmachine_cv} with no grid uses the settings of the model; the folds come from its seed, as
in R's {cmd:k_fold_cv}, and for a regression R's fold models have one chain.{p_end}

{p 8 12 2}{cmd:. bartmachine_cv, folds(10) chains(1) generate(oof) nolog}{p_end}
{p 8 12 2}{cmd:. list oof1 in 1/7}{p_end}
{p 8 12 2}{cmd:. bartmachine_errors log_price oof1}{p_end}
{p 8 12 2}{cmd:. display "L1_err = " %9.5f r(L1_err) "   L2_err = " %9.6f r(L2_err) "   rmse = " %9.6f r(rmse) "   PseudoRsq = " %9.7f r(PseudoRsq)}{p_end}

    Cross-validation: 1 point of the grid, loss: rmse
        1  (the options of the model)               0.1288615
                   oof1
       1.      9.368162
       2.      9.821278
       3.      9.844347
       4.      9.904186
       5.      9.633653
       6.      9.653557
       7.       9.82217
    Errors of oof1 for log_price (160 observations), as R's:
      L1_err = 15.78809   L2_err = 2.656846   rmse = 0.1288615   PseudoRsq = 0.9141678
    L1_err = 15.78809   L2_err = 2.656846   rmse = 0.128862   PseudoRsq = 0.9141678


{pstd}
The pseudo-R-squared is lower out of sample, so the model overfits slightly. The error by number of trees ({helpb bartmachine_rmse}; R's figure
used 200 replicates and up to 5,000 trees, which takes an hour, so the package's defaults are shown) falls quickly up to about 50 trees:{p_end}

{p 8 12 2}{cmd:. bartmachine_rmse, nolog}{p_end}
{p 8 12 2}{cmd:. bartmachine_graph rmse}{p_end}

    RMSE of each replicate (rows) by number of trees (columns)
                     trees5     trees10     trees20     trees30     trees40     trees50    trees100    trees150    trees200
    replicate1       0.2020      0.1520      0.1302      0.1324      0.1765      0.1004      0.1575      0.1385      0.1638
    replicate2       0.1225      0.1591      0.1381      0.1943      0.1593      0.1541      0.1593      0.1937      0.1346
    replicate3       0.1786      0.1331      0.1561      0.1301      0.1389      0.1252      0.1178      0.1316      0.1215
    replicate4       0.1140      0.1432      0.1237      0.1446      0.1533      0.1266      0.1575      0.1473      0.1440


{pstd}
R's {cmd:bartMachineCV} chooses, by the out-of-fold RMSE of 5 folds, among k in {c -(}2, 3, 5{c )-}, (nu, q) in {c -(}(3, 0.90), (3, 0.99), (10, 0.75){c )-}
and 50 or 200 trees. {cmd:bartmachine_cv} computes the same errors: {cmd:nuqgrid()} gives the pairs of nu and q, and settings that differ only in
them share one model per fold, as in R. The winner is then fitted with {cmd:r(best_options)}.{p_end}

{p 8 12 2}{cmd:. bartmachine_cv, kgrid(2 3 5) nuqgrid(3 0.9 3 0.99 10 0.75) treesgrid(50 200) chains(1) nolog}{p_end}
{p 8 12 2}{cmd:. local best `r(best_options)'}{p_end}
{p 8 12 2}{cmd:. display "the winner: `best'"}{p_end}
{p 8 12 2}{cmd:. bartmachine log_price `predictors', `best' seed(1) chains(4) threads(`threads') name(cv) nolog}{p_end}
{p 8 12 2}{cmd:. estimates store cv}{p_end}

    Cross-validation: 18 points of the grid, loss: rmse
        1  k(2) nu(3) q(0.9) trees(50)              0.1402181
        2  k(2) nu(3) q(0.9) trees(200)             0.1283665
        3  k(2) nu(3) q(0.99) trees(50)             0.1402812
        4  k(2) nu(3) q(0.99) trees(200)            0.1283312  <- smallest
        5  k(2) nu(10) q(0.75) trees(50)            0.1400309
        6  k(2) nu(10) q(0.75) trees(200)           0.1288099
        7  k(3) nu(3) q(0.9) trees(50)              0.1397271
        8  k(3) nu(3) q(0.9) trees(200)             0.1349233
        9  k(3) nu(3) q(0.99) trees(50)             0.1397008
       10  k(3) nu(3) q(0.99) trees(200)            0.1348291
       11  k(3) nu(10) q(0.75) trees(50)            0.1396933
       12  k(3) nu(10) q(0.75) trees(200)           0.1351933
       13  k(5) nu(3) q(0.9) trees(50)              0.1493806
       14  k(5) nu(3) q(0.9) trees(200)             0.1506962
       15  k(5) nu(3) q(0.99) trees(50)             0.1492612
       16  k(5) nu(3) q(0.99) trees(200)            0.1506091
       17  k(5) nu(10) q(0.75) trees(50)            0.1493133
       18  k(5) nu(10) q(0.75) trees(200)           0.1504158
    the winner: k(2) nu(3) q(0.99) trees(200)
    
    Bayesian additive regression trees: regression            Number of obs =      160
    Response: log_price
    Predictors: symboling normalized_losses fuel_type aspiration num_doors body_style wheel_drive engine_location wheel_base length width height curb_weight engine_type num_cylinders engine_size fuel_system bore stroke compression_ratio horsepower peak_rpm city_mpg highway_mpg
    Trees = 200   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.057   ESS bulk =     80   ESS tail =    107
    note: R-hat is above 1.05; the chains may not agree. Consider a longer burnin() or more samples().
    Model cv is in memory (engine 2.3.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.3.0 for regression
    
    training data size: n = 160 and p = 41 
    built in 0.7 secs on 1 core, 4 chains, 200 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 0.014 
    avg sigsq estimate after burn-in: 0.00696 
    split R-hat for sigsq: 1.057 (4 chains)  > 1.01: the chains disagree, see bart_machine_convergence_diagnostics() 
    
    in-sample statistics:
     L1 = 7.3 
     L2 = 0.56 
     rmse = 0.06 
     Pseudo-Rsq = 0.9818
    p-val for shapiro-wilk test of normality of residuals: 0.04885 
    p-val for zero-mean noise: 0.98406 

{p 8 12 2}{cmd:. bartmachine_cv, folds(10) chains(1) generate(oofcv) nolog}{p_end}
{p 8 12 2}{cmd:. bartmachine_errors log_price oofcv1}{p_end}
{p 8 12 2}{cmd:. display "L1_err = " %9.5f r(L1_err) "   L2_err = " %9.6f r(L2_err) "   rmse = " %9.6f r(rmse) "   PseudoRsq = " %9.7f r(PseudoRsq)}{p_end}

    Cross-validation: 1 point of the grid, loss: rmse
        1  (the options of the model)               0.122073
    Errors of oofcv1 for log_price (160 observations), as R's:
      L1_err = 15.1241   L2_err = 2.38429   rmse = 0.122073   PseudoRsq = 0.922973
    L1_err = 15.12410   L2_err = 2.384290   rmse = 0.122073   PseudoRsq = 0.9229730


{pstd}
alpha can be cross-validated too. The lowest out-of-fold RMSE at alpha = 0.5 and at the default 0.95:{p_end}

{p 8 12 2}{cmd:. bartmachine_cv, kgrid(2 3 5) nuqgrid(3 0.9 3 0.99 10 0.75) treesgrid(50 200) alphagrid(0.5) chains(1) nolog}{p_end}
{p 8 12 2}{cmd:. display "alpha 0.5:  " %9.7f r(best_loss)}{p_end}
{p 8 12 2}{cmd:. bartmachine_cv, kgrid(2 3 5) nuqgrid(3 0.9 3 0.99 10 0.75) treesgrid(50 200) alphagrid(0.95) chains(1) nolog}{p_end}
{p 8 12 2}{cmd:. display "alpha 0.95: " %9.7f r(best_loss)}{p_end}

    Cross-validation: 18 points of the grid, loss: rmse
        1  alpha(0.5) k(2) nu(3) q(0.9) trees(50)   0.1395367
        2  alpha(0.5) k(2) nu(3) q(0.9) trees(200)  0.1362865
        3  alpha(0.5) k(2) nu(3) q(0.99) trees(50)  0.1393937
        4  alpha(0.5) k(2) nu(3) q(0.99) trees(200) 0.136275  <- smallest
        5  alpha(0.5) k(2) nu(10) q(0.75) trees(50) 0.1400195
        6  alpha(0.5) k(2) nu(10) q(0.75) trees(200) 0.1363267
        7  alpha(0.5) k(3) nu(3) q(0.9) trees(50)   0.1449466
        8  alpha(0.5) k(3) nu(3) q(0.9) trees(200)  0.1447735
        9  alpha(0.5) k(3) nu(3) q(0.99) trees(50)  0.1448934
       10  alpha(0.5) k(3) nu(3) q(0.99) trees(200) 0.1446642
       11  alpha(0.5) k(3) nu(10) q(0.75) trees(50) 0.1450094
       12  alpha(0.5) k(3) nu(10) q(0.75) trees(200) 0.144569
       13  alpha(0.5) k(5) nu(3) q(0.9) trees(50)   0.1530821
       14  alpha(0.5) k(5) nu(3) q(0.9) trees(200)  0.1616269
       15  alpha(0.5) k(5) nu(3) q(0.99) trees(50)  0.1530573
       16  alpha(0.5) k(5) nu(3) q(0.99) trees(200) 0.1615505
       17  alpha(0.5) k(5) nu(10) q(0.75) trees(50) 0.1529453
       18  alpha(0.5) k(5) nu(10) q(0.75) trees(200) 0.1610312
    alpha 0.5:  0.1362750
    Cross-validation: 18 points of the grid, loss: rmse
        1  alpha(0.95) k(2) nu(3) q(0.9) trees(50)  0.1402181
        2  alpha(0.95) k(2) nu(3) q(0.9) trees(200) 0.1283665
        3  alpha(0.95) k(2) nu(3) q(0.99) trees(50) 0.1402812
        4  alpha(0.95) k(2) nu(3) q(0.99) trees(200) 0.1283312  <- smallest
        5  alpha(0.95) k(2) nu(10) q(0.75) trees(50) 0.1400309
        6  alpha(0.95) k(2) nu(10) q(0.75) trees(200) 0.1288099
        7  alpha(0.95) k(3) nu(3) q(0.9) trees(50)  0.1397271
        8  alpha(0.95) k(3) nu(3) q(0.9) trees(200) 0.1349233
        9  alpha(0.95) k(3) nu(3) q(0.99) trees(50) 0.1397008
       10  alpha(0.95) k(3) nu(3) q(0.99) trees(200) 0.1348291
       11  alpha(0.95) k(3) nu(10) q(0.75) trees(50) 0.1396933
       12  alpha(0.95) k(3) nu(10) q(0.75) trees(200) 0.1351933
       13  alpha(0.95) k(5) nu(3) q(0.9) trees(50)  0.1493806
       14  alpha(0.95) k(5) nu(3) q(0.9) trees(200) 0.1506962
       15  alpha(0.95) k(5) nu(3) q(0.99) trees(50) 0.1492612
       16  alpha(0.95) k(5) nu(3) q(0.99) trees(200) 0.1506091
       17  alpha(0.95) k(5) nu(10) q(0.75) trees(50) 0.1493133
       18  alpha(0.95) k(5) nu(10) q(0.75) trees(200) 0.1504158
    alpha 0.95: 0.1283312


{pstd}
The default wins. R's searches of ranges ({cmd:search}) are not in the package. Predictions of the first seven cars:{p_end}

{p 8 12 2}{cmd:. predict yhat_cv in 1/7}{p_end}
{p 8 12 2}{cmd:. list yhat_cv in 1/7}{p_end}

                yhat_cv
       1.      9.487417
       2.      9.773217
       3.      9.801512
       4.      10.05043
       5.      9.673369
       6.      9.693852
       7.       9.90826


{pstd}
{bf:Assumption checking.} The QQ plot of the residuals has the p-value of the Shapiro-Wilk test in its title (R: p = 0.06 for this model), next to the
residuals against the fitted values:{p_end}

{p 8 12 2}{cmd:. bartmachine_graph errors}{p_end}

{pstd}
R's {cmd:linearity_test} builds a model of the residuals of least squares and tests all its predictors by permutation; if the residuals can be
predicted, the relationship is not linear. None of 100 models of permuted residuals predicted them as well, the smallest p-value possible:{p_end}

{p 8 12 2}{cmd:. quietly regress log_price symboling normalized_losses num_doors wheel_base length width height curb_weight num_cylinders engine_size bore stroke compression_ratio horsepower peak_rpm city_mpg highway_mpg i.fuel_type_n i.aspiration_n i.body_style_n i.wheel_drive_n i.engine_location_n i.engine_type_n i.fuel_system_n}{p_end}
{p 8 12 2}{cmd:. predict ols_res, residuals}{p_end}
{p 8 12 2}{cmd:. bartmachine ols_res `predictors', seed(1) chains(4) threads(`threads') name(linearity) nolog}{p_end}
{p 8 12 2}{cmd:. bartmachine_permtest, nolog}{p_end}
{p 8 12 2}{cmd:. estimates restore cv}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      160
    Response: ols_res
    Predictors: symboling normalized_losses fuel_type aspiration num_doors body_style wheel_drive engine_location wheel_base length width height curb_weight engine_type num_cylinders engine_size fuel_system bore stroke compression_ratio horsepower peak_rpm city_mpg highway_mpg
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.035   ESS bulk =     88   ESS tail =    512
    Model linearity is in memory (engine 2.3.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.3.0 for regression
    
    training data size: n = 160 and p = 41 
    built in 0.2 secs on 1 core, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 0.014 
    avg sigsq estimate after burn-in: 0.01047 
    split R-hat for sigsq: 1.035 (4 chains)  > 1.01: the chains disagree, see bart_machine_convergence_diagnostics() 
    
    in-sample statistics:
     L1 = 11.78 
     L2 = 1.38 
     rmse = 0.09 
     Pseudo-Rsq = 0.3735
    p-val for shapiro-wilk test of normality of residuals: 0.82699 
    p-val for zero-mean noise: 0.9999 
    Permutation test of all predictors
      pseudo R-squared of the model: 0.3735
      permutations: 100    p-value: 0.0099


{pstd}
(R computes the residuals of least squares in its engine; {cmd:regress} can differ in the last digits, which changes no number shown.) The graphs of
convergence: sigma^2, the share of accepted proposals, and the number of nodes and depth of the trees, by iteration:{p_end}

{p 8 12 2}{cmd:. bartmachine_graph convergence}{p_end}

{pstd}
{bf:Multiple chains and convergence diagnostics.} With {cmd:dispersedstarts}, each chain starts from trees drawn from the prior. On the Friedman
function with n = 500 and 10 predictors, five of them noise, the chains clearly disagree after the default burn-in. R's
{cmd:bart_machine_convergence_diagnostics} also reports the number of leaves, f(x) at 50 rows and Geweke's z-scores; the package has the R-hat and
effective sample sizes of sigma^2 (for a classification: of the number of leaves) only.{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/friedman_chains.csv", clear}{p_end}
{p 8 12 2}{cmd:. bartmachine y x1-x10, chains(4) dispersedstarts seed(1) threads(`threads') name(fr) nolog}{p_end}
{p 8 12 2}{cmd:. estimates store fr}{p_end}
{p 8 12 2}{cmd:. bartmachine_graph convergence}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      500
    Response: y
    Predictors: x1 x2 x3 x4 x5 x6 x7 x8 x9 x10
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.177   ESS bulk =     16   ESS tail =     42
    note: R-hat is above 1.05; the chains may not agree. Consider a longer burnin() or more samples().
    Model fr is in memory (engine 2.3.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.3.0 for regression
    
    Dispersed starting trees ON
    training data size: n = 500 and p = 10 
    built in 0.2 secs on 1 core, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 5.488 
    avg sigsq estimate after burn-in: 1.11491 
    split R-hat for sigsq: 1.177 (4 chains)  > 1.01: the chains disagree, see bart_machine_convergence_diagnostics() 
    
    in-sample statistics:
     L1 = 325.92 
     L2 = 324.67 
     rmse = 0.81 
     Pseudo-Rsq = 0.9729
    p-val for shapiro-wilk test of normality of residuals: 0.9415 
    p-val for zero-mean noise: 0.99572 


{pstd}
{cmd:thin(20)} keeps every 20th iteration after burn-in: R-hat falls and the effective sample sizes rise, with the same 1,000 draws.
{cmd:warmstart(5)} builds every tree anew from its root in the first 5 iterations, a faster way to a good start.{p_end}

{p 8 12 2}{cmd:. bartmachine y x1-x10, chains(4) dispersedstarts thin(20) seed(1) threads(`threads') name(thin) nolog}{p_end}
{p 8 12 2}{cmd:. display "R-hat " %4.2f e(rhat) "   ESS bulk " %6.2f e(ess_bulk) "   ESS tail " %6.2f e(ess_tail)}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      500
    Response: y
    Predictors: x1 x2 x3 x4 x5 x6 x7 x8 x9 x10
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.174   ESS bulk =     16   ESS tail =     69
    note: R-hat is above 1.05; the chains may not agree. Consider a longer burnin() or more samples().
    Model thin is in memory (engine 2.3.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.3.0 for regression
    
    Dispersed starting trees ON
    Thinning ON: 1 of every 20 sweeps after burn-in kept
    training data size: n = 500 and p = 10 
    built in 2.3 secs on 1 core, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 5.488 
    avg sigsq estimate after burn-in: 0.99215 
    split R-hat for sigsq: 1.174 (4 chains)  > 1.01: the chains disagree, see bart_machine_convergence_diagnostics() 
    
    in-sample statistics:
     L1 = 302.2 
     L2 = 279.73 
     rmse = 0.75 
     Pseudo-Rsq = 0.9767
    p-val for shapiro-wilk test of normality of residuals: 0.75164 
    p-val for zero-mean noise: 0.99997 
    R-hat 1.17   ESS bulk 16.20   ESS tail 68.51


{pstd}
{bf:Credible intervals and prediction intervals.} For the 100th car, a 95% credible interval of f(x) and a 95% prediction interval of a new
response, which includes the noise:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/automobile.csv", clear}{p_end}
{p 8 12 2}{cmd:. egen nmiss = rowmiss(_all)}{p_end}
{p 8 12 2}{cmd:. drop if nmiss > 0}{p_end}
{p 8 12 2}{cmd:. drop nmiss}{p_end}
{p 8 12 2}{cmd:. estimates restore cv}{p_end}
{p 8 12 2}{cmd:. predict ci_lo ci_hi in 100, credible}{p_end}
{p 8 12 2}{cmd:. list ci_lo ci_hi in 100}{p_end}

                  ci_lo         ci_hi
     100.      8.745834      8.990288

{p 8 12 2}{cmd:. predict pi_lo pi_hi in 100, prediction}{p_end}
{p 8 12 2}{cmd:. list pi_lo pi_hi in 100}{p_end}

                  pi_lo         pi_hi
     100.      8.660736      9.066815


{pstd}
On 10,000 new observations of the Friedman function (drawn by R), how often the intervals of the model with four chains contain the true f(x)
and the new response:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/friedman_intervals_test.csv", clear}{p_end}
{p 8 12 2}{cmd:. estimates restore fr}{p_end}
{p 8 12 2}{cmd:. predict ci_lo ci_hi, credible}{p_end}
{p 8 12 2}{cmd:. generate covered = ci_lo <= f & f <= ci_hi}{p_end}
{p 8 12 2}{cmd:. summarize covered}{p_end}

        Variable |        Obs        Mean    Std. dev.       Min        Max
         covered |      10000      0.9733   0.1612132          0          1

{p 8 12 2}{cmd:. predict pi_lo pi_hi, prediction}{p_end}
{p 8 12 2}{cmd:. generate covered_y = pi_lo <= y & y <= pi_hi}{p_end}
{p 8 12 2}{cmd:. summarize covered_y}{p_end}

        Variable |        Obs        Mean    Std. dev.       Min        Max
       covered_y |      10000      0.9705   0.1692117          0          1

{p 8 12 2}{cmd:. bartmachine_graph yvsyhat in 1/500, intervals(prediction) outofsample}{p_end}
{p 8 12 2}{cmd:. preserve}{p_end}
{p 8 12 2}{cmd:. replace y = f}{p_end}
{p 8 12 2}{cmd:. bartmachine_graph yvsyhat in 1/500, intervals(credible) outofsample}{p_end}
{p 8 12 2}{cmd:. restore}{p_end}

{pstd}
{bf:Use several chains for intervals:} with one chain and 50 trees, 95% credible intervals contained f(x) only 85% to 89% of the time in R's
simulations, against 97% with {cmd:chains(4)}.{p_end}

{pstd}
{bf:Variable importance.} Inclusion proportions, averaged over 20 models of 20 trees:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/automobile.csv", clear}{p_end}
{p 8 12 2}{cmd:. egen nmiss = rowmiss(_all)}{p_end}
{p 8 12 2}{cmd:. drop if nmiss > 0}{p_end}
{p 8 12 2}{cmd:. drop nmiss}{p_end}
{p 8 12 2}{cmd:. bartmachine log_price `predictors', `best' seed(1) chains(4) threads(`threads') name(cv) nolog}{p_end}
{p 8 12 2}{cmd:. bartmachine_importance, replicates(20) trees(20) nolog}{p_end}
{p 8 12 2}{cmd:. bartmachine_graph importance}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      160
    Response: log_price
    Predictors: symboling normalized_losses fuel_type aspiration num_doors body_style wheel_drive engine_location wheel_base length width height curb_weight engine_type num_cylinders engine_size fuel_system bore stroke compression_ratio horsepower peak_rpm city_mpg highway_mpg
    Trees = 200   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.057   ESS bulk =     80   ESS tail =    107
    note: R-hat is above 1.05; the chains may not agree. Consider a longer burnin() or more samples().
    Model cv is in memory (engine 2.3.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.3.0 for regression
    
    training data size: n = 160 and p = 41 
    built in 0.6 secs on 1 core, 4 chains, 200 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 0.014 
    avg sigsq estimate after burn-in: 0.00696 
    split R-hat for sigsq: 1.057 (4 chains)  > 1.01: the chains disagree, see bart_machine_convergence_diagnostics() 
    
    in-sample statistics:
     L1 = 7.3 
     L2 = 0.56 
     rmse = 0.06 
     Pseudo-Rsq = 0.9818
    p-val for shapiro-wilk test of normality of residuals: 0.04885 
    p-val for zero-mean noise: 0.98406 
    Inclusion proportions: mean and standard deviation over the models
                                   mean          sd
                 symboling       0.0160      0.0070
         normalized_losses       0.0359      0.0089
                 num_doors       0.0238      0.0082
                wheel_base       0.0372      0.0136
                    length       0.0696      0.0184
                     width       0.0778      0.0150
                    height       0.0261      0.0102
               curb_weight       0.0860      0.0240
             num_cylinders       0.0338      0.0088
               engine_size       0.0395      0.0163
                      bore       0.0246      0.0106
                    stroke       0.0362      0.0160
         compression_ratio       0.0294      0.0135
                horsepower       0.0847      0.0171
                  peak_rpm       0.0485      0.0188
                  city_mpg       0.0638      0.0195
               highway_mpg       0.0421      0.0151
          fuel_type_diesel       0.0130      0.0058
             fuel_type_gas       0.0123      0.0063
            aspiration_std       0.0198      0.0074
          aspiration_turbo       0.0196      0.0077
    body_style_convertible       0.0436      0.0070
        body_style_hardtop       0.0049      0.0046
      body_style_hatchback       0.0017      0.0009
          body_style_sedan       0.0015      0.0008
          body_style_wagon       0.0012      0.0008
           wheel_drive_4wd       0.0049      0.0028
           wheel_drive_fwd       0.0151      0.0106
           wheel_drive_rwd       0.0203      0.0114
     engine_location_front       0.0000      0.0000
          engine_type_dohc       0.0053      0.0050
             engine_type_l       0.0118      0.0065
           engine_type_ohc       0.0154      0.0081
          engine_type_ohcf       0.0046      0.0034
          engine_type_ohcv       0.0049      0.0034
          fuel_system_1bbl       0.0022      0.0019
          fuel_system_2bbl       0.0030      0.0027
           fuel_system_idi       0.0037      0.0031
           fuel_system_mfi       0.0040      0.0030
          fuel_system_mpfi       0.0080      0.0065
          fuel_system_spdi       0.0042      0.0035


{pstd}
With {cmd:counttrees}, the share of the trees that use a predictor (R: {cmd:type = "trees"}):{p_end}

{p 8 12 2}{cmd:. bartmachine_importance, replicates(5) trees(20) counttrees nolog}{p_end}
{p 8 12 2}{cmd:. matrix list r(importance), format(%5.3f)}{p_end}

    Inclusion proportions: mean and standard deviation over the models
                                   mean          sd
                 symboling       0.0130      0.0050
         normalized_losses       0.0296      0.0070
                 num_doors       0.0225      0.0089
                wheel_base       0.0414      0.0137
                    length       0.0614      0.0073
                     width       0.0740      0.0206
                    height       0.0198      0.0062
               curb_weight       0.0887      0.0326
             num_cylinders       0.0356      0.0110
               engine_size       0.0456      0.0205
                      bore       0.0206      0.0077
                    stroke       0.0342      0.0214
         compression_ratio       0.0323      0.0199
                horsepower       0.0888      0.0177
                  peak_rpm       0.0435      0.0129
                  city_mpg       0.0671      0.0159
               highway_mpg       0.0426      0.0079
          fuel_type_diesel       0.0116      0.0063
             fuel_type_gas       0.0125      0.0058
            aspiration_std       0.0204      0.0093
          aspiration_turbo       0.0221      0.0127
    body_style_convertible       0.0447      0.0086
        body_style_hardtop       0.0082      0.0080
      body_style_hatchback       0.0014      0.0008
          body_style_sedan       0.0013      0.0013
          body_style_wagon       0.0007      0.0003
           wheel_drive_4wd       0.0033      0.0016
           wheel_drive_fwd       0.0196      0.0182
           wheel_drive_rwd       0.0194      0.0112
     engine_location_front       0.0000      0.0000
          engine_type_dohc       0.0067      0.0066
             engine_type_l       0.0123      0.0059
           engine_type_ohc       0.0222      0.0111
          engine_type_ohcf       0.0053      0.0034
          engine_type_ohcv       0.0041      0.0038
          fuel_system_1bbl       0.0022      0.0009
          fuel_system_2bbl       0.0026      0.0032
           fuel_system_idi       0.0025      0.0009
           fuel_system_mfi       0.0030      0.0010
          fuel_system_mpfi       0.0092      0.0079
          fuel_system_spdi       0.0043      0.0041
                                   mean          sd
                 symboling        0.013       0.005
         normalized_losses        0.030       0.007
                 num_doors        0.023       0.009
                wheel_base        0.041       0.014
                    length        0.061       0.007
                     width        0.074       0.021
                    height        0.020       0.006
               curb_weight        0.089       0.033
             num_cylinders        0.036       0.011
               engine_size        0.046       0.021
                      bore        0.021       0.008
                    stroke        0.034       0.021
         compression_ratio        0.032       0.020
                horsepower        0.089       0.018
                  peak_rpm        0.044       0.013
                  city_mpg        0.067       0.016
               highway_mpg        0.043       0.008
          fuel_type_diesel        0.012       0.006
             fuel_type_gas        0.012       0.006
            aspiration_std        0.020       0.009
          aspiration_turbo        0.022       0.013
    body_style_convertible        0.045       0.009
        body_style_hardtop        0.008       0.008
      body_style_hatchback        0.001       0.001
          body_style_sedan        0.001       0.001
          body_style_wagon        0.001       0.000
           wheel_drive_4wd        0.003       0.002
           wheel_drive_fwd        0.020       0.018
           wheel_drive_rwd        0.019       0.011
     engine_location_front        0.000       0.000
          engine_type_dohc        0.007       0.007
             engine_type_l        0.012       0.006
           engine_type_ohc        0.022       0.011
          engine_type_ohcf        0.005       0.003
          engine_type_ohcv        0.004       0.004
          fuel_system_1bbl        0.002       0.001
          fuel_system_2bbl        0.003       0.003
           fuel_system_idi        0.002       0.001
           fuel_system_mfi        0.003       0.001
          fuel_system_mpfi        0.009       0.008
          fuel_system_spdi        0.004       0.004


{pstd}
{bf:Variable effects.} {helpb bartmachine_permtest} permutes a column (or several together, as one), fits the model again, and repeats; the p-value
is the share of the samples, the model's own counted, whose pseudo-R-squared is at least as large. Without variables, the response is permuted,
which tests all of them. {cmd:width} (R: p = 0.98) and {cmd:body_style} (0.41) are not significant, the ten most important variables together are
(0.03), but not strongly, because the statistic is the in-sample pseudo-R-squared, and the omnibus test is (below 0.01). R's {cmd:stop_alpha} is not
in the package.{p_end}

{p 8 12 2}{cmd:. bartmachine_permtest width, nolog}{p_end}
{p 8 12 2}{cmd:. bartmachine_graph permtest}{p_end}
{p 8 12 2}{cmd:. bartmachine_permtest body_style, nolog}{p_end}
{p 8 12 2}{cmd:. bartmachine_graph permtest}{p_end}
{p 8 12 2}{cmd:. bartmachine_permtest width curb_weight city_mpg length horsepower body_style engine_size highway_mpg peak_rpm wheel_base, nolog}{p_end}
{p 8 12 2}{cmd:. bartmachine_graph permtest}{p_end}
{p 8 12 2}{cmd:. bartmachine_permtest, nolog}{p_end}
{p 8 12 2}{cmd:. bartmachine_graph permtest}{p_end}

    Permutation test of width
      pseudo R-squared of the model: 0.9818
      permutations: 100    p-value: 0.9802
    Permutation test of body_style
      pseudo R-squared of the model: 0.9818
      permutations: 100    p-value: 0.5248
    Permutation test of width curb_weight city_mpg length horsepower body_style engine_size highway_mpg peak_rpm wheel_base
      pseudo R-squared of the model: 0.9818
      permutations: 100    p-value: 0.0297
    Permutation test of all predictors
      pseudo R-squared of the model: 0.9818
      permutations: 100    p-value: 0.0099


{pstd}
{bf:Partial dependence.} The average prediction when a variable is set to each of its 5%, 10%, 20%, ..., 90% and 95% quantiles in all observations,
with a credible band. Over that range of {cmd:horsepower}, the price rises from about $9,390 to $11,580 (R's text):{p_end}

{p 8 12 2}{cmd:. bartmachine_pd horsepower}{p_end}
{p 8 12 2}{cmd:. matrix PD = r(pd)}{p_end}
{p 8 12 2}{cmd:. display "the price at the 5% quantile: " %6.0f exp(PD[1,2]) ", at the 95% quantile: " %6.0f exp(PD[rowsof(PD),2])}{p_end}
{p 8 12 2}{cmd:. bartmachine_graph pd}{p_end}
{p 8 12 2}{cmd:. bartmachine_pd stroke}{p_end}
{p 8 12 2}{cmd:. bartmachine_graph pd}{p_end}

    Partial dependence on horsepower: posterior mean and 95% credible interval
                    value        mean       lower       upper
          v1      61.9000      9.1479      9.0381      9.2354
          v2      68.0000      9.1578      9.0702      9.2360
          v3      68.8000      9.1714      9.0725      9.2479
          v4      70.0000      9.1814      9.0789      9.2561
          v5      83.2000      9.1886      9.1177      9.2555
          v6      88.0000      9.1977      9.1310      9.2708
          v7      98.2000      9.2817      9.2101      9.3538
          v8     110.3000      9.2736      9.1962      9.3418
          v9     116.0000      9.2860      9.1969      9.3768
         v10     145.7000      9.3415      9.2233      9.4686
         v11     160.0000      9.3568      9.2361      9.4908
    the price at the 5% quantile: 9394, at the 95% quantile: 11577
    Partial dependence on stroke: posterior mean and 95% credible interval
                    value        mean       lower       upper
          v1       2.6400      9.2872      9.2047      9.3761
          v2       2.8630      9.2789      9.2053      9.3569
          v3       3.0700      9.2619      9.1970      9.3282
          v4       3.1500      9.2523      9.1848      9.3169
          v5       3.2300      9.2218      9.1464      9.2802
          v6       3.2700      9.2222      9.1611      9.2766
          v7       3.3660      9.2188      9.1668      9.2770
          v8       3.4000      9.2255      9.1770      9.2880
          v9       3.4600      9.2142      9.1509      9.2702
         v10       3.5220      9.2254      9.1480      9.3084
         v11       3.5800      9.2318      9.1516      9.3164


{pstd}
{bf:Incorporating missing data.} With {cmd:usemissing}, the trees send missing values left or right; {cmd:missingindicators} adds an indicator of
missingness for each column with missing values. All 201 cars:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/automobile.csv", clear}{p_end}
{p 8 12 2}{cmd:. bartmachine log_price `predictors', usemissing missingindicators seed(1) threads(4) name(missing) nolog}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      201
    Response: log_price
    Predictors: symboling normalized_losses fuel_type aspiration num_doors body_style wheel_drive engine_location wheel_base length width height curb_weight engine_type num_cylinders engine_size fuel_system bore stroke compression_ratio horsepower peak_rpm city_mpg highway_mpg
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.409   ESS bulk =      9   ESS tail =     42
    note: R-hat is above 1.05; the chains may not agree. Consider a longer burnin() or more samples().
    Model missing is in memory (engine 2.3.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.3.0 for regression
    
    Missing data feature ON
    training data size: n = 201 and p = 50 
    built in 0.1 secs on 4 cores, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 0.016 
    avg sigsq estimate after burn-in: 0.00879 
    split R-hat for sigsq: 1.409 (4 chains)  > 1.01: the chains disagree, see bart_machine_convergence_diagnostics() 
    
    in-sample statistics:
     L1 = 10.9 
     L2 = 0.95 
     rmse = 0.07 
     Pseudo-Rsq = 0.9811
    p-val for shapiro-wilk test of normality of residuals: 0.22953 
    p-val for zero-mean noise: 0.94426 


{pstd}
R also prints its least-squares estimate of sigma^2 (0.016), for which its engine replaces a missing value by the mean of its column; {cmd:regress}
leaves such observations out, so it is not shown here. The nine new features:{p_end}

{p 8 12 2}{cmd:. local new_features `e(features)'}{p_end}
{p 8 12 2}{cmd:. local new : list new_features - features_complete}{p_end}
{p 8 12 2}{cmd:. display "`new'"}{p_end}

    engine_location_rear engine_type_rotor fuel_system_4bbl fuel_system_spfi M_normalized_losses M_bore M_stroke M_horsepower M_peak_rpm


{pstd}
Missingness widens the credible intervals. Without the indicators, for the 20th car, and with its {cmd:curb_weight} and {cmd:symboling} missing:{p_end}

{p 8 12 2}{cmd:. bartmachine log_price `predictors', usemissing seed(1) chains(4) threads(`threads') name(missing2) nolog}{p_end}
{p 8 12 2}{cmd:. predict lo hi in 20, credible}{p_end}
{p 8 12 2}{cmd:. list lo hi in 20}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      201
    Response: log_price
    Predictors: symboling normalized_losses fuel_type aspiration num_doors body_style wheel_drive engine_location wheel_base length width height curb_weight engine_type num_cylinders engine_size fuel_system bore stroke compression_ratio horsepower peak_rpm city_mpg highway_mpg
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.060   ESS bulk =     50   ESS tail =    149
    note: R-hat is above 1.05; the chains may not agree. Consider a longer burnin() or more samples().
    Model missing2 is in memory (engine 2.3.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.3.0 for regression
    
    Missing data feature ON
    training data size: n = 201 and p = 45 
    built in 0.2 secs on 1 core, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 0.017 
    avg sigsq estimate after burn-in: 0.00923 
    split R-hat for sigsq: 1.060 (4 chains)  > 1.01: the chains disagree, see bart_machine_convergence_diagnostics() 
    
    in-sample statistics:
     L1 = 11.2 
     L2 = 1.01 
     rmse = 0.07 
     Pseudo-Rsq = 0.98
    p-val for shapiro-wilk test of normality of residuals: 0.58793 
    p-val for zero-mean noise: 0.96847 
                     lo            hi
      20.      8.618263       8.89807

{p 8 12 2}{cmd:. preserve}{p_end}
{p 8 12 2}{cmd:. replace curb_weight = . in 20}{p_end}
{p 8 12 2}{cmd:. replace symboling = . in 20}{p_end}
{p 8 12 2}{cmd:. predict lo_m hi_m in 20, credible}{p_end}
{p 8 12 2}{cmd:. list lo_m hi_m in 20}{p_end}
{p 8 12 2}{cmd:. restore}{p_end}

                   lo_m          hi_m
      20.      8.611626      9.314665


{pstd}
{bf:Variable selection.} The procedures of Bleich et al. (2014) by the local, the global max and the global SE rule:{p_end}

{p 8 12 2}{cmd:. bartmachine_select, chains(1) nolog}{p_end}
{p 8 12 2}{cmd:. bartmachine_graph select}{p_end}

    Variables selected (features of the model: a factor has one per level)
      local rule:      body_style_convertible engine_type_l
      global SE rule:  (none)
      global max rule: (none)


{pstd}
R's {cmd:var_selection_by_permute_cv}, which chooses a rule by cross-validation, is not in the package.{p_end}

{pstd}
{bf:Informed prior information on covariates.} On the Friedman function with 5 useful and 95 useless predictors, the five useful ones get ten times
the weight ({cmd:covpriorvec()}); {cmd:sparse} learns the weights instead (Linero 2018). The RMSE on 500 test observations:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/friedman_informed_train.csv", clear}{p_end}
{p 8 12 2}{cmd:. local prior : display _dup(5) "10 " _dup(95) "1 "}{p_end}
{p 8 12 2}{cmd:. bartmachine y x1-x100, nosparse seed(1) chains(4) threads(`threads') name(uninformed) nolog}{p_end}
{p 8 12 2}{cmd:. estimates store uninformed}{p_end}
{p 8 12 2}{cmd:. bartmachine y x1-x100, covpriorvec(`prior') nosparse seed(1) chains(4) threads(`threads') name(informed) nolog}{p_end}
{p 8 12 2}{cmd:. estimates store informed}{p_end}
{p 8 12 2}{cmd:. bartmachine y x1-x100, sparse seed(1) chains(4) threads(`threads') name(sparse) nolog}{p_end}
{p 8 12 2}{cmd:. estimates store sparse}{p_end}
{p 8 12 2}{cmd:. import delimited using "`data'/friedman_informed_test.csv", clear}{p_end}
{p 8 12 2}{cmd:. estimates restore uninformed}{p_end}
{p 8 12 2}{cmd:. predict yhat_u}{p_end}
{p 8 12 2}{cmd:. bartmachine_errors y yhat_u}{p_end}
{p 8 12 2}{cmd:. display "RMSE, uninformed: " %9.7f r(rmse)}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      500
    Response: y
    Predictors: x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15 x16 x17 x18 x19 x20 x21 x22 x23 x24 x25 x26 x27 x28 x29 x30 x31 x32 x33 x34 x35 x36 x37 x38 x39 x40 x41 x42 x43 x44 x45 x46 x47 x48 x49 x50 x51 x52 x53 x54 x55 x56 x57 x58 x59 x60 x61 x62 x63 x64 x65 x66 x67 x68 x69 x70 x71 x72 x73 x74 x75 x76 x77 x78 x79 x80 x81 x82 x83 x84 x85 x86 x87 x88 x89 x90 x91 x92 x93 x94 x95 x96 x97 x98 x99 x100
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.695   ESS bulk =      6   ESS tail =     31
    note: R-hat is above 1.05; the chains may not agree. Consider a longer burnin() or more samples().
    Model uninformed is in memory (engine 2.3.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.3.0 for regression
    
    training data size: n = 500 and p = 100 
    built in 0.2 secs on 1 core, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 5.267 
    avg sigsq estimate after burn-in: 2.12834 
    split R-hat for sigsq: 1.695 (4 chains)  > 1.01: the chains disagree, see bart_machine_convergence_diagnostics() 
    
    in-sample statistics:
     L1 = 417.26 
     L2 = 563.86 
     rmse = 1.06 
     Pseudo-Rsq = 0.9532
    p-val for shapiro-wilk test of normality of residuals: 0.0124 
    p-val for zero-mean noise: 0.98461 
    
    Bayesian additive regression trees: regression            Number of obs =      500
    Response: y
    Predictors: x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15 x16 x17 x18 x19 x20 x21 x22 x23 x24 x25 x26 x27 x28 x29 x30 x31 x32 x33 x34 x35 x36 x37 x38 x39 x40 x41 x42 x43 x44 x45 x46 x47 x48 x49 x50 x51 x52 x53 x54 x55 x56 x57 x58 x59 x60 x61 x62 x63 x64 x65 x66 x67 x68 x69 x70 x71 x72 x73 x74 x75 x76 x77 x78 x79 x80 x81 x82 x83 x84 x85 x86 x87 x88 x89 x90 x91 x92 x93 x94 x95 x96 x97 x98 x99 x100
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.320   ESS bulk =     10   ESS tail =     83
    note: R-hat is above 1.05; the chains may not agree. Consider a longer burnin() or more samples().
    Model informed is in memory (engine 2.3.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.3.0 for regression
    
    training data size: n = 500 and p = 100 
    built in 0.2 secs on 1 core, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 5.267 
    avg sigsq estimate after burn-in: 1.05519 
    split R-hat for sigsq: 1.320 (4 chains)  > 1.01: the chains disagree, see bart_machine_convergence_diagnostics() 
    
    in-sample statistics:
     L1 = 286.99 
     L2 = 261 
     rmse = 0.72 
     Pseudo-Rsq = 0.9783
    p-val for shapiro-wilk test of normality of residuals: 0.55206 
    p-val for zero-mean noise: 0.9939 
    
    Bayesian additive regression trees: regression            Number of obs =      500
    Response: y
    Predictors: x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15 x16 x17 x18 x19 x20 x21 x22 x23 x24 x25 x26 x27 x28 x29 x30 x31 x32 x33 x34 x35 x36 x37 x38 x39 x40 x41 x42 x43 x44 x45 x46 x47 x48 x49 x50 x51 x52 x53 x54 x55 x56 x57 x58 x59 x60 x61 x62 x63 x64 x65 x66 x67 x68 x69 x70 x71 x72 x73 x74 x75 x76 x77 x78 x79 x80 x81 x82 x83 x84 x85 x86 x87 x88 x89 x90 x91 x92 x93 x94 x95 x96 x97 x98 x99 x100
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.173   ESS bulk =     16   ESS tail =    173
    note: R-hat is above 1.05; the chains may not agree. Consider a longer burnin() or more samples().
    Model sparse is in memory (engine 2.3.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.3.0 for regression
    
    training data size: n = 500 and p = 100 
    built in 0.2 secs on 1 core, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 5.267 
    avg sigsq estimate after burn-in: 1.04388 
    split R-hat for sigsq: 1.173 (4 chains)  > 1.01: the chains disagree, see bart_machine_convergence_diagnostics() 
    
    in-sample statistics:
     L1 = 295.59 
     L2 = 272.99 
     rmse = 0.74 
     Pseudo-Rsq = 0.9774
    p-val for shapiro-wilk test of normality of residuals: 0.61453 
    p-val for zero-mean noise: 0.9675 
    Errors of yhat_u for y (500 observations), as R's:
      L1_err = 621.8223   L2_err = 1233.375   rmse = 1.570589   PseudoRsq = 0.8946511
    RMSE, uninformed: 1.5705892

{p 8 12 2}{cmd:. estimates restore informed}{p_end}
{p 8 12 2}{cmd:. predict yhat_i}{p_end}
{p 8 12 2}{cmd:. bartmachine_errors y yhat_i}{p_end}
{p 8 12 2}{cmd:. display "RMSE, informed: " %9.7f r(rmse)}{p_end}

    Errors of yhat_i for y (500 observations), as R's:
      L1_err = 495.7605   L2_err = 778.081   rmse = 1.247462   PseudoRsq = 0.9335401
    RMSE, informed: 1.2474622

{p 8 12 2}{cmd:. estimates restore sparse}{p_end}
{p 8 12 2}{cmd:. predict yhat_s}{p_end}
{p 8 12 2}{cmd:. bartmachine_errors y yhat_s}{p_end}
{p 8 12 2}{cmd:. display "RMSE, sparse prior: " %9.7f r(rmse)}{p_end}

    Errors of yhat_s for y (500 observations), as R's:
      L1_err = 499.5404   L2_err = 756.9413   rmse = 1.230399   PseudoRsq = 0.9353458
    RMSE, sparse prior: 1.2303994


{pstd}
R also shows the posterior means of the weights of the sparse prior; the package does not have them. {cmd:factororders(30)} represents a factor of
many levels by 30 random orders of its levels.{p_end}

{pstd}
{bf:Interaction effect detection.} Two variables interact in a tree if one is split on below the other. Over 25 models of 20 trees, x1 and x2
interact far more than any other pair, the one true interaction of the Friedman function:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/friedman_interactions_train.csv", clear}{p_end}
{p 8 12 2}{cmd:. bartmachine y x1-x10, seed(1) chains(4) threads(`threads') name(fr10) nolog}{p_end}
{p 8 12 2}{cmd:. estimates store fr10}{p_end}
{p 8 12 2}{cmd:. bartmachine_interactions, replicates(25) trees(20) nolog}{p_end}
{p 8 12 2}{cmd:. bartmachine_graph interactions, numplot(10)}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      500
    Response: y
    Predictors: x1 x2 x3 x4 x5 x6 x7 x8 x9 x10
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.253   ESS bulk =     12   ESS tail =     50
    note: R-hat is above 1.05; the chains may not agree. Consider a longer burnin() or more samples().
    Model fr10 is in memory (engine 2.3.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.3.0 for regression
    
    training data size: n = 500 and p = 10 
    built in 0.2 secs on 1 core, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 5.488 
    avg sigsq estimate after burn-in: 1.09211 
    split R-hat for sigsq: 1.253 (4 chains)  > 1.01: the chains disagree, see bart_machine_convergence_diagnostics() 
    
    in-sample statistics:
     L1 = 326.83 
     L2 = 322.38 
     rmse = 0.8 
     Pseudo-Rsq = 0.9731
    p-val for shapiro-wilk test of normality of residuals: 0.73737 
    p-val for zero-mean noise: 0.9665 
    Interaction counts: mean over the models (r(sd): their standard deviation)
    (the matrix of 10 x 10 means is not shown here; the graph shows the largest)


{pstd}
{bf:Interaction constraints.} {cmd:interactionconstraints(x1 x2, x3, x4, x5)} lets only x1 and x2 interact (the variables of no group are free):{p_end}

{p 8 12 2}{cmd:. bartmachine y x1-x10, interactionconstraints(x1 x2, x3, x4, x5) seed(1) chains(4) threads(`threads') name(constrained) nolog}{p_end}
{p 8 12 2}{cmd:. estimates store constrained}{p_end}
{p 8 12 2}{cmd:. import delimited using "`data'/friedman_interactions_test.csv", clear}{p_end}
{p 8 12 2}{cmd:. estimates restore fr10}{p_end}
{p 8 12 2}{cmd:. predict yhat_d}{p_end}
{p 8 12 2}{cmd:. bartmachine_errors y yhat_d}{p_end}
{p 8 12 2}{cmd:. display "RMSE, default: " %9.7f r(rmse)}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      500
    Response: y
    Predictors: x1 x2 x3 x4 x5 x6 x7 x8 x9 x10
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.115   ESS bulk =     26   ESS tail =    360
    note: R-hat is above 1.05; the chains may not agree. Consider a longer burnin() or more samples().
    Model constrained is in memory (engine 2.3.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.3.0 for regression
    
    number of specified covariate interactivity constraints = 4.
    training data size: n = 500 and p = 10
    built in 0.2 secs on 1 core, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 5.488 
    avg sigsq estimate after burn-in: 1.0696 
    split R-hat for sigsq: 1.115 (4 chains)  > 1.01: the chains disagree, see bart_machine_convergence_diagnostics() 
    
    in-sample statistics:
     L1 = 327.11 
     L2 = 330.63 
     rmse = 0.81 
     Pseudo-Rsq = 0.9724
    p-val for shapiro-wilk test of normality of residuals: 0.50813 
    p-val for zero-mean noise: 0.94309 
    Errors of yhat_d for y (1000 observations), as R's:
      L1_err = 960.7154   L2_err = 1484.468   rmse = 1.218388   PseudoRsq = 0.9399702
    RMSE, default: 1.2183876

{p 8 12 2}{cmd:. estimates restore constrained}{p_end}
{p 8 12 2}{cmd:. predict yhat_c}{p_end}
{p 8 12 2}{cmd:. bartmachine_errors y yhat_c}{p_end}
{p 8 12 2}{cmd:. display "RMSE, constrained: " %9.7f r(rmse)}{p_end}

    Errors of yhat_c for y (1000 observations), as R's:
      L1_err = 937.6766   L2_err = 1396.516   rmse = 1.181743   PseudoRsq = 0.9435269
    RMSE, constrained: 1.1817426


{pstd}
{bf:Split values from a grid.} {cmd:numcuts(100)} draws split values from 100 evenly spaced cuts, which helps with heavy tails:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/heavy_tailed_train.csv", clear}{p_end}
{p 8 12 2}{cmd:. bartmachine y x1 x2 x3, seed(2) chains(4) threads(`threads') name(heavy) nolog}{p_end}
{p 8 12 2}{cmd:. estimates store heavy}{p_end}
{p 8 12 2}{cmd:. bartmachine y x1 x2 x3, numcuts(100) seed(2) chains(4) threads(`threads') name(grid) nolog}{p_end}
{p 8 12 2}{cmd:. estimates store grid}{p_end}
{p 8 12 2}{cmd:. import delimited using "`data'/heavy_tailed_test.csv", clear}{p_end}
{p 8 12 2}{cmd:. estimates restore heavy}{p_end}
{p 8 12 2}{cmd:. predict yhat_h}{p_end}
{p 8 12 2}{cmd:. bartmachine_errors y yhat_h}{p_end}
{p 8 12 2}{cmd:. display "RMSE, default: " %9.5f r(rmse)}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      300
    Response: y
    Predictors: x1 x2 x3
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.452   ESS bulk =      8   ESS tail =     42
    note: R-hat is above 1.05; the chains may not agree. Consider a longer burnin() or more samples().
    Model heavy is in memory (engine 2.3.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.3.0 for regression
    
    training data size: n = 300 and p = 3 
    built in 0.1 secs on 1 core, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 0.944 
    avg sigsq estimate after burn-in: 1.21417 
    split R-hat for sigsq: 1.452 (4 chains)  > 1.01: the chains disagree, see bart_machine_convergence_diagnostics() 
    
    in-sample statistics:
     L1 = 184.45 
     L2 = 186.77 
     rmse = 0.79 
     Pseudo-Rsq = 0.9995
    p-val for shapiro-wilk test of normality of residuals: 0.21174 
    p-val for zero-mean noise: 0.99367 
    
    Bayesian additive regression trees: regression            Number of obs =      300
    Response: y
    Predictors: x1 x2 x3
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.061   ESS bulk =     62   ESS tail =    337
    note: R-hat is above 1.05; the chains may not agree. Consider a longer burnin() or more samples().
    Model grid is in memory (engine 2.3.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.3.0 for regression
    
    Split point grid ON: 100 evenly spaced cuts per predictor
    training data size: n = 300 and p = 3 
    built in 0.1 secs on 1 core, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 0.944 
    avg sigsq estimate after burn-in: 1.54963 
    split R-hat for sigsq: 1.061 (4 chains)  > 1.01: the chains disagree, see bart_machine_convergence_diagnostics() 
    
    in-sample statistics:
     L1 = 261.07 
     L2 = 350.19 
     rmse = 1.08 
     Pseudo-Rsq = 0.999
    p-val for shapiro-wilk test of normality of residuals: 0.48637 
    p-val for zero-mean noise: 0.97965 
    Errors of yhat_h for y (1000 observations), as R's:
      L1_err = 6155.54   L2_err = 1786010   rmse = 42.26121   PseudoRsq = 0.5398572
    RMSE, default: 42.26121

{p 8 12 2}{cmd:. estimates restore grid}{p_end}
{p 8 12 2}{cmd:. predict yhat_g}{p_end}
{p 8 12 2}{cmd:. bartmachine_errors y yhat_g}{p_end}
{p 8 12 2}{cmd:. display "RMSE, grid of 100 cuts: " %9.5f r(rmse)}{p_end}

    Errors of yhat_g for y (1000 observations), as R's:
      L1_err = 3672.51   L2_err = 1321460   rmse = 36.35189   PseudoRsq = 0.6595426
    RMSE, grid of 100 cuts: 36.35189


{pstd}
{bf:Additions to the sampler.} R's vignette next shows the additions to the sampler of version 2.3.0: a linear part and random intercepts,
censored responses, ordinal responses, heteroskedastic BART and Bayesian causal forests. The bindings do not wrap them yet, so they are left out
here.{p_end}

{pstd}
{bf:Averaging several models.} The Gibbs sampler can spend a long time near one mode of the posterior, so models of the same data can differ
somewhat; averaging the predictions of several models averages over such modes (several chains do this within one model). {cmd:array(10)} of
{cmd:bartmachine} fits R's {cmd:bartMachineArr(bart_machine, R = 10)}, the model and 9 more of the same data and options, bit for bit, and
{cmd:predict, average()} averages their predictions as R's {cmd:predict_bartMachineArr}, here at the 1,000 test observations of the interaction
constraints:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/friedman_interactions_train.csv", clear}{p_end}
{p 8 12 2}{cmd:. bartmachine y x1-x10, array(10) seed(1) chains(4) threads(`threads') name(arr) nolog}{p_end}
{p 8 12 2}{cmd:. local arr `e(arr)'}{p_end}
{p 8 12 2}{cmd:. import delimited using "`data'/friedman_interactions_test.csv", clear}{p_end}
{p 8 12 2}{cmd:. predict yhat_arr, average(`arr')}{p_end}
{p 8 12 2}{cmd:. bartmachine_errors y yhat_arr}{p_end}
{p 8 12 2}{cmd:. display "RMSE of the average of the 10 models: " %9.6f r(rmse)}{p_end}

    (an array of 10 models, as R's bartMachineArr: arr arr_2 arr_3 arr_4 arr_5 arr_6 arr_7 arr_8 arr_9 arr_10; predict newvar, average(`e(arr)') averages them)
    
    Bayesian additive regression trees: regression            Number of obs =      500
    Response: y
    Predictors: x1 x2 x3 x4 x5 x6 x7 x8 x9 x10
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.253   ESS bulk =     12   ESS tail =     50
    note: R-hat is above 1.05; the chains may not agree. Consider a longer burnin() or more samples().
    Model arr is in memory (engine 2.3.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.3.0 for regression
    
    training data size: n = 500 and p = 10 
    built in 0.2 secs on 1 core, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 5.488 
    avg sigsq estimate after burn-in: 1.09211 
    split R-hat for sigsq: 1.253 (4 chains)  > 1.01: the chains disagree, see bart_machine_convergence_diagnostics() 
    
    in-sample statistics:
     L1 = 326.83 
     L2 = 322.38 
     rmse = 0.8 
     Pseudo-Rsq = 0.9731
    p-val for shapiro-wilk test of normality of residuals: 0.73737 
    p-val for zero-mean noise: 0.9665 
    Errors of yhat_arr for y (1000 observations), as R's:
      L1_err = 940.7044   L2_err = 1410.857   rmse = 1.187795   PseudoRsq = 0.942947
    RMSE of the average of the 10 models: 1.187795


{pstd}
{bf:Saving models.} {helpb bartmachine_save} writes the engine's file, which every language of bartMachine reads (R with {cmd:bart_machine_load});
a model loaded with {helpb bartmachine_use} predicts bit for bit as the saved one. (This is the counterpart of R's sections on persistence and
backwards compatibility.) R's example fits {cmd:bartMachine(X, y, seed = 1)} to the Friedman data above and saves it; the file written here is
R's, byte for byte, so it has R's size, and the model loaded from it predicts R's numbers:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/friedman_interactions_train.csv", clear}{p_end}
{p 8 12 2}{cmd:. bartmachine y x1-x10, seed(1) chains(4) threads(`threads') name(demo) nolog}{p_end}
{p 8 12 2}{cmd:. predict yhat_fit in 1/4}{p_end}
{p 8 12 2}{cmd:. local model "bart_demo.bart"}{p_end}
{p 8 12 2}{cmd:. bartmachine_save using "`model'", replace}{p_end}
{p 8 12 2}{cmd:. bartmachine_drop demo}{p_end}
{p 8 12 2}{cmd:. bartmachine_use using "`model'", name(demo)}{p_end}
{p 8 12 2}{cmd:. predict yhat_demo in 1/4}{p_end}
{p 8 12 2}{cmd:. list yhat_demo in 1/4}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      500
    Response: y
    Predictors: x1 x2 x3 x4 x5 x6 x7 x8 x9 x10
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.253   ESS bulk =     12   ESS tail =     50
    note: R-hat is above 1.05; the chains may not agree. Consider a longer burnin() or more samples().
    Model demo is in memory (engine 2.3.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.3.0 for regression
    
    training data size: n = 500 and p = 10 
    built in 0.1 secs on 1 core, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 5.488 
    avg sigsq estimate after burn-in: 1.09211 
    split R-hat for sigsq: 1.253 (4 chains)  > 1.01: the chains disagree, see bart_machine_convergence_diagnostics() 
    
    in-sample statistics:
     L1 = 326.83 
     L2 = 322.38 
     rmse = 0.8 
     Pseudo-Rsq = 0.9731
    p-val for shapiro-wilk test of normality of residuals: 0.73737 
    p-val for zero-mean noise: 0.9665 
    model saved in bart_demo.bart, with the classes and the roles of the variables in bart_demo.bart.json
    dropped: demo
    
    Bayesian additive regression trees: regression            Number of obs =      500
    Response: y
    Predictors: x1 x2 x3 x4 x5 x6 x7 x8 x9 x10
    Trees = 50   draws = 1000   chains = 4   burn-in = 0
    Convergence (sigma^2):  R-hat =  1.253   ESS bulk =     12   ESS tail =     50
    note: R-hat is above 1.05; the chains may not agree. Consider a longer burnin() or more samples().
    Model demo is in memory (engine 2.3.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.3.0 for regression
    
    training data size: n = unknown (loaded from a model file) and p = 10 
    built on 4 chains, 50 trees, 1000 post. samples 
    avg sigsq estimate after burn-in: 1.09211 
    split R-hat for sigsq: 1.253 (4 chains)  > 1.01: the chains disagree, see bart_machine_convergence_diagnostics() 
    
    no in-sample information available (a model file does not keep it)
              yhat_demo
       1.      11.79345
       2.          22.8
       3.      17.37107
       4.      4.943553

{p 8 12 2}{cmd:. checksum "`model'"}{p_end}
{p 8 12 2}{cmd:. display "size of the file: " %8.5f r(filelen) / 1e6 " MB"}{p_end}
{p 8 12 2}{cmd:. count if yhat_demo != yhat_fit in 1/4}{p_end}

    size of the file: 1.29143 MB
      0


{pstd}
{bf:Reproducibility.} With {cmd:seed()} and {cmd:chains()}, the number of threads changes nothing: no prediction differs.{p_end}

{p 8 12 2}{cmd:. bartmachine y x1-x10, chains(4) seed(1) threads(4) name(four) nolog}{p_end}
{p 8 12 2}{cmd:. predict p_four}{p_end}
{p 8 12 2}{cmd:. bartmachine y x1-x10, chains(4) seed(1) threads(1) name(one) nolog}{p_end}
{p 8 12 2}{cmd:. predict p_one}{p_end}
{p 8 12 2}{cmd:. count if p_four != p_one}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      500
    Response: y
    Predictors: x1 x2 x3 x4 x5 x6 x7 x8 x9 x10
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.253   ESS bulk =     12   ESS tail =     50
    note: R-hat is above 1.05; the chains may not agree. Consider a longer burnin() or more samples().
    Model four is in memory (engine 2.3.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.3.0 for regression
    
    training data size: n = 500 and p = 10 
    built in 0 secs on 4 cores, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 5.488 
    avg sigsq estimate after burn-in: 1.09211 
    split R-hat for sigsq: 1.253 (4 chains)  > 1.01: the chains disagree, see bart_machine_convergence_diagnostics() 
    
    in-sample statistics:
     L1 = 326.83 
     L2 = 322.38 
     rmse = 0.8 
     Pseudo-Rsq = 0.9731
    p-val for shapiro-wilk test of normality of residuals: 0.73737 
    p-val for zero-mean noise: 0.9665 
    
    Bayesian additive regression trees: regression            Number of obs =      500
    Response: y
    Predictors: x1 x2 x3 x4 x5 x6 x7 x8 x9 x10
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.253   ESS bulk =     12   ESS tail =     50
    note: R-hat is above 1.05; the chains may not agree. Consider a longer burnin() or more samples().
    Model one is in memory (engine 2.3.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.3.0 for regression
    
    training data size: n = 500 and p = 10 
    built in 0.1 secs on 1 core, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 5.488 
    avg sigsq estimate after burn-in: 1.09211 
    split R-hat for sigsq: 1.253 (4 chains)  > 1.01: the chains disagree, see bart_machine_convergence_diagnostics() 
    
    in-sample statistics:
     L1 = 326.83 
     L2 = 322.38 
     rmse = 0.8 
     Pseudo-Rsq = 0.9731
    p-val for shapiro-wilk test of normality of residuals: 0.73737 
    p-val for zero-mean noise: 0.9665 
      0



{marker classification}{...}
{title:Features for classification}

{pstd}
The 332 Pima women of {cmd:Pima.te} (R package MASS), 109 with diabetes, and seven predictors. MASS is under the GPL, so the data are not in the
repository: the do-file downloads them from the Rdatasets collection once and checks their SHA-256. In R the probabilities are those of the first
level, No; here {cmd:positive(1)} says the same of the code 1 that {cmd:encode} gives No. Since version 2.3.0 a classification draws k along with
the trees by default, so as R's {cmd:bartMachineCV} the number of trees is chosen by the out-of-fold Brier score ({cmd:loss(brier)}) with k = 2 as
the start, with models of 4 chains.{p_end}

{p 8 12 2}{cmd:. python:}{p_end}
{p 8 12 2}{cmd:. import hashlib, os, urllib.request}{p_end}
{p 8 12 2}{cmd:. url = "https://vincentarelbundock.github.io/Rdatasets/csv/MASS/Pima.te.csv"}{p_end}
{p 8 12 2}{cmd:. expected = "b00bf6540cce6b6bc44ea65a149da3142b2039b37980dbcdf18d3750fc9db032"}{p_end}
{p 8 12 2}{cmd:. path = os.path.join("..", "bindings", "vignette", "data", "downloaded", "Pima.te.csv")}{p_end}
{p 8 12 2}{cmd:. if not os.path.exists(path):}{p_end}
{p 8 12 2}{cmd:    os.makedirs(os.path.dirname(path), exist_ok=True)}{p_end}
{p 8 12 2}{cmd:    urllib.request.urlretrieve(url, path)}{p_end}
{p 8 12 2}{cmd:. with open(path, "rb") as f:}{p_end}
{p 8 12 2}{cmd:    digest = hashlib.sha256(f.read()).hexdigest()}{p_end}
{p 8 12 2}{cmd:. if digest != expected:}{p_end}
{p 8 12 2}{cmd:    raise RuntimeError(f"{c -(}url{c )-} has changed: SHA-256 {c -(}digest{c )-}, expected {c -(}expected{c )-}")}{p_end}
{p 8 12 2}{cmd:. end}{p_end}
{p 8 12 2}{cmd:. import delimited using "`data'/downloaded/Pima.te.csv", clear}{p_end}
{p 8 12 2}{cmd:. drop rownames}{p_end}
{p 8 12 2}{cmd:. encode type, generate(diabetes)}{p_end}
{p 8 12 2}{cmd:. bartmachine diabetes npreg glu bp skin bmi ped age, classification positive(1) seed(1) chains(4) threads(`threads') nolog}{p_end}
{p 8 12 2}{cmd:. bartmachine_cv, kgrid(2) treesgrid(50 200) loss(brier) nolog}{p_end}
{p 8 12 2}{cmd:. local best `r(best_options)'}{p_end}
{p 8 12 2}{cmd:. display "the winner: `best'"}{p_end}
{p 8 12 2}{cmd:. bartmachine diabetes npreg glu bp skin bmi ped age, classification positive(1) `best' seed(1) threads(4) name(pima) nolog}{p_end}
{p 8 12 2}{cmd:. estimates store pima}{p_end}

    Bayesian additive regression trees: classification        Number of obs =      332
    Probability modelled: diabetes = 1
    Predictors: npreg glu bp skin bmi ped age
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (number of leaves):  R-hat =  1.090   ESS bulk =     36   ESS tail =     60
    note: R-hat is above 1.05; the chains may not agree. Consider a longer burnin() or more samples().
    Model bartmachine is in memory (engine 2.3.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.3.0 for classification
    
    k sampled: posterior mean 1.95, 95% interval 1.34 to 2.59
    training data size: n = 332 and p = 7 
    built in 0.2 secs on 1 core, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 
    
    split R-hat for num leaves: 1.090 (4 chains)  > 1.01: the chains disagree, see bart_machine_convergence_diagnostics()
    
    confusion matrix:
    
               predicted No predicted Yes model errors
    actual No       212.000        11.000        0.049
    actual Yes       36.000        73.000        0.330
    use errors        0.145         0.131        0.142
    Cross-validation: 2 points of the grid, loss: brier
        1  k(2) trees(50)                           0.1558922  <- smallest
        2  k(2) trees(200)                          0.1569166
    the winner: k(2) trees(50)
    
    Bayesian additive regression trees: classification        Number of obs =      332
    Probability modelled: diabetes = 1
    Predictors: npreg glu bp skin bmi ped age
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (number of leaves):  R-hat =  1.090   ESS bulk =     36   ESS tail =     60
    note: R-hat is above 1.05; the chains may not agree. Consider a longer burnin() or more samples().
    Model pima is in memory (engine 2.3.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.3.0 for classification
    
    k sampled: posterior mean 1.95, 95% interval 1.34 to 2.59
    training data size: n = 332 and p = 7 
    built in 0.1 secs on 4 cores, 50 trees, 250 burn-in and 1000 post. samples 
    
    split R-hat for num leaves: 1.090 (4 chains)  > 1.01: the chains disagree, see bart_machine_convergence_diagnostics()
    
    confusion matrix:
    
               predicted No predicted Yes model errors
    actual No       212.000        11.000        0.049
    actual Yes       36.000        73.000        0.330
    use errors        0.145         0.131        0.142


{pstd}
The summary of the model, with the confusion matrix in the training data (R-hat is computed on the number of leaves):{p_end}

{p 8 12 2}{cmd:. estimates restore pima}{p_end}
{p 8 12 2}{cmd:. bartmachine}{p_end}

    Bayesian additive regression trees: classification        Number of obs =      332
    Probability modelled: diabetes = 1
    Predictors: npreg glu bp skin bmi ped age
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (number of leaves):  R-hat =  1.090   ESS bulk =     36   ESS tail =     60
    note: R-hat is above 1.05; the chains may not agree. Consider a longer burnin() or more samples().
    Model pima is in memory (engine 2.3.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.3.0 for classification
    
    k sampled: posterior mean 1.95, 95% interval 1.34 to 2.59
    training data size: n = 332 and p = 7 
    built in 0.1 secs on 4 cores, 50 trees, 250 burn-in and 1000 post. samples 
    
    split R-hat for num leaves: 1.090 (4 chains)  > 1.01: the chains disagree, see bart_machine_convergence_diagnostics()
    
    confusion matrix:
    
               predicted No predicted Yes model errors
    actual No       212.000        11.000        0.049
    actual Yes       36.000        73.000        0.330
    use errors        0.145         0.131        0.142


{pstd}
Predicting No only where its probability is above 0.7 (R: {cmd:prob_rule_class = 0.7}, with a new model of the default settings) lowers the
errors for Yes, at the expense of No:{p_end}

{p 8 12 2}{cmd:. bartmachine diabetes npreg glu bp skin bmi ped age, classification positive(1) seed(1) threads(4) name(pima07) nolog}{p_end}
{p 8 12 2}{cmd:. estimates store pima07}{p_end}
{p 8 12 2}{cmd:. bartmachine, probrule(0.7)}{p_end}

    Bayesian additive regression trees: classification        Number of obs =      332
    Probability modelled: diabetes = 1
    Predictors: npreg glu bp skin bmi ped age
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (number of leaves):  R-hat =  1.090   ESS bulk =     36   ESS tail =     60
    note: R-hat is above 1.05; the chains may not agree. Consider a longer burnin() or more samples().
    Model pima07 is in memory (engine 2.3.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.3.0 for classification
    
    k sampled: posterior mean 1.95, 95% interval 1.34 to 2.59
    training data size: n = 332 and p = 7 
    built in 0.1 secs on 4 cores, 50 trees, 250 burn-in and 1000 post. samples 
    
    split R-hat for num leaves: 1.090 (4 chains)  > 1.01: the chains disagree, see bart_machine_convergence_diagnostics()
    
    confusion matrix:
    
               predicted No predicted Yes model errors
    actual No       212.000        11.000        0.049
    actual Yes       36.000        73.000        0.330
    use errors        0.145         0.131        0.142
    
    Bayesian additive regression trees: classification        Number of obs =      332
    Probability modelled: diabetes = 1
    Predictors: npreg glu bp skin bmi ped age
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (number of leaves):  R-hat =  1.090   ESS bulk =     36   ESS tail =     60
    note: R-hat is above 1.05; the chains may not agree. Consider a longer burnin() or more samples().
    Model pima07 is in memory (engine 2.3.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.3.0 for classification
    
    k sampled: posterior mean 1.95, 95% interval 1.34 to 2.59
    training data size: n = 332 and p = 7 
    built in 0.1 secs on 4 cores, 50 trees, 250 burn-in and 1000 post. samples 
    
    split R-hat for num leaves: 1.090 (4 chains)  > 1.01: the chains disagree, see bart_machine_convergence_diagnostics()
    
    confusion matrix:
    
               predicted No predicted Yes model errors
    actual No       177.000        46.000        0.206
    actual Yes       13.000        96.000        0.119
    use errors        0.068         0.324        0.178


{pstd}
Out of sample, by 10-fold cross-validation:{p_end}

{p 8 12 2}{cmd:. estimates restore pima07}{p_end}
{p 8 12 2}{cmd:. bartmachine_cv, folds(10) loss(brier) chains(4) generate(oofp) nolog}{p_end}
{p 8 12 2}{cmd:. bartmachine_errors diabetes oofp1, classification positive(1)}{p_end}
{p 8 12 2}{cmd:. matrix list r(counts)}{p_end}

    Cross-validation: 1 point of the grid, loss: brier
        1  (the options of the model)               0.1504092
    Errors of the probabilities oofp1 of diabetes == 1 (332 observations), as R's:
      actual by predicted (that class first): 199 24 / 46 63
      misclassification_error = 0.2108434   brier_score = 0.1504092   log_loss = 0.4653977
                 positive       other
    positive     199.0000     24.0000
       other      46.0000     63.0000

{p 8 12 2}{cmd:. display "brier_score = " %9.7f r(brier_score)}{p_end}
{p 8 12 2}{cmd:. display "log_loss = " %9.7f r(log_loss)}{p_end}

    brier_score = 0.1504092
    log_loss = 0.4653977


{pstd}
Probabilities of No, and classes:{p_end}

{p 8 12 2}{cmd:. estimates restore pima}{p_end}
{p 8 12 2}{cmd:. predict pr in 1/2}{p_end}
{p 8 12 2}{cmd:. predict c in 1/2, class}{p_end}
{p 8 12 2}{cmd:. label values c diabetes}{p_end}
{p 8 12 2}{cmd:. list pr c in 1/2}{p_end}

                     pr             c
       1.     0.4099719           Yes
       2.     0.8924067            No


{pstd}
In the permutation test the statistic is now the share misclassified, and lower is better. {cmd:age} comes close to significance (R: p = 0.059):{p_end}

{p 8 12 2}{cmd:. bartmachine_permtest age, nolog}{p_end}
{p 8 12 2}{cmd:. bartmachine_graph permtest}{p_end}

    Permutation test of age
      share misclassified of the model: 0.1416
      permutations: 100    p-value: 0.0099


{pstd}
Partial dependence is on the probit scale of the probability of No:{p_end}

{p 8 12 2}{cmd:. bartmachine_pd glu}{p_end}
{p 8 12 2}{cmd:. bartmachine_graph pd}{p_end}

    Partial dependence on glu: posterior mean and 95% credible interval
                    value        mean       lower       upper
          v1      81.0000      1.3921      0.8942      2.0102
          v2      85.2000      1.3012      0.8838      1.8104
          v3      93.0000      1.2446      0.8566      1.6786
          v4     100.0000      1.1783      0.7703      1.6554
          v5     105.4000      0.9658      0.5116      1.5192
          v6     112.0000      0.7898      0.3409      1.1903
          v7     121.6000      0.7638      0.3447      1.1135
          v8     129.0000      0.6114      0.1318      1.0439
          v9     146.0000      0.3500     -0.1108      0.7782
         v10     169.9000     -0.7374     -1.4019     -0.0896
         v11     180.0000     -0.8728     -1.5588     -0.2364


{pstd}
Credible intervals of the probability:{p_end}

{p 8 12 2}{cmd:. predict lo hi in 1/2, credible}{p_end}
{p 8 12 2}{cmd:. list lo hi in 1/2}{p_end}

                     lo            hi
       1.      0.135998     0.7369397
       2.     0.7122881     0.9901227


{pstd}
{bf:More than two classes.} With {cmd:classification} and a response of three or more values, {cmd:bartmachine} fits a model of three or more
classes ({cmd:method()}, as R's {cmd:multiclass_method}). R's example draws a sample of the iris data with R's random numbers, which the repository
does not hold, so it is not repeated here.{p_end}


{marker wrappers}{...}
{title:Models built on the fits}

{pstd}
Version 2.3.0 adds models that are built from the regression and classification models above: causal effects of a treatment, survival times,
competing risks, recurrent events, and responses with many zeros. Each derives data from the user's, fits one or more ordinary BART models to them
and summarizes their posterior draws, all in the C++ engine. In Stata they are {helpb bartmachine_causal}, {helpb bartmachine_survival},
{helpb bartmachine_competing_risks} and {helpb bartmachine_hurdle}, with {cmd:predict} after them; they take the options of {helpb bartmachine}
({cmd:trees()}, {cmd:samples()}, {cmd:seed()}, ...), and {cmd:chains(4)} stands for R's 4 cores. R draws the data of its examples with its random
numbers; the repository has them as CSV files.{p_end}

{pstd}
{bf:Causal effects of a treatment.} A BART model of the response with the treatment as one more covariate (Hill 2011); every unit is predicted
under treatment and under control, and the differences of the posterior draws are draws of its effect. Their averages over all units, the treated and
the controls are the ATE, ATT and ATC, in {cmd:e(estimates)}. By default a probit BART model of the treatment is fit first, and its posterior mean,
the estimated propensity score, becomes a covariate. Units without overlap are flagged by the rules of Hill and Su (2013).{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/causal.csv", clear}{p_end}
{p 8 12 2}{cmd:. bartmachine_causal y z x1 x2, seed(1) chains(4) threads(`threads') name(causal) nolog}{p_end}
{p 8 12 2}{cmd:. display "n = " e(N) " (" e(num_treated) " treated); overlap rule sd flags " e(num_flagged) " units"}{p_end}

    BART: causal                     Number of obs =      500
    Forests: outcome propensity   trees = 50   draws = 1000
                 estimate          sd       lower       upper           n
         ATE       1.2989      0.1027      1.0919      1.4982    500.0000
         ATT       1.3072      0.1097      1.0891      1.5170    263.0000
         ATC       1.2896      0.1082      1.0810      1.5093    237.0000
    n = 500 (263 treated); overlap rule sd flags 7 units


{pstd}
R's {cmd:generics::tidy} shows the same estimates with more digits:{p_end}

{p 8 12 2}{cmd:. matrix list e(estimates), format(%10.7f)}{p_end}

                 estimate          sd       lower       upper           n
         ATE    1.2988563   0.1027012   1.0918514   1.4981971 500.0000000
         ATT    1.3071590   0.1096629   1.0890611   1.5169824 263.0000000
         ATC    1.2896428   0.1081605   1.0809631   1.5093327 237.0000000


{pstd}
{bf:Survival times.} Survival in discrete time (Sparapani et al. 2016): every subject becomes a record for each time of a grid up to its own, and
probit BART of these records models the hazard without assuming proportional hazards. The data are {cmd:lung} of the R package survival (LGPL),
downloaded once from Rdatasets and checked. {cmd:predict} gives the survival probability at a time of the grid ({cmd:survival(#)}), the median
survival time and the restricted mean survival time (RMST) over the first year ({cmd:horizon(365)}) with its credible interval, here for a man
and a woman of 62 with {cmd:ph.ecog} 1. R's hazard ratio of two sets of rows, the standard deviation of the RMST and the interval of the median are
not offered by {cmd:predict}; the Python package {cmd:bartmachine} has them.{p_end}

{p 8 12 2}{cmd:. python:}{p_end}
{p 8 12 2}{cmd:. import hashlib, os, urllib.request}{p_end}
{p 8 12 2}{cmd:. url = "https://vincentarelbundock.github.io/Rdatasets/csv/survival/cancer.csv"}{p_end}
{p 8 12 2}{cmd:. expected = "4045e3fee76936bb8bd9312243d7b81b36ed224a12800fcef12e8a361883cfb6"}{p_end}
{p 8 12 2}{cmd:. path = os.path.join("..", "bindings", "vignette", "data", "downloaded", "lung.csv")}{p_end}
{p 8 12 2}{cmd:. if not os.path.exists(path):}{p_end}
{p 8 12 2}{cmd:    os.makedirs(os.path.dirname(path), exist_ok=True)}{p_end}
{p 8 12 2}{cmd:    urllib.request.urlretrieve(url, path)}{p_end}
{p 8 12 2}{cmd:. with open(path, "rb") as f:}{p_end}
{p 8 12 2}{cmd:    digest = hashlib.sha256(f.read()).hexdigest()}{p_end}
{p 8 12 2}{cmd:. if digest != expected:}{p_end}
{p 8 12 2}{cmd:    raise RuntimeError(f"{c -(}url{c )-} has changed: SHA-256 {c -(}digest{c )-}, expected {c -(}expected{c )-}")}{p_end}
{p 8 12 2}{cmd:. end}{p_end}
{p 8 12 2}{cmd:. import delimited using "`data'/downloaded/lung.csv", clear}{p_end}
{p 8 12 2}{cmd:. drop rownames inst phkarno patkarno mealcal wtloss}{p_end}
{p 8 12 2}{cmd:. egen nmiss = rowmiss(_all)}{p_end}
{p 8 12 2}{cmd:. drop if nmiss > 0}{p_end}
{p 8 12 2}{cmd:. drop nmiss}{p_end}
{p 8 12 2}{cmd:. generate died = status == 2}{p_end}
{p 8 12 2}{cmd:. bartmachine_survival time died age sex phecog, timepoints(20) seed(1) chains(4) threads(`threads') name(surv) nolog}{p_end}
{p 8 12 2}{cmd:. matrix list e(times)}{p_end}
{p 8 12 2}{cmd:. preserve}{p_end}
{p 8 12 2}{cmd:. drop if _n > 2}{p_end}
{p 8 12 2}{cmd:. replace age = 62}{p_end}
{p 8 12 2}{cmd:. replace sex = _n}{p_end}
{p 8 12 2}{cmd:. replace phecog = 1}{p_end}
{p 8 12 2}{cmd:. predict s1, survival(1)}{p_end}
{p 8 12 2}{cmd:. predict s2, survival(2)}{p_end}
{p 8 12 2}{cmd:. predict s3, survival(3)}{p_end}
{p 8 12 2}{cmd:. predict s4, survival(4)}{p_end}
{p 8 12 2}{cmd:. predict s5, survival(5)}{p_end}
{p 8 12 2}{cmd:. predict s6, survival(6)}{p_end}
{p 8 12 2}{cmd:. list s1 s2 s3 s4 s5 s6}{p_end}

    BART: survival                     Number of obs =      227
    Forests: event_1   trees = 50   draws = 1000
                       t1          t2          t3          t4          t5          t6          t7          t8          t9         t10         t11         t12         t13         t14         t15         t16         t17         t18         t19         t20
        time      53.0000     81.0000    107.0000    145.0000    167.0000    181.0000    196.0000    210.0000    229.0000    259.0000    284.0000    301.0000    332.0000    363.0000    404.0000    457.0000    529.0000    624.0000    735.0000   1022.0000
                     s1            s2            s3            s4            s5            s6

{p 8 12 2}{cmd:. predict median, median}{p_end}
{p 8 12 2}{cmd:. list median}{p_end}

                 median

{p 8 12 2}{cmd:. predict rmst, rmst horizon(365)}{p_end}
{p 8 12 2}{cmd:. predict rmst_lo rmst_hi, credible horizon(365)}{p_end}
{p 8 12 2}{cmd:. list rmst rmst_lo rmst_hi}{p_end}

                   rmst       rmst_lo       rmst_hi


{pstd}
{bf:Competing risks and recurrent events.} {helpb bartmachine_competing_risks} takes the event 0 for censored and 1, 2, ... for the type of event,
a model per type (Sparapani et al. 2020). Its cumulative incidence is not offered by {cmd:predict}; the grid of times is R's. Recurrent events (R's
{cmd:bart_machine_recurrent}) are not offered by this package: they take a history of event times per subject.{p_end}

{p 8 12 2}{cmd:. restore}{p_end}
{p 8 12 2}{cmd:. import delimited using "`data'/competing_risks.csv", clear}{p_end}
{p 8 12 2}{cmd:. bartmachine_competing_risks time cause x1 x2, timepoints(15) seed(1) chains(4) threads(`threads') name(risks) nolog}{p_end}
{p 8 12 2}{cmd:. matrix list e(times)}{p_end}

    BART: competing_risks                     Number of obs =      400
    Forests: event_1 event_2   trees = 50   draws = 1000
                       t1          t2          t3          t4          t5          t6          t7          t8          t9         t10         t11         t12         t13         t14         t15
        time       0.1275      0.2203      0.3499      0.4944      0.6255      0.7917      0.9849      1.2438      1.4181      1.6174      1.9339      2.3151      3.1345      4.1114     12.7674


{pstd}
{bf:Responses with many zeros.} {helpb bartmachine_hurdle} fits a probit BART model of whether y is zero and a BART regression of log y on the
positive values (Linero et al. 2020); {cmd:predict} gives the mean response with its credible and prediction intervals, the probability of a zero
and the mean of the positive part.{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/hurdle.csv", clear}{p_end}
{p 8 12 2}{cmd:. bartmachine_hurdle y x1 x2, seed(1) chains(4) threads(`threads') name(hurdle) nolog}{p_end}
{p 8 12 2}{cmd:. drop if _n > 2}{p_end}
{p 8 12 2}{cmd:. replace x1 = cond(_n == 1, 0.1, 0.9)}{p_end}
{p 8 12 2}{cmd:. replace x2 = 0.5}{p_end}
{p 8 12 2}{cmd:. predict yhat, mean}{p_end}
{p 8 12 2}{cmd:. predict ci_lo ci_hi, credible}{p_end}
{p 8 12 2}{cmd:. predict pi_lo pi_hi, prediction}{p_end}
{p 8 12 2}{cmd:. predict pzero, probzero}{p_end}
{p 8 12 2}{cmd:. predict pmean, positive}{p_end}
{p 8 12 2}{cmd:. list yhat ci_lo ci_hi pi_lo pi_hi pzero pmean}{p_end}

    BART: hurdle                     Number of obs =      500
    Forests: zero positive   trees = 50   draws = 1000
                   yhat         ci_lo         ci_hi         pi_lo         pi_hi         pzero         pmean


{pstd}
{bf:Prior weights, constraints and missing values.} The options {cmd:covpriorvec()}, {cmd:interactionconstraints()}, {cmd:usemissing} and
{cmd:missingindicators} of {helpb bartmachine} work in these models too and apply to every model each fits. The models add columns after the
covariates ({cmd:treatment} and {cmd:propensity_score}; {cmd:time}), which a group of {cmd:interactionconstraints()} may name; an added column that no
group names interacts with every covariate. Here a quarter of {cmd:x2} is missing, and the treatment is in a group of its own, so every unit has the
same effect:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/wrapper_options.csv", clear}{p_end}
{p 8 12 2}{cmd:. bartmachine_causal y z x1 x2, usemissing interactionconstraints(x1 x2 propensity_score, treatment) seed(1) chains(4) threads(`threads') name(options) nolog}{p_end}

    BART: causal                     Number of obs =      500
    Forests: outcome propensity   trees = 50   draws = 1000
                 estimate          sd       lower       upper           n
         ATE       1.4636      0.1084      1.2453      1.6848    500.0000
         ATT       1.4636      0.1084      1.2453      1.6848    247.0000
         ATC       1.4636      0.1084      1.2453      1.6848    253.0000

{p 8 12 2}{cmd:. predict cate, cate}{p_end}
{p 8 12 2}{cmd:. summarize cate}{p_end}

        Variable |        Obs        Mean    Std. dev.       Min        Max
            cate |        500    1.463629 3.568752e-16   1.463629   1.463629



{title:Discussion}

{pstd}
The Stata package gives the engine of the R package: the same models, bit for bit, and model files that every language reads. What R does in R
itself (the summaries of a model, the grid of {cmd:bartMachineCV}, the statistics of {cmd:k_fold_cv}) takes a few commands here. Not in the package:
R's convergence diagnostics beyond sigma^2, the cross-validated choice of a selection rule, the weights of the sparse prior,
the searches of ranges of hyperparameters, the additions to the sampler of version 2.3.0, recurrent events, and some results of the models built on the
fits (the hazard ratio, the cumulative incidence). R's vignette also compares
bartMachine with other BART packages.{p_end}


{title:Also see}

{pstd}
{help bartmachine}; the theory: {browse "https://github.com/kapelner/bartMachine/blob/master/stata/bartmachine_vignette_theory.md":bartmachine_vignette_theory.md}{p_end}
