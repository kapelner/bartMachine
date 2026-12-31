{smcl}
{* *! version 2.4.0-beta  18dec2026}{...}
{* Made by stata/tests/vignette_run.py from stata/tests/vignette.src.md (through vignette_help.smcl) and the outputs of bartmachine_vignette.do: do not edit.}{...}
{vieweralsosee "bartmachine" "help bartmachine"}{...}
{viewerjumpto "Fitting and checking a regression model" "bartmachine_vignette##regression"}{...}
{viewerjumpto "Features for classification" "bartmachine_vignette##classification"}{...}
{pstd}
{err:BETA: this package and this vignette run in StataNow 19.5 MP on Linux and Windows, where the vignette's numbers equal R's;} {err:not yet tried in Stata 14 to 18 or on macOS.} The outputs below are those of the commands of {cmd:bartmachine_vignette.do} through the
plugin that the ado files call, run with a stand-in for Stata by {cmd:stata/tests/vignette_run.py}. The outputs of Stata's own commands (import, generate,
summarize, list, count, matrix list) were computed by that script in Python and are shown in a plain form, not in Stata's layout. Please report what
fails, and what works, at {browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 29 31 2}{...}
{p2col:{cmd:bartmachine_vignette} {hline 2}}The vignette of bartMachine in Stata: BART for data analysis, with the examples of R's article{p_end}
{p2colreset}{...}

{pstd}
This is the counterpart in Stata of the vignette of the R package bartMachine, {it:bartMachine: Machine Learning with Bayesian Additive Regression Trees}
(Kapelner and Bleich 2016, Journal of Statistical Software 70(4), {browse "https://doi.org/10.18637/jss.v070.i04":doi:10.18637/jss.v070.i04}, brought up to
date with version 2.3.0). Please cite that article. It has the same sections, data, settings and seeds, with the commands and outputs of the Stata
package {cmd:bartmachine}.{p_end}

{pstd}
Every block of commands below is in the do-file {cmd:bartmachine_vignette.do} ({cmd:net get bartmachine} copies it), in the order of this page. The output
under a block is what it printed when {cmd:stata/tests/vignette_run.py} ran it, and that script compares every number in it with the same number printed
by R's vignette ({cmd:bindings/vignette/r_outputs.txt} in the repository), to the digits that R prints: the engine is the same, so the numbers are the
same.{p_end}

{pstd}
Where the package has no counterpart of an R function, this page says so; where a few Stata commands make one, they are shown. Left out, as they
concern R alone: the changes since the original publication, backwards compatibility with the Java versions of bartMachine, and the interoperability
with other R packages and with AI assistants. The calibration study of R's vignette, which compares bartMachine with other R packages, is in the
repository's {cmd:calibration-report.md} (see {it:Calibration and other packages}).{p_end}


{title:Introduction}

{pstd}
Ensemble-of-trees methods have become popular choices for forecasting in both regression and classification problems. Bayesian additive regression
trees (BART; Chipman, George and McCulloch 2010) depart from random forests (Breiman 2001) and stochastic gradient boosting (Friedman 2002) in that
they rely on an underlying Bayesian probability model rather than a pure algorithm. bartMachine was written for R; its engine is in C++, and this
package calls the same engine from Stata, as a plugin. Models are built, and everything computed from them, by the same code as in R: a model with a
seed and a number of chains is the same, bit for bit, in every language. Beside the model itself bartMachine offers credible and prediction intervals,
plots for checking convergence, variable importance with permutation tests and interaction detection, variable selection (Bleich et al. 2014),
informed priors on the predictors, and missing values handled inside the trees (Kapelner and Bleich 2015).{p_end}

{pstd}
{help bartmachine} describes the commands of the Stata package; it needs Stata 14.1 or later. Run the do-file from the folder {cmd:stata} of
a checkout of the repository, which has the data of R's vignette in {cmd:../bindings/vignette/data}.{p_end}


{title:Overview of BART}

{pstd}
BART models a response as a sum of many small regression trees plus normal noise, y = T₁(x) + … + Tₘ(x) + ε. Priors keep every tree small (a node at
depth d splits with probability α(1 + d)^(-β)), shrink the leaf values toward the center of the response (k sets how much), and put an inverse gamma
prior on the variance σ² of the noise (ν and q). A Gibbs sampler draws each tree in turn, given the others, by Metropolis-Hastings steps that grow,
prune or change it, and then σ². The draws after a burn-in are the posterior: their average is the prediction, and their spread gives credible
intervals. For two classes the trees model the probit of the probability of one of them.{p_end}

{pstd}
SMCL shows no typeset formulas. The overview of BART of R's vignette, with its formulas, is in the Markdown file
{browse "https://github.com/kapelner/bartMachine/blob/master/stata/bartmachine_vignette_theory.md":bartmachine_vignette_theory.md}, beside this file in the
repository (copied there from R's vignette by a script), together with the appendix on the Metropolis-Hastings steps.{p_end}


{title:How bartMachine works}

{pstd}
{bf:Speed improvements and parallelization.} The engine is parallelized with OpenMP. A model is built by independent Gibbs chains, one per thread at a time; predictions, intervals and the
functions that build many models (cross-validation, permutation tests, variable selection, replicates) divide their work among the threads too. Two
options of every command that computes decide this:{p_end}

{p 4 6 2}- {cmd:num_chains()}, the number of chains. Each runs its own burn-in of {cmd:num_burn_in()} iterations and then draws {cmd:num_samples()}/{cmd:num_chains()} (rounded
up) posterior samples, which are pooled. With 0, the default, there is a chain per thread, as in R, where there is a chain per core unless
{cmd:num_chains} is set.{p_end}
{p 4 6 2}- {cmd:threads()}, the number of threads of the engine (by default the environment variable {cmd:BARTMACHINE_THREADS}, or else all processors). It does not
change any result: with {cmd:seed()} and {cmd:num_chains()}, a model is the same for every number of threads and on every machine.{p_end}

{pstd}
{bf:Missing data in bartMachine.} R's vignette describes here how the engine incorporates missing values into the trees, by Missing Incorporated in Attributes (Twala, Jones and Hand
2008): a splitting rule also sends the missing values of its predictor to the left or to the right, or splits on whether the value is missing, and
indicators of missingness can be added as predictors. {it:Incorporating missing data} below shows it.{p_end}

{pstd}
{bf:Variable selection by permutation.} R's vignette also describes here the selection of variables by permutation (Bleich et al. 2014), which compares the inclusion proportions of the
predictors with their null distribution from models of permuted responses. {it:Selecting variables} below shows it, with its three rules.{p_end}

{marker regression}{...}
{title:Fitting and checking a regression model}

{pstd}
We illustrate the package with real and simulated data, first for regression.{p_end}

{pstd}
{bf:Computing parameters.} R's vignette sets four cores with {cmd:set_bart_machine_num_cores(4)}, so that its models have four chains. To get its numbers, every model here sets
{cmd:num_chains(4)} where R leaves it to the number of cores, and the seeds that R gives; the models that R's functions build with one chain (the models
of the folds of cross-validation for a regression, the models of permuted responses of variable selection) get {cmd:num_chains(1)}. The models whose
summary is printed, and those whose predictions are checked with models of folds, instead have a chain per thread on four threads ({cmd:threads(4)}),
which is the same model, as R's summary mentions the chains only when they were set, and the models of the folds have one chain only when they were
not.{p_end}

{pstd}
The Break key stops a fit. A machine that runs several programs with bartMachine at once should give each of them a thread or two.{p_end}


{pstd}
The data of R's vignette are in the repository as CSV files ({cmd:bindings/vignette/data}, written by {cmd:export_data.R} with 17 significant digits, so that
every language reads the same numbers); those that R simulates were drawn there with R's random numbers, which no other language has.
{cmd:import delimited} reads them, and {cmd:set type double} keeps their numbers as doubles, as in R:{p_end}

{p 8 12 2}{cmd:. version 14}{p_end}
{p 8 12 2}{cmd:. clear all}{p_end}
{p 8 12 2}{cmd:. set type double}{p_end}
{p 8 12 2}{cmd:. local data "../bindings/vignette/data"}{p_end}
{p 8 12 2}{cmd:. local threads 4}{p_end}

{pstd}
The following sections use a dataset of n = 201 automobiles from the UCI Machine Learning Repository (Bache and Lichman 2013), first explored by
Kibler, Aha and Albert (1989), which is included in the R package: the goal is to predict each automobile's log price from 24 features (of the
original 25, 15 continuous and 10 nominal, the car company was dropped as it has too many categories, two nominal features were made numbers, and the
price was logged to reduce its right skew). We first leave out the 41 rows with missing values, as R's {cmd:na.omit()} does, and keep the names of the
predictors in a local macro:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/automobile.csv", clear}{p_end}
{p 8 12 2}{cmd:. egen nmiss = rowmiss(_all)}{p_end}
{p 8 12 2}{cmd:. drop if nmiss > 0}{p_end}
{p 8 12 2}{cmd:. drop nmiss}{p_end}
{p 8 12 2}{cmd:. ds log_price, not}{p_end}
{p 8 12 2}{cmd:. local predictors `r(varlist)'}{p_end}

{pstd}
String variables are factors. After leaving out rows, a factor may lose levels: R drops them as well, so that the model has 41 features, as in R.{p_end}

{pstd}
{bf:Model building.} The default hyperparameters follow Chipman, George and McCulloch (2010): m = 50 trees, α = 0.95, β = 2, k = 2, q = 0.9, ν = 3, and GROW / PRUNE /
CHANGE proposals with probabilities 28% / 28% / 44%; 250 burn-in iterations and 1,000 posterior samples. The covariates are equally important {it:a priori}. A default model:{p_end}

{p 8 12 2}{cmd:. bart_machine log_price `predictors', seed(1) threads(4) nolog}{p_end}
{p 8 12 2}{cmd:. local features_complete `e(features)'}{p_end}
{p 8 12 2}{cmd:. estimates store default}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      160
    Response: log_price
    Predictors: symboling normalized_losses fuel_type aspiration num_doors body_style wheel_drive engine_location wheel_base length width height curb_weight engine_type num_cylinders engine_size fuel_system bore stroke compression_ratio horsepower peak_rpm city_mpg highway_mpg
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.259   ESS bulk =     12   ESS tail =     77
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model bartmachine is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    training data size: n = 160 and p = 41 
    built in 0 secs on 4 cores, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 0.014 
    avg sigsq estimate after burn-in: 0.00756 
    split R-hat for f(x), largest of 50 training rows: 1.401 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: 0.00075 of the variance of y (4 chains) 
    
    in-sample statistics:
     L1 = 7.99 
     L2 = 0.64 
     rmse = 0.06 
     Pseudo-Rsq = 0.9792
    p-val for shapiro-wilk test of normality of residuals: 0.03686 
    p-val for zero-mean noise: 0.98717 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()


{pstd}
The model is for regression because {cmd:classification} is not given. After its own header (the settings, and the R̂ and effective sample sizes of the
draws of σ²), the command prints R's summary of a model (what R prints for {cmd:bart_machine}), line for line, from the engine; {cmd:bart_machine} without a
varlist shows it again:{p_end}

{p 8 12 2}{cmd:. estimates restore default}{p_end}
{p 8 12 2}{cmd:. bart_machine}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      160
    Response: log_price
    Predictors: symboling normalized_losses fuel_type aspiration num_doors body_style wheel_drive engine_location wheel_base length width height curb_weight engine_type num_cylinders engine_size fuel_system bore stroke compression_ratio horsepower peak_rpm city_mpg highway_mpg
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.259   ESS bulk =     12   ESS tail =     77
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model bartmachine is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    training data size: n = 160 and p = 41 
    built in 0 secs on 4 cores, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 0.014 
    avg sigsq estimate after burn-in: 0.00756 
    split R-hat for f(x), largest of 50 training rows: 1.401 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: 0.00075 of the variance of y (4 chains) 
    
    in-sample statistics:
     L1 = 7.99 
     L2 = 0.64 
     rmse = 0.06 
     Pseudo-Rsq = 0.9792
    p-val for shapiro-wilk test of normality of residuals: 0.03686 
    p-val for zero-mean noise: 0.98717 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()


{pstd}
In R's summary, line 3 gives the dimensions of the design matrix: 41 features, as the factors become an indicator per level. Line 4 records the time
it took to build the model, the threads ("cores") and the settings. Line 6 is the mean squared error of a linear regression, on which the prior of σ²
is based, line 7 the model's estimate of σ², the average of its draws, and line 8 the largest split R̂ of f(x) at 50 training rows across the four
chains: values above 1.01 suggest that the chains have not converged to the same distribution (see {it:Multiple chains} below). Then come in-sample
statistics and tests of the normality and of the zero mean of the residuals; normality is rejected at the 5% level here. Non-normal residuals call for
caution with what relies on the normality of the noise, such as prediction intervals.{p_end}

{pstd}
Out-of-sample statistics show how much a model overfits. {helpb k_fold_cv} without a grid gives the out-of-fold predictions of k-fold
cross-validation ({cmd:generate()}); R's {cmd:k_fold_cv} adds the errors, which {helpb bart_predict_for_test_data} computes as R
does. The folds are drawn from the seed, as in R. For regression, the models of the folds have one chain each, as in R:{p_end}

{p 8 12 2}{cmd:. k_fold_cv, k_folds(10) num_chains(1) generate(oof) nolog}{p_end}
{p 8 12 2}{cmd:. list oof1 in 1/7}{p_end}
{p 8 12 2}{cmd:. bart_predict_for_test_data log_price oof1}{p_end}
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
The pseudo-R² is lower out of sample than in sample: the model overfits slightly (and the training sets of the folds are 10% smaller).{p_end}

{pstd}
How does the number of trees m change the out-of-sample error? R's vignette answers with {cmd:rmse_by_num_trees} over 12 numbers of trees from 5 to 5,000
and 200 random splits of the data, which takes about an hour on ten cores. The package has the same command,
{helpb rmse_by_num_trees}; this page runs it with its defaults (up to 200 trees, 4 replicates):{p_end}

{p 8 12 2}{cmd:. rmse_by_num_trees, nolog}{p_end}
{p 8 12 2}{cmd:. bartmachine_graph rmse_by_num_trees}{p_end}

    RMSE of each replicate (rows) by number of trees (columns)
                     trees5     trees10     trees20     trees30     trees40     trees50    trees100    trees150    trees200
    replicate1       0.2020      0.1520      0.1302      0.1324      0.1765      0.1004      0.1575      0.1385      0.1638
    replicate2       0.1225      0.1591      0.1381      0.1943      0.1593      0.1541      0.1593      0.1937      0.1346
    replicate3       0.1786      0.1331      0.1561      0.1301      0.1389      0.1252      0.1178      0.1316      0.1215
    replicate4       0.1140      0.1432      0.1237      0.1446      0.1533      0.1266      0.1575      0.1473      0.1440


{pstd}
In R's figure the error falls quickly up to about m = 50 and only slowly after that: with 5,000 trees the RMSE is about 3% lower than with 50, at
roughly a hundred times the computing time. That is why 50 is the default.{p_end}

{pstd}
Other hyperparameters may help too. R's {cmd:bartMachineCV} builds the model with the lowest out-of-sample RMSE of a grid, by 5-fold cross-validation: by
default m ∈ {c -(}50, 200{c )-}, k ∈ {c -(}2, 3, 5{c )-} and (ν, q) ∈ {c -(}(3, 0.90), (3, 0.99), (10, 0.75){c )-}. {cmd:k_fold_cv} takes the points of the grid ({cmd:k_cvs()},
{cmd:nu_q_cvs()} for the pairs of ν and q, {cmd:num_trees_cvs()}) and returns the options of the winner in {cmd:r(best_options)}, with which the model is fitted
again. The grid has R's order, in which m changes fastest, as ties go to the first point; the models of the folds have one chain, the final model
four. Points that differ only in (ν, q) share the models of their folds, whose draws are reweighted by the ratio of the priors of σ², as in R:{p_end}

{p 8 12 2}{cmd:. k_fold_cv, k_cvs(2 3 5) nu_q_cvs(3 0.9 3 0.99 10 0.75) num_trees_cvs(50 200) num_chains(1) nolog}{p_end}
{p 8 12 2}{cmd:. local best `r(best_options)'}{p_end}
{p 8 12 2}{cmd:. display "the winner: `best'"}{p_end}
{p 8 12 2}{cmd:. bart_machine log_price `predictors', `best' seed(1) num_chains(4) threads(`threads') name(cv) nolog}{p_end}
{p 8 12 2}{cmd:. estimates store cv}{p_end}

    Cross-validation: 18 points of the grid, loss: rmse
        1  k(2) nu(3) q(0.9) num_trees(50)          0.1402181
        2  k(2) nu(3) q(0.9) num_trees(200)         0.1283665
        3  k(2) nu(3) q(0.99) num_trees(50)         0.1402812
        4  k(2) nu(3) q(0.99) num_trees(200)        0.1283312  <- smallest
        5  k(2) nu(10) q(0.75) num_trees(50)        0.1400309
        6  k(2) nu(10) q(0.75) num_trees(200)       0.1288099
        7  k(3) nu(3) q(0.9) num_trees(50)          0.1397271
        8  k(3) nu(3) q(0.9) num_trees(200)         0.1349233
        9  k(3) nu(3) q(0.99) num_trees(50)         0.1397008
       10  k(3) nu(3) q(0.99) num_trees(200)        0.1348291
       11  k(3) nu(10) q(0.75) num_trees(50)        0.1396933
       12  k(3) nu(10) q(0.75) num_trees(200)       0.1351933
       13  k(5) nu(3) q(0.9) num_trees(50)          0.1493806
       14  k(5) nu(3) q(0.9) num_trees(200)         0.1506962
       15  k(5) nu(3) q(0.99) num_trees(50)         0.1492612
       16  k(5) nu(3) q(0.99) num_trees(200)        0.1506091
       17  k(5) nu(10) q(0.75) num_trees(50)        0.1493133
       18  k(5) nu(10) q(0.75) num_trees(200)       0.1504158
    the winner: k(2) nu(3) q(0.99) num_trees(200)
    
    Bayesian additive regression trees: regression            Number of obs =      160
    Response: log_price
    Predictors: symboling normalized_losses fuel_type aspiration num_doors body_style wheel_drive engine_location wheel_base length width height curb_weight engine_type num_cylinders engine_size fuel_system bore stroke compression_ratio horsepower peak_rpm city_mpg highway_mpg
    Trees = 200   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.057   ESS bulk =     80   ESS tail =    107
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model cv is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    training data size: n = 160 and p = 41 
    built in 0.2 secs on 4 cores, 4 chains, 200 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 0.014 
    avg sigsq estimate after burn-in: 0.00696 
    split R-hat for f(x), largest of 50 training rows: 1.124 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: 0.00016 of the variance of y (4 chains) 
    
    in-sample statistics:
     L1 = 7.3 
     L2 = 0.56 
     rmse = 0.06 
     Pseudo-Rsq = 0.9818
    p-val for shapiro-wilk test of normality of residuals: 0.04885 
    p-val for zero-mean noise: 0.98406 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()


{pstd}
The winning model has more trees. Its in-sample statistics are better than those of the default model, and so is its out-of-sample error, assessed
with the same folds (which favors it slightly, as its hyperparameters were chosen on the same data):{p_end}

{p 8 12 2}{cmd:. k_fold_cv, k_folds(10) num_chains(1) generate(oofcv) nolog}{p_end}
{p 8 12 2}{cmd:. bart_predict_for_test_data log_price oofcv1}{p_end}
{p 8 12 2}{cmd:. display "L1_err = " %9.5f r(L1_err) "   L2_err = " %9.6f r(L2_err) "   rmse = " %9.6f r(rmse) "   PseudoRsq = " %9.7f r(PseudoRsq)}{p_end}

    Cross-validation: 1 point of the grid, loss: rmse
        1  (the options of the model)               0.122073
    Errors of oofcv1 for log_price (160 observations), as R's:
      L1_err = 15.1241   L2_err = 2.38429   rmse = 0.122073   PseudoRsq = 0.922973
    L1_err = 15.12410   L2_err = 2.384290   rmse = 0.122073   PseudoRsq = 0.9229730


{pstd}
The hyperparameter α of the tree prior, which sets how likely nodes are to split a priori, can be cross-validated too ({cmd:alpha_cvs()}). Adding the
value 0.5, which favors smaller trees, doubles the grid to 36 points, run here as two grids of 18, one per value of α (the models of the folds are
shared only by points that differ in (ν, q), so the errors are the same); the lowest out-of-sample RMSE at each value of α shows that the default
wins:{p_end}

{p 8 12 2}{cmd:. k_fold_cv, k_cvs(2 3 5) nu_q_cvs(3 0.9 3 0.99 10 0.75) num_trees_cvs(50 200) alpha_cvs(0.5) num_chains(1) nolog}{p_end}
{p 8 12 2}{cmd:. display "alpha 0.5:  " %9.7f r(best_loss)}{p_end}
{p 8 12 2}{cmd:. k_fold_cv, k_cvs(2 3 5) nu_q_cvs(3 0.9 3 0.99 10 0.75) num_trees_cvs(50 200) alpha_cvs(0.95) num_chains(1) nolog}{p_end}
{p 8 12 2}{cmd:. display "alpha 0.95: " %9.7f r(best_loss)}{p_end}

    Cross-validation: 18 points of the grid, loss: rmse
        1  alpha(0.5) k(2) nu(3) q(0.9) num_trees(50) 0.1395367
        2  alpha(0.5) k(2) nu(3) q(0.9) num_trees(200) 0.1362865
        3  alpha(0.5) k(2) nu(3) q(0.99) num_trees(50) 0.1393937
        4  alpha(0.5) k(2) nu(3) q(0.99) num_trees(200) 0.136275  <- smallest
        5  alpha(0.5) k(2) nu(10) q(0.75) num_trees(50) 0.1400195
        6  alpha(0.5) k(2) nu(10) q(0.75) num_trees(200) 0.1363267
        7  alpha(0.5) k(3) nu(3) q(0.9) num_trees(50) 0.1449466
        8  alpha(0.5) k(3) nu(3) q(0.9) num_trees(200) 0.1447735
        9  alpha(0.5) k(3) nu(3) q(0.99) num_trees(50) 0.1448934
       10  alpha(0.5) k(3) nu(3) q(0.99) num_trees(200) 0.1446642
       11  alpha(0.5) k(3) nu(10) q(0.75) num_trees(50) 0.1450094
       12  alpha(0.5) k(3) nu(10) q(0.75) num_trees(200) 0.144569
       13  alpha(0.5) k(5) nu(3) q(0.9) num_trees(50) 0.1530821
       14  alpha(0.5) k(5) nu(3) q(0.9) num_trees(200) 0.1616269
       15  alpha(0.5) k(5) nu(3) q(0.99) num_trees(50) 0.1530573
       16  alpha(0.5) k(5) nu(3) q(0.99) num_trees(200) 0.1615505
       17  alpha(0.5) k(5) nu(10) q(0.75) num_trees(50) 0.1529453
       18  alpha(0.5) k(5) nu(10) q(0.75) num_trees(200) 0.1610312
    alpha 0.5:  0.1362750
    Cross-validation: 18 points of the grid, loss: rmse
        1  alpha(0.95) k(2) nu(3) q(0.9) num_trees(50) 0.1402181
        2  alpha(0.95) k(2) nu(3) q(0.9) num_trees(200) 0.1283665
        3  alpha(0.95) k(2) nu(3) q(0.99) num_trees(50) 0.1402812
        4  alpha(0.95) k(2) nu(3) q(0.99) num_trees(200) 0.1283312  <- smallest
        5  alpha(0.95) k(2) nu(10) q(0.75) num_trees(50) 0.1400309
        6  alpha(0.95) k(2) nu(10) q(0.75) num_trees(200) 0.1288099
        7  alpha(0.95) k(3) nu(3) q(0.9) num_trees(50) 0.1397271
        8  alpha(0.95) k(3) nu(3) q(0.9) num_trees(200) 0.1349233
        9  alpha(0.95) k(3) nu(3) q(0.99) num_trees(50) 0.1397008
       10  alpha(0.95) k(3) nu(3) q(0.99) num_trees(200) 0.1348291
       11  alpha(0.95) k(3) nu(10) q(0.75) num_trees(50) 0.1396933
       12  alpha(0.95) k(3) nu(10) q(0.75) num_trees(200) 0.1351933
       13  alpha(0.95) k(5) nu(3) q(0.9) num_trees(50) 0.1493806
       14  alpha(0.95) k(5) nu(3) q(0.9) num_trees(200) 0.1506962
       15  alpha(0.95) k(5) nu(3) q(0.99) num_trees(50) 0.1492612
       16  alpha(0.95) k(5) nu(3) q(0.99) num_trees(200) 0.1506091
       17  alpha(0.95) k(5) nu(10) q(0.75) num_trees(50) 0.1493133
       18  alpha(0.95) k(5) nu(10) q(0.75) num_trees(200) 0.1504158
    alpha 0.95: 0.1283312


{pstd}
R's {cmd:bartMachineCV} can also search the ranges of the values instead of trying every point ({cmd:search = "random"}, {cmd:"halving"} or {cmd:"bayesopt"}), and
{cmd:sample_k = TRUE} draws k along with the trees, so that one model averages over it. The package has the option {cmd:sample_k}, and
{helpb bart_machine_cv} has the searches.{p_end}

{pstd}
Predictions are made with {cmd:predict}. For the first seven automobiles:{p_end}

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
{bf:Assumption checking.} BART assumes that the noise has mean zero, is normal, has the same variance everywhere and is independent from row to row, and its results need a
Gibbs sampler that has converged. The package has a check for each assumption about the noise, with R's names: {cmd:check_assumption error_normality},
{cmd:check_assumption homoskedasticity} and {cmd:check_assumption independence}. Their help is that of {helpb check_assumption}. For the
sampler see {it:Convergence of the sampler} below. This section takes the three in turn on the model of the automobile data. (Whether a linear model
would have been enough is a question about the linear model, not an assumption of BART: see {it:Is a linear model enough?}, below.){p_end}

{pstd}
{bf:Mean-zero and normal noise.} {cmd:check_assumption error_normality} tests the residuals in two ways: the Shapiro-Wilk test of normality, and the t-test of a mean of zero, which is the
one in the model's summary. It shows the tests, which are then in {cmd:r(tests)}, and draws the normal QQ-plot of the residuals, as R does ({cmd:noplot}
leaves it out).{p_end}

{p 8 12 2}{cmd:. check_assumption error_normality, name(normality)}{p_end}

    Tests of the residuals: normal, with a mean of zero
      shapiro_wilk                   statistic =     0.9832   p-value = 0.0489
      t_test_mean_zero               statistic =    -0.0200   p-value = 0.9841


{pstd}
The mean of the residuals is not significantly different from zero, and the Shapiro-Wilk test just rejects normality at the 5% level; the QQ-plot
shows a mild departure, mostly in the lower tail. Its dashed line passes through the quartiles, as that of R's {cmd:qqline} does.{p_end}

{pstd}
{bf:Constant variance.} {cmd:check_assumption homoskedasticity} tests in three ways whether the noise has the same variance everywhere. It draws the residuals against the fitted
values:{p_end}

{p 8 12 2}{cmd:. check_assumption homoskedasticity, seed(1) name(variance) threads(`threads') nolog}{p_end}

    Tests of constant variance of the noise
      breusch_pagan                  statistic =    45.5803   p-value = 0.0713   df = 33
      white                          statistic =     1.1538   p-value = 0.5616   df = 2
      bart                           statistic =     0.2003   p-value = 0.4902


{pstd}
{cmd:df} is the number of linearly independent predictors after the factors are made dummies for the first test, and 2 for the second. The spread of the
residuals should not change with the fitted values, and here it does not visibly. A plot shows a fan plainly, but not every kind of non-constant
variance. The three tests each look for a different kind:{p_end}

{p 4 6 2}- {cmd:breusch_pagan}, Koenker's (1981) studentized form of the Breusch-Pagan test: nR² of the least-squares regression of the squared residuals on the
predictors, which has a χ² distribution with as many degrees of freedom as linearly independent predictors under constant variance. It sees variance
that changes linearly with the predictors, and is robust to non-normal noise.{p_end}
{p 4 6 2}- {cmd:white}, the special form of White's (1980) test: the same with the fitted values and their squares in place of the predictors. It sees variance
that follows the mean, as a fan does.{p_end}
{p 4 6 2}- {cmd:bart}, a permutation test: a BART model of the squared residuals on the predictors is compared, by its pseudo-R², with the same model fitted to
permuted squared residuals, as the test of all covariates does (see {it:Does a variable matter?}). It sees variance that depends on the predictors in
any way, also on a predictor that is not in the mean, at the cost of {cmd:num_permutations()} short fits.{p_end}

{pstd}
On the automobile data none of them finds evidence against constant variance at the 5% level, in agreement with the plot.{p_end}

{pstd}
The tests use the model's in-sample residuals. Residuals of models of the other folds, {cmd:residuals(out_of_fold)}, seem the better choice, as those in
the sample are shrunk toward zero, but a study of the error rates ({cmd:calibration/heteroskedasticity/} in the repository) showed the opposite: under
constant variance the in-sample residuals keep the tests at their level, while the out-of-fold ones reject too often with few records. The models of
the folds predict worse at the edges of the data, so that the variance of their residuals changes with the predictors even when the noise's does not.
The same study, run in R on the same engine, measured how often each test finds four kinds of non-constant variance: Breusch-Pagan and White find
variance that changes linearly or with the mean, and only the BART test finds a variance that depends on a predictor that is not in the mean.{p_end}

{pstd}
The shares of rejections at the 5% level, by Breusch-Pagan / White / BART:{p_end}

{p 4 6 2}- constant variance, which should give about 5%, with in-sample residuals: 5.5 / 5.0 / 4.0% with n = 200, and 3.0 / 4.0 / 2.5% with n = 500;{p_end}
{p 4 6 2}- the same with out-of-fold residuals: 9.5 / 8.0 / 12.5% with n = 200, and 5.0 / 6.0 / 5.5% with n = 500;{p_end}
{p 4 6 2}- a fan, σ = 0.05 + 2.5x₁²: 100 / 99 / 90% with n = 200, and 100 / 100 / 100% with n = 500;{p_end}
{p 4 6 2}- linear in x₁, σ = 0.5 + x₁: 97 / 87 / 47% with n = 200, and 100 / 100 / 61% with n = 500;{p_end}
{p 4 6 2}- U-shaped in x₁, σ = 0.2 + 2|x₁ - 0.5|: 10 / 74 / 59% with n = 200, and 8 / 98 / 89% with n = 500;{p_end}
{p 4 6 2}- U-shaped in x₃, which is not in the mean, σ = 0.2 + 2|x₃ - 0.5|: 10 / 4 / 69% with n = 200, and 7 / 4 / 89% with n = 500.{p_end}

{pstd}
The mean of these data is 5x₁ + 3x₂ with x₁, x₂, x₃ uniform, the models have the default settings and one chain, and the BART test has 39
permutations. There were 200 data sets for each n under constant variance, and 100 for each design and n otherwise; the other designs have in-sample
residuals.{p_end}

{pstd}
Choosing {cmd:heteroskedastic} because a test rejects uses the data twice, once to choose and once to fit, and a test can miss a moderate
heteroskedasticity when n is small. Since the heteroskedastic model contains the model with one σ², fitting it whenever prediction intervals matter is
a simpler rule, at the cost of its longer run time; the tests and the residual plot then serve to see why the two models' intervals differ.{p_end}

{pstd}
{bf:Independence of the rows.} BART assumes that the noise of different rows is independent. That cannot be tested in general: it needs the structure along which rows could depend
on each other, which only the user knows. {cmd:check_assumption independence} takes three kinds, each a variable of the data:{p_end}

{p 4 6 2}- {cmd:order()}, a time or a sequence number: the Ljung-Box test of the autocorrelation of the residuals in that order (Ljung and Box 1978) and the
Durbin-Watson statistic (Durbin and Watson 1950);{p_end}
{p 4 6 2}- {cmd:groups()}, rows that share something unmeasured: repeated measures of a person, the students of a school, a batch, a site, a family. The statistic
is the intraclass correlation of the residuals, whether residuals of one group are more alike than residuals of different groups;{p_end}
{p 4 6 2}- {cmd:coordinates()}, rows near each other in space: Moran's I on the nearest neighbours of each row (Moran 1950).{p_end}

{pstd}
For each structure it also fits a BART model of the residuals on it (the time, the group, the coordinates) and compares it with the same model fitted
to permuted residuals, which finds dependence of any shape: a drift in time, groups that differ, a smooth surface in space. The tests other than
Ljung-Box are permutation tests, exact under independence, since the residuals are then exchangeable along any structure. In a study
({cmd:calibration/independence/} in the repository) all seven kept their level on independent noise, and found strong dependence of each kind in 94 to
100% of the data sets. Weaker dependence is often missed, that within groups even with 500 records, so a test that does not reject does not rule it
out.{p_end}

{pstd}
R's function also draws a plot for each structure: the autocorrelations by lag, the mean residual of each group with a 95% interval, or each residual
against those of its neighbours. The package draws nothing here: {cmd:check_assumption independence} gives the tests and the residuals.{p_end}

{pstd}
The automobile data have no order, but cars of the same body style could share something that the predictors miss:{p_end}

{p 8 12 2}{cmd:. check_assumption independence, groups(body_style) seed(1) threads(`threads') nolog}{p_end}

    Tests of independence of the noise
      groups            groups       statistic =    -0.0007   p-value = 0.3900
      bart_groups       groups       statistic =     0.0193   p-value = 0.5750


{pstd}
There is no evidence of it. A group need not be a predictor: the next data are the scores of 300 students of 30 schools, simulated with a deviation
for each school (drawn by R and read from the file that R wrote, as the other simulated data of this section). The schools are given only to the test:{p_end}

{p 8 12 2}{cmd:. preserve}{p_end}
{p 8 12 2}{cmd:. import delimited using "`data'/independence_groups.csv", clear}{p_end}
{p 8 12 2}{cmd:. bart_machine score hours prior, seed(7) num_chains(1) threads(`threads') name(students) nolog}{p_end}
{p 8 12 2}{cmd:. check_assumption independence, groups(school) seed(7) threads(`threads') nolog}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      300
    Response: score
    Predictors: hours prior
    Trees = 50   draws = 1000   chains = 1   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.005   ESS bulk =    234   ESS tail =    487
    Model students is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    training data size: n = 300 and p = 2 
    built in 0.1 secs on 4 cores, 1 chain, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 5.741 
    avg sigsq estimate after burn-in: 5.28094 
    split R-hat for f(x), largest of 50 training rows: 1.053 (1 chain, halves only)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: NA (one chain cannot show it: see num_chains) 
    
    in-sample statistics:
     L1 = 530.64 
     L2 = 1363.22 
     rmse = 2.13 
     Pseudo-Rsq = 0.6928
    p-val for shapiro-wilk test of normality of residuals: 0.07357 
    p-val for zero-mean noise: 0.99115 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()
    Tests of independence of the noise
      groups            groups       statistic =     0.7593   p-value = 0.0050
      bart_groups       groups       statistic =     0.7673   p-value = 0.0250


{pstd}
Both tests reject, each with the smallest p value its permutations allow. The remedy is a random intercept for each school ({cmd:random_intercepts()}),
which needs the school as a column of the training data. On every fifth student, held out, it predicts much better:{p_end}

{p 8 12 2}{cmd:. generate held_out = mod(_n, 5) == 0}{p_end}
{p 8 12 2}{cmd:. bart_machine score hours prior if held_out == 0, seed(7) num_chains(1) threads(`threads') name(plain_s) nolog}{p_end}
{p 8 12 2}{cmd:. predict plain_mean if held_out == 1}{p_end}
{p 8 12 2}{cmd:. bart_machine score hours prior school if held_out == 0, random_intercepts(school) seed(7) num_chains(1) threads(`threads') name(intercept_s) nolog}{p_end}
{p 8 12 2}{cmd:. predict intercept_mean if held_out == 1}{p_end}
{p 8 12 2}{cmd:. bart_predict_for_test_data score plain_mean if held_out == 1}{p_end}
{p 8 12 2}{cmd:. display "out-of-sample RMSE, plain:             " %5.3f r(rmse)}{p_end}
{p 8 12 2}{cmd:. bart_predict_for_test_data score intercept_mean if held_out == 1}{p_end}
{p 8 12 2}{cmd:. display "out-of-sample RMSE, random intercepts: " %5.3f r(rmse)}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      240
    Response: score
    Predictors: hours prior
    Trees = 50   draws = 1000   chains = 1   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.024   ESS bulk =    203   ESS tail =    862
    Model plain_s is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    training data size: n = 240 and p = 2 
    built in 0.1 secs on 4 cores, 1 chain, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 5.595 
    avg sigsq estimate after burn-in: 5.00305 
    split R-hat for f(x), largest of 50 training rows: 1.090 (1 chain, halves only)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: NA (one chain cannot show it: see num_chains) 
    
    in-sample statistics:
     L1 = 407.66 
     L2 = 1015.69 
     rmse = 2.06 
     Pseudo-Rsq = 0.7103
    p-val for shapiro-wilk test of normality of residuals: 0.15589 
    p-val for zero-mean noise: 0.98888 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()
    
    Bayesian additive regression trees: regression            Number of obs =      240
    Response: score
    Predictors: hours prior school
    Trees = 50   draws = 1000   chains = 1   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.002   ESS bulk =     85   ESS tail =    330
    Model intercept_s is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    training data size: n = 240 and p = 2 
    built in 0.1 secs on 4 cores, 1 chain, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 5.595 
    avg sigsq estimate after burn-in: 0.81273 
    split R-hat for f(x), largest of 50 training rows: 1.074 (1 chain, halves only)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: NA (one chain cannot show it: see num_chains) 
    
    in-sample statistics:
     L1 = 133.5 
     L2 = 117.27 
     rmse = 0.7 
     Pseudo-Rsq = 0.9665
    p-val for shapiro-wilk test of normality of residuals: 0.9237 
    p-val for zero-mean noise: 0.98868 
    
    held-out error: summary(model, new_data = , new_y = )
    Errors of plain_mean for score (60 observations), as R's:
      L1_err = 131.1741   L2_err = 410.5587   rmse = 2.615845   PseudoRsq = 0.5558178
    out-of-sample RMSE, plain:             2.616
    Errors of intercept_mean for score (60 observations), as R's:
      L1_err = 57.52653   L2_err = 91.30064   rmse = 1.233563   PseudoRsq = 0.9012221
    out-of-sample RMSE, random intercepts: 1.232


{pstd}
The other two structures are given in the same way. Here the noise of 200 daily readings of ozone is autocorrelated:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/independence_order.csv", clear}{p_end}
{p 8 12 2}{cmd:. generate day = _n}{p_end}
{p 8 12 2}{cmd:. bart_machine ozone temperature wind, seed(8) num_chains(1) threads(`threads') name(days) nolog}{p_end}
{p 8 12 2}{cmd:. check_assumption independence, order(day) seed(8) threads(`threads') nolog}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      200
    Response: ozone
    Predictors: temperature wind
    Trees = 50   draws = 1000   chains = 1   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.005   ESS bulk =    154   ESS tail =    570
    Model days is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    training data size: n = 200 and p = 2 
    built in 0.1 secs on 4 cores, 1 chain, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 1.327 
    avg sigsq estimate after burn-in: 1.06179 
    split R-hat for f(x), largest of 50 training rows: 1.106 (1 chain, halves only)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: NA (one chain cannot show it: see num_chains) 
    
    in-sample statistics:
     L1 = 141.4 
     L2 = 155.84 
     rmse = 0.88 
     Pseudo-Rsq = 0.9365
    p-val for shapiro-wilk test of normality of residuals: 0.55428 
    p-val for zero-mean noise: 0.99146 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()
    Tests of independence of the noise
      ljung_box         order        statistic =   101.7917   p-value = 0.0000   df = 10
      durbin_watson     order        statistic =     1.0913   p-value = 0.0050
      bart_order        order        statistic =     0.4101   p-value = 0.0250


{pstd}
And the yields of 200 plots of land share a smooth surface over their places, east and north, that the predictors do not know:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/independence_coordinates.csv", clear}{p_end}
{p 8 12 2}{cmd:. bart_machine yield rain slope, seed(8) num_chains(1) threads(`threads') name(land) nolog}{p_end}
{p 8 12 2}{cmd:. check_assumption independence, coordinates(east north) seed(8) threads(`threads') nolog}{p_end}
{p 8 12 2}{cmd:. restore}{p_end}
{p 8 12 2}{cmd:. estimates restore cv}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      200
    Response: yield
    Predictors: rain slope
    Trees = 50   draws = 1000   chains = 1   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.015   ESS bulk =    129   ESS tail =    552
    Model land is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    training data size: n = 200 and p = 2 
    built in 0.1 secs on 4 cores, 1 chain, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 2.107 
    avg sigsq estimate after burn-in: 1.63565 
    split R-hat for f(x), largest of 50 training rows: 1.079 (1 chain, halves only)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: NA (one chain cannot show it: see num_chains) 
    
    in-sample statistics:
     L1 = 174.14 
     L2 = 247.01 
     rmse = 1.11 
     Pseudo-Rsq = 0.8741
    p-val for shapiro-wilk test of normality of residuals: 0.46393 
    p-val for zero-mean noise: 0.9984 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()
    Tests of independence of the noise
      morans_i          coordinates  statistic =     0.3904   p-value = 0.0050
      bart_coordinates  coordinates  statistic =     0.5680   p-value = 0.0250


{pstd}
Every test rejects. In R's plots the autocorrelations leave their 95% band at the first lags and fade, the intervals of most schools miss zero, and
the residuals rise with those of their neighbours. For an order or coordinates, adding the time or the coordinates as predictors lets the model follow
a drift or a surface; bartMachine has no model of autocorrelated noise.{p_end}

{pstd}
{bf:Is a linear model enough?.} R's vignette has this test among its {it:Tests}, as it is not an assumption of BART; here it comes with the checks of the residuals.{p_end}

{pstd}
The package can also check an assumption of the {it:linear} model: that the response is a linear function of the predictors. R's {cmd:linearity_test},
{helpb linearity_test} here, fits a linear model, builds a model of its residuals and compares its fit with that of models of null
draws of the residuals, as the test of all covariates (see {it:Does a variable matter?}) does. The null draws are not permutations but sign flips: each
residual keeps its record and its size, divided by √(1 - hᵢ) with hᵢ its leverage, and gets a random sign, and the regression on the design is taken
once more. If the noise is independent and symmetric about 0, a random sign does not change its distribution, whatever its variance, so the test keeps
its level when the noise has unequal variances, which permuting the residuals does not (the wild bootstrap, Wu 1986, Mammen 1993; a sign-flip test,
Hemerik, Goeman and Finos 2020). The scaling gives each record the variance of its noise again (Davidson and Flachaire 2008), and the second
regression makes the draws orthogonal to the design, as the residuals are (Freedman and Lane 1983).{p_end}

{p 8 12 2}{cmd:. estimates restore default}{p_end}
{p 8 12 2}{cmd:. linearity_test, threads(`threads') nolog}{p_end}
{p 8 12 2}{cmd:. estimates restore cv}{p_end}

    Linearity test: sign-flip test of all predictors in a model of the residuals of the linear regression
      pseudo R-squared of the model: 0.3735
      permutations: 100    p-value: 0.0099


{pstd}
None of the 100 models of null draws predicted them as well as the model of the actual residuals (p = 1/101, the smallest p value possible with 100
draws): a linear model misses part of the relationship.{p_end}


{pstd}
{bf:Convergence of the sampler.} BART also needs its Gibbs sampler to converge. R's {cmd:plot_convergence_diagnostics} draws four plots; the package has each of them: the draws of σ² by
iteration (the burn-in of the first chain, then the kept draws of each chain, with their average and a 95% band), the share of accepted
Metropolis-Hastings proposals in each iteration (a color per chain), and the average number of nodes and the average depth of the trees in each kept
draw:{p_end}

{p 8 12 2}{cmd:. plot_convergence_diagnostics}{p_end}

{pstd}
Each plot seems to show a stationary process, so the model seems to be burned in. Numerical diagnostics that compare several chains follow.{p_end}

{pstd}
{bf:Multiple chains.} {cmd:num_chains()} sets the number of chains. Each has its own burn-in of {cmd:num_burn_in()} iterations and draws {cmd:num_samples()}/{cmd:num_chains()} (rounded up)
samples, which are pooled. With {cmd:dispersed_starts}, each chain starts from trees drawn from the tree prior instead of from stumps, so that the chains
start in different places. When the training set is large, several chains with fewer draws each are better than one long chain: Tan et al. (2024) show
that the number of iterations the BART sampler needs to reach the region of high posterior probability grows with n, and that splitting a fixed budget
of draws among several chains lowers the RMSE and improves the coverage of credible intervals.{p_end}

{pstd}
We illustrate with the Friedman function (equation (6) below) with n = 500 and p = 10 predictors, five of which are noise. The header of
{cmd:bart_machine} gives the rank-normalized split R̂ and the bulk and tail effective sample sizes (Vehtari et al. 2021) of the draws of σ² ({cmd:e(rhat)},
{cmd:e(ess_bulk)}, {cmd:e(ess_tail)}):{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/friedman_chains.csv", clear}{p_end}
{p 8 12 2}{cmd:. bart_machine y x1-x10, num_chains(4) dispersed_starts seed(1) threads(`threads') name(fr) nolog}{p_end}
{p 8 12 2}{cmd:. estimates store fr}{p_end}
{p 8 12 2}{cmd:. plot_convergence_diagnostics}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      500
    Response: y
    Predictors: x1 x2 x3 x4 x5 x6 x7 x8 x9 x10
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.177   ESS bulk =     16   ESS tail =     42
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model fr is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    Dispersed starting trees ON
    training data size: n = 500 and p = 10 
    built in 0.1 secs on 4 cores, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 5.488 
    avg sigsq estimate after burn-in: 1.11491 
    split R-hat for f(x), largest of 50 training rows: 1.790 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: 0.002 of the variance of y (4 chains) 
    
    in-sample statistics:
     L1 = 325.92 
     L2 = 324.67 
     rmse = 0.81 
     Pseudo-Rsq = 0.9729
    p-val for shapiro-wilk test of normality of residuals: 0.9415 
    p-val for zero-mean noise: 0.99572 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()


{pstd}
R's {cmd:bart_machine_convergence_diagnostics} computes the same for the number of leaves of the sum of trees in each iteration and for the posterior
draws of f(x) at 50 evenly spaced training rows, and for each quantity the largest Geweke |z| over the chains, a within-chain test that compares the
mean of the first 10% of a chain's draws with the mean of its last 50%. In Stata, {helpb bart_machine_convergence} after a
fit prints the same text as R. In R's vignette the R̂ of the number of leaves is 1.288, and that of f(x) up to 1.790.{p_end}


{pstd}
Here the chains clearly disagree: 250 burn-in iterations are not enough for chains that start far apart. BART chains mix slowly, so R̂ is often above
1.01 at the default chain lengths. A longer burn-in and longer chains lower it, but need not lower the error, so compare settings by their error on
held-out data. The plot of the draws of σ² shows their slow descent in the first chain.{p_end}

{pstd}
Successive draws of a chain are strongly autocorrelated. With {cmd:thin(20)}, a chain runs 20 iterations after its burn-in for every draw it keeps, so
that the same number of draws covers a longer stretch of the chain. The sampling after burn-in takes about 20 times as long, but the memory for the
trees and the prediction time do not change:{p_end}

{p 8 12 2}{cmd:. bart_machine y x1-x10, num_chains(4) dispersed_starts thin(20) seed(1) threads(`threads') name(thin) nolog}{p_end}
{p 8 12 2}{cmd:. display "R-hat " %4.2f e(rhat) "   ESS bulk " %6.2f e(ess_bulk) "   ESS tail " %6.2f e(ess_tail)}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      500
    Response: y
    Predictors: x1 x2 x3 x4 x5 x6 x7 x8 x9 x10
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.174   ESS bulk =     16   ESS tail =     69
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model thin is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    Dispersed starting trees ON
    Thinning ON: 1 of every 20 sweeps after burn-in kept
    training data size: n = 500 and p = 10 
    built in 0.5 secs on 4 cores, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 5.488 
    avg sigsq estimate after burn-in: 0.99215 
    split R-hat for f(x), largest of 50 training rows: 1.304 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: 0.00051 of the variance of y (4 chains) 
    
    in-sample statistics:
     L1 = 302.2 
     L2 = 279.73 
     rmse = 0.75 
     Pseudo-Rsq = 0.9767
    p-val for shapiro-wilk test of normality of residuals: 0.75164 
    p-val for zero-mean noise: 0.99997 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()
    R-hat 1.17   ESS bulk 16.20   ESS tail 68.51



{pstd}
R̂ hardly changed (from 1.18 to 1.17), though the tail effective sample size rose from 42 to 69, with the same 1,000 draws (in R's vignette the R̂ of
the number of leaves fell from 1.29 to 1.05): the chains still do not agree, and thinning does not replace a longer burn-in. With {cmd:num_warm_start(5)},
the first 5 burn-in iterations instead draw every tree from the root down, scoring the split values of all predictors (He and Hahn 2023), which can be
a much faster way to a good start.{p_end}

{pstd}
{bf:Credible intervals and prediction intervals.} If we believe the priors and the model, the posterior draws give the approximate posterior distribution of f(x), and their quantiles are {it:credible intervals} for the conditional expectation of y. {it:Prediction intervals} for a new response add the noise: given a posterior sample, a new response is
normal around its prediction with that sample's σ², so the posterior predictive distribution is a mixture of as many normal distributions as there are
samples, and the interval has its quantiles as ends. For the 100th automobile:{p_end}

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
The prediction interval is wider, as it has the noise too. The Stata package does not give the posterior draws of f(x) themselves;
{helpb bartmachine_draws} writes those of σ² and of the numbers of splits.{p_end}

{pstd}
How often do the intervals contain their target? When f is known this can be checked: a credible interval should be compared with the true f(x), a
prediction interval with responses that were not used to build the model. We use the model of the Friedman function from above and 10,000 new
observations (drawn by R with {cmd:set.seed(13)}):{p_end}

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


{pstd}
The 95% credible intervals contain the true f(x) for 97.33% of the new observations, and the 95% prediction intervals contain the new response for
97.05%. The plots show the first 500 of them, against y and against the true f(x):{p_end}

{p 8 12 2}{cmd:. plot_y_vs_yhat in 1/500, intervals(prediction) outofsample}{p_end}
{p 8 12 2}{cmd:. preserve}{p_end}
{p 8 12 2}{cmd:. replace y = f}{p_end}
{p 8 12 2}{cmd:. plot_y_vs_yhat in 1/500, intervals(credible) outofsample}{p_end}
{p 8 12 2}{cmd:. restore}{p_end}

{pstd}
{bf:Use several chains for intervals.} With a single chain and the default of 50 trees, credible intervals are too narrow: over 40 simulated data sets
of the Friedman function, 95% credible intervals from one chain contained the true f(x) only 89% of the time for n = 250 and 85% for n = 1,000; with
four chains and the same number of draws, 97% for both. In R a model has one chain per core unless {cmd:num_chains} is set; in this package one per
thread. Set {cmd:num_chains(4)} or more whenever intervals matter; the chains do not need several threads, although they run faster on them.{p_end}

{pstd}
{bf:Checking the predictions.} The checks of {it:Assumption checking} ask whether the noise is as the model assumes. The functions of this section ask whether the predictions can be
trusted: whether the intervals of every level contain what they should, whether data simulated from the model look like the real data, where the model
is wrong on average, and which new rows it knows nothing about. They are new in version 2.4.0. Unless new data are given, the first and the third
judge a model on rows it was not fitted to: the training data are divided into folds, and each fold is predicted by a model with the same settings
(and one chain, unless the number of chains was set) fitted to the others. In-sample predictions would look too good. The checks are of the model in
memory; they show R's tables, which are then in {cmd:r()}, and draw R's plots ({cmd:noplot} leaves them out).{p_end}

{pstd}
{bf:Calibration.} If the predictive distribution is right, a central interval of {it:every} level contains the share of the responses that it states, not only the one of
95%. Then the probability integral transform (PIT) of a response, the share of its predictive distribution that lies below it, is uniform between 0
and 1 (Gneiting, Balabdaoui and Raftery 2007). {helpb check_calibration} computes the PIT of every row and tests its uniformity.
For the cross-validated model of the automobile data:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/automobile.csv", clear}{p_end}
{p 8 12 2}{cmd:. egen nmiss = rowmiss(_all)}{p_end}
{p 8 12 2}{cmd:. drop if nmiss > 0}{p_end}
{p 8 12 2}{cmd:. drop nmiss}{p_end}
{p 8 12 2}{cmd:. quietly bart_machine log_price `predictors', `best' seed(1) threads(4) name(cv) nolog}{p_end}
{p 8 12 2}{cmd:. estimates store cv}{p_end}
{p 8 12 2}{cmd:. check_calibration, seed(1) threads(`threads') noplot nolog}{p_end}

          test  statistic df   p_value   n
    1 location  0.6240070 NA 0.5326230 160
    2   spread -0.7411229 NA 0.4586189 160
    3 skewness -1.0195363 NA 0.3079484 160
    4  omnibus  1.9781021  3 0.5769641 160


{pstd}
The first three tests are the components of Neyman's smooth test (Neyman 1937), standard normal if the model is right. {cmd:location} is positive if the
responses are higher than predicted, {cmd:spread} is positive if the intervals are too narrow and negative if they are too wide, and {cmd:omnibus} is the sum
of the three squares. None of them finds anything here: the 50%, 80% and 95% intervals of the held-out rows contain 52.5%, 81.2% and 91.9% of the
prices.{p_end}

{pstd}
The check does not depend on the kind of noise, so it also serves for models with censored responses, unequal noise, quantiles or nonparametric
errors, where a test of normal residuals does not apply, and for counts. We use counts to show a model that fails. {cmd:bart_machine_count} fits Poisson
and negative binomial models with the log-linear BART of Murray (2021). The data below, 400 counts drawn by R with {cmd:set.seed(1)} (in
{cmd:data/counts.csv}), vary more than a Poisson distribution allows:{p_end}

{p 8 12 2}{cmd:. preserve}{p_end}
{p 8 12 2}{cmd:. import delimited using "`data'/counts.csv", clear}{p_end}
{p 8 12 2}{cmd:. quietly bart_machine_count y x1 x2, family(negative_binomial) seed(1) threads(4) name(nb) nolog}{p_end}
{p 8 12 2}{cmd:. estimates store nb}{p_end}
{p 8 12 2}{cmd:. quietly check_calibration, seed(1) threads(`threads') name(calibration_nb) nolog}{p_end}
{p 8 12 2}{cmd:. quietly bart_machine_count y x1 x2, seed(1) threads(4) name(poisson) nolog}{p_end}
{p 8 12 2}{cmd:. check_calibration, seed(1) threads(`threads') name(calibration_poisson) nolog}{p_end}

          test  statistic df      p_value   n
    1 location  -4.568419 NA 4.914175e-06 400
    2   spread  18.590045 NA 3.868561e-77 400
    3 skewness  -2.962469 NA 3.051826e-03 400
    4  omnibus 375.236431  3 5.113164e-81 400


{pstd}
The large positive {cmd:spread} says that the intervals of the Poisson model are far too narrow. The figure shows it: the PITs pile up at both ends, and
the 95% intervals contain only 67% of the counts. For the negative binomial model the omnibus test has p = 0.90, and the 95% intervals contain 94%.{p_end}

{pstd}
In each figure, the histogram of the PITs should be flat, within the band, and the share of the responses in the central interval of each level should
follow the dashed line. The Poisson model's intervals are too narrow at every level.{p_end}

{pstd}
Calibration is an average over the rows. Intervals that are too wide for some rows and too narrow for others can be right on the whole, as those of a
model with one σ² are when the noise changes with a predictor; the tests of {it:Constant variance} look for that. In a small simulation in R (60 data
sets of 300 rows per model; {cmd:calibration/model_diagnostics/} in the repository) the tests rejected right models in 0 to 7% of the data sets at the 5%
level and found overdispersed counts always.{p_end}

{pstd}
{bf:Simulated against observed responses.} A posterior predictive check (Gelman, Meng and Stern 1996) simulates new responses for the rows of the data from every posterior draw, and compares a
statistic of them with that of the data. It says in which respect a model fails. For the Poisson model, {cmd:check_posterior_predictive} gives:{p_end}

{p 8 12 2}{cmd:. check_posterior_predictive, seed(1) threads(`threads') noplot nolog}{p_end}

        statistic  observed      mean     lower     upper p_value num_draws
    1 share_zeros  0.192500  0.048510  0.027500  0.070000   0.000      1000
    2    variance 33.962249 17.657941 13.679826 22.223800   0.000      1000
    3    skewness  2.358803  2.513833  1.697597  3.802644   0.878      1000
    4         max 42.000000 34.873000 24.000000 50.000000   0.332      1000


{pstd}
The data have 19% zeros, where the Poisson model expects 5%, and twice the variance. The negative binomial model reproduces all four statistics
(smallest p-value 0.79). {cmd:statistics()} takes other choices. By default the simulated responses are in sample, since out-of-fold ones, which need
{cmd:k_folds()} fits, found the same faults about equally often in the simulation.{p_end}

{pstd}
To choose between models that differ in their noise, {cmd:log_predictive_density} adds up the logarithms of the densities that the models of the other
folds give to each held-out response; higher is better. The Poisson model comes first, the negative binomial model second:{p_end}

{p 8 12 2}{cmd:. log_predictive_density, seed(1) threads(`threads') nolog}{p_end}
{p 8 12 2}{cmd:. estimates restore nb}{p_end}
{p 8 12 2}{cmd:. log_predictive_density, seed(1) threads(`threads') nolog}{p_end}

      log_density       se     mean   n
    1   -1447.268 60.90164 -3.61817 400
      log_density      se      mean   n
    1   -1058.751 21.0303 -2.646878 400


{pstd}
The same seed gives both models the same folds, so the two can be compared row by row: {cmd:generate()} stores the log density of every one. The negative
binomial model is better by 389, with a standard error of 49. This is cross-validation, not its approximation by importance sampling (Vehtari, Gelman
and Gabry 2017), whose weights can be unstable for models as flexible as BART.{p_end}

{pstd}
{bf:Where the model is wrong.} A model can be calibrated on the whole and still predict too low in one part of the data. {cmd:check_systematic_error_regions} fits a small tree to the
held-out errors, which divides the rows into a few regions, and tests whether the mean error of each is more than such a search finds by chance: the
same tree is fitted to the errors with random signs. For the automobile data no region stands out (all p ≥ 0.865). In the next example, the model is
given only one of three predictors. The response, in {cmd:data/error_regions.csv} (500 rows drawn by R with {cmd:set.seed(1)}), is 2 x₁ plus 3 where x₂ > 0.8
and x₃ > 0.7, plus standard normal noise:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/error_regions.csv", clear}{p_end}
{p 8 12 2}{cmd:. quietly bart_machine y x1, seed(1) threads(4) name(without_x2_x3) nolog}{p_end}
{p 8 12 2}{cmd:. check_systematic_error_regions, search_in(x1 x2 x3) seed(1) threads(`threads') noplot nolog}{p_end}

                           region   n mean_error       lower       upper statistic
    1   x2 > 0.7776 & x3 > 0.6982  29  2.7422578  2.38488858  3.09962694 15.718368
    2 x2 <= 0.7776 & x3 <= 0.8824 345 -0.2106883 -0.32675819 -0.09461846 -3.570259
    3  x2 <= 0.7776 & x3 > 0.8824  43  0.2661251 -0.04936683  0.58161710  1.702301
    4  x2 > 0.7776 & x3 <= 0.6982  83 -0.1460732 -0.38785823  0.09571176 -1.201837
      p_value share_of_mse
    1   0.005  0.265659503
    2   0.145  0.018655669
    3   0.970  0.003709805
    4   1.000  0.002157398


{pstd}
The first region is, nearly, where the missing term is 3, and the predictions there are too low by 2.7. {helpb check_calibration}
finds nothing wrong with this model (omnibus p = 0.33): its σ² takes in what the mean leaves out. {cmd:search_in()} is what finds the region, as the
errors do not depend on the model's own predictor. Give it the variables that were left out, such as a time or a site. The test is exact for errors
that are symmetric about 0. For others it is approximate: with a right model, the smallest p-value was below 0.05 in 13% of the simulated data sets
for a binary response and in 10% for negative binomial counts, so for these take the regions as a hint.{p_end}

{pstd}
{bf:New rows far from the training data.} Beyond the training data the predictions of trees stay constant, and their intervals do not widen as they should, so neither shows that a prediction
is an extrapolation. {cmd:check_extrapolation} computes for each new row the dissimilarity index of Meyer and Pebesma (2021), its distance to the nearest
training row relative to the average distance between training rows, in which each predictor counts by its share of the splits. It flags rows whose
index is higher than those of the training rows among themselves (outliers aside), and names the predictors that are outside of their range. Three new
cars are the first three of the training data, but with 100, 200 and 600 horsepower and a width of 66, 66 and 90 inches:{p_end}

{p 8 12 2}{cmd:. restore}{p_end}
{p 8 12 2}{cmd:. estimates restore cv}{p_end}
{p 8 12 2}{cmd:. set obs 163}{p_end}
{p 8 12 2}{cmd:. foreach v of varlist `predictors' {c -(}}{p_end}
{p 8 12 2}{cmd:    replace `v' = `v'[_n - 160] in 161/163}{p_end}
{p 8 12 2}{cmd:. {c )-}}{p_end}
{p 8 12 2}{cmd:. replace horsepower = cond(_n == 161, 100, cond(_n == 162, 200, 600)) in 161/163}{p_end}
{p 8 12 2}{cmd:. replace width = cond(_n == 163, 90, 66) in 161/163}{p_end}
{p 8 12 2}{cmd:. check_extrapolation in 161/163, threads(`threads') noplot nolog}{p_end}

      dissimilarity flagged nearest           outside
    1    0.02560638   FALSE       1                  
    2    0.67449839   FALSE       2                  
    3    3.98780650    TRUE      77 width, horsepower


{pstd}
The third car has 600 horsepower and a width of 90 inches, where the training data end at 200 and 71.7. Its prediction should not be used, however
narrow its interval.{p_end}

{title:Understanding a model}

{pstd}
This section explores the model of the automobile data built above: which predictors it uses, tests of hypotheses about them, and how its predictions
depend on them.{p_end}

{pstd}
{bf:Variable importance.} Which variables are most important? The {it:inclusion proportion} of a predictor is the share of the splitting rules, among all those of the posterior
draws of the trees, that split on it. It varies from model to model, so R's {cmd:investigate_var_importance} averages it over 20 models (here with 20
trees each and the other settings of the cross-validated model). {helpb investigate_var_importance} builds those models,
and {cmd:bartmachine_graph investigate_var_importance} draws the averages with 95% confidence intervals. The commands that fit models again need the
estimation sample, so the model is fitted again on these data (the same seed gives the same model):{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/automobile.csv", clear}{p_end}
{p 8 12 2}{cmd:. egen nmiss = rowmiss(_all)}{p_end}
{p 8 12 2}{cmd:. drop if nmiss > 0}{p_end}
{p 8 12 2}{cmd:. drop nmiss}{p_end}
{p 8 12 2}{cmd:. bart_machine log_price `predictors', `best' seed(1) num_chains(4) threads(`threads') name(cv) nolog}{p_end}
{p 8 12 2}{cmd:. investigate_var_importance, num_replicates(20) num_trees(20) nolog}{p_end}
{p 8 12 2}{cmd:. bartmachine_graph investigate_var_importance}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      160
    Response: log_price
    Predictors: symboling normalized_losses fuel_type aspiration num_doors body_style wheel_drive engine_location wheel_base length width height curb_weight engine_type num_cylinders engine_size fuel_system bore stroke compression_ratio horsepower peak_rpm city_mpg highway_mpg
    Trees = 200   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.057   ESS bulk =     80   ESS tail =    107
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model cv is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    training data size: n = 160 and p = 41 
    built in 0.2 secs on 4 cores, 4 chains, 200 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 0.014 
    avg sigsq estimate after burn-in: 0.00696 
    split R-hat for f(x), largest of 50 training rows: 1.124 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: 0.00016 of the variance of y (4 chains) 
    
    in-sample statistics:
     L1 = 7.3 
     L2 = 0.56 
     rmse = 0.06 
     Pseudo-Rsq = 0.9818
    p-val for shapiro-wilk test of normality of residuals: 0.04885 
    p-val for zero-mean noise: 0.98406 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()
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
The predictors whose inclusion proportions are zero have a single value after the rows with missing values were dropped. Counting instead, for each
predictor, the trees that use it in at least one splitting rule ({cmd:type(trees)}; R: {cmd:type = "trees"}), a predictor that a tree splits on many times (to
fit a nonlinear effect, say) counts once:{p_end}

{p 8 12 2}{cmd:. investigate_var_importance, num_replicates(5) num_trees(20) type(trees) nolog}{p_end}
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
{cmd:bartmachine_draws, splits} writes the number of splits on each feature in each posterior draw.{p_end}

{pstd}
{bf:Tests.} R tests hypotheses about the relationship between the predictors and the response by permutation, conditional on the BART model: whether one variable,
a set of variables or any variable matters ({cmd:cov_importance_test}), and whether a linear model would have captured the relationship ({cmd:linearity_test},
which this vignette runs above, with the checks of the residuals). (The checks of BART's own assumptions are in {it:Assumption checking}.){p_end}

{pstd}
{bf:Does a variable matter?.} Does xⱼ affect the response, controlling for the other variables? We record the pseudo-R² of the model, then permute the column of xⱼ, which destroys
any relationship between xⱼ and y, build a model of the permuted data and record its "null" pseudo-R², and repeat. The p value is the share of the
models, the null ones and the model itself, whose pseudo-R² is at least as large: if b of B null samples are, p = (b + 1) / (B + 1), which is never
zero (Phipson and Smyth 2010). This test is conditional on the BART model and its priors being true. To test a set of covariates, the rows of their
columns are permuted together, which keeps the relations between them; to test all covariates, the response is permuted instead. The models of the
null samples have the settings of the model, including its number of chains. {cmd:cov_importance_test} does this, and
{cmd:bartmachine_graph cov_importance_test} shows the null samples and the model:{p_end}

{p 8 12 2}{cmd:. cov_importance_test width, nolog}{p_end}
{p 8 12 2}{cmd:. bartmachine_graph cov_importance_test}{p_end}
{p 8 12 2}{cmd:. cov_importance_test body_style, nolog}{p_end}
{p 8 12 2}{cmd:. bartmachine_graph cov_importance_test}{p_end}
{p 8 12 2}{cmd:. cov_importance_test width curb_weight city_mpg length horsepower body_style engine_size highway_mpg peak_rpm wheel_base, nolog}{p_end}
{p 8 12 2}{cmd:. bartmachine_graph cov_importance_test}{p_end}
{p 8 12 2}{cmd:. cov_importance_test, nolog}{p_end}
{p 8 12 2}{cmd:. bartmachine_graph cov_importance_test}{p_end}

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
{cmd:body_style} is a factor: its indicators are permuted together. Neither {cmd:width} (p = 0.98) nor {cmd:body_style} (p = 0.52) has a significant effect at the
5% level, and the ten most split-on variables together have an effect (p = 0.03), but not a strong one, although they clearly matter. Permuting
{cmd:width} leaves its information in the other predictors: this is an easy prediction problem with many collinear predictors, and the model recovers it
from {cmd:length}, {cmd:curb_weight}, {cmd:wheel_base} and the other size-related predictors. The other reason is the test statistic, the {it:in-sample} pseudo-R²: a
model with 200 trees fits its training data closely whatever its predictors are, and a permuted column, unrelated to the other predictors, can even
give the trees more ways to fit the training data. A large p value is therefore no proof that a variable is useless. The test of all covariates is
extremely significant (p < 0.01), as it should be.{p_end}

{pstd}
R's {cmd:cov_importance_test} can stop early ({cmd:stop_alpha}), as soon as the test cannot reject any more (the sequential p value of Besag and Clifford
1991); without an effect this saves most of the time. So can {cmd:cov_importance_test} with {cmd:stop_alpha()}. The tests above build all the null models, as
R's vignette does.{p_end}



{pstd}
{bf:Partial dependence.} How does xⱼ affect the response on average, after controlling for the other predictors? Friedman's (2001) partial dependence function{p_end}

{p 8 8 2}fⱼ(xⱼ) = E_(x₋ⱼ)[f(xⱼ, x₋ⱼ)]{p_end}

{pstd}
is estimated by f̂ⱼ(xⱼ) = 1/n ∑ᵢ₌₁ⁿ f̂(xⱼ, x_(-j,i)), the average prediction over the training data with xⱼ set to a value. As BART has a posterior
distribution, each draw gives such an average, and their quantiles are credible bands. R's {cmd:pd_plot} evaluates it at the 5th, 10th, 20th, ..., 90th
and 95th percentiles of the predictor, as {helpb pd_plot} does, which also draws it:{p_end}

{p 8 12 2}{cmd:. pd_plot horsepower}{p_end}
{p 8 12 2}{cmd:. matrix PD = r(pd)}{p_end}
{p 8 12 2}{cmd:. display "the price at the 5% quantile: " %6.0f exp(PD[1,2]) ", at the 95% quantile: " %6.0f exp(PD[rowsof(PD),2])}{p_end}
{p 8 12 2}{cmd:. pd_plot stroke}{p_end}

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
Over most of the range of {cmd:horsepower}, the price is predicted to increase by about $2,180 (from $9,390 to $11,580, the exponentials of the partial
dependence at the 5th and 95th percentiles), holding all else constant. {cmd:stroke} seemed relatively unimportant, and its partial dependence is small,
yet nonlinear.{p_end}

{pstd}
{bf:Drawing the trees.} The sections above summarize a model over all its trees. The trees themselves can be drawn: with {cmd:print_tree_illustrations}, a fit draws, after the
model is built, the trees of every posterior sample side by side into a PNG file in the working directory: {cmd:BART_sample_00001.png},
{cmd:BART_sample_00002.png}, and so on, in the place of files of these names. A default model would write 1,000 pictures of 50 trees, and a picture grows
wider with every leaf (up to 30,000 pixels), so this is meant for few trees and few samples. Here is a model of the automobile data with three trees
and four posterior samples:{p_end}

{p 8 12 2}{cmd:. quietly bart_machine log_price `predictors', num_trees(3) num_samples(4) num_chains(1) seed(10) nolog print_tree_illustrations}{p_end}
{p 8 12 2}{cmd:. local pictures : dir "." files "BART_sample_*.png"}{p_end}
{p 8 12 2}{cmd:. local pictures : list sort pictures}{p_end}
{p 8 12 2}{cmd:. display `"`pictures'"'}{p_end}
{p 8 12 2}{cmd:. copy BART_sample_00001.png tree_illustrations.png, replace}{p_end}
{p 8 12 2}{cmd:. foreach picture of local pictures {c -(}}{p_end}
{p 8 12 2}{cmd:    erase "`picture'"}{p_end}
{p 8 12 2}{cmd:. {c )-}}{p_end}

    "BART_sample_00001.png" "BART_sample_00002.png" "BART_sample_00003.png" "BART_sample_00004.png"


{pstd}
A record starts at the top of each tree. At a split (black) it goes to the left if it satisfies the rule and to the right otherwise, until it reaches
a leaf (blue). A nominal predictor is split through the indicators of its levels, so {cmd:wheel_drive_fwd <= 0} sends the cars without front-wheel drive
to the left. For regression, the value of a leaf is on the scale of the response (here the logarithm of the price), as if its tree were the whole
model, rounded to three significant digits. The prediction of the sample is the sum of the three values that a record reaches less twice (m - 1 times)
the middle of the range of y, around which every tree is centered. For classification the values are those of the trees on the probit scale. For a
model that handles missing values, the picture does not show the side to which a split sends them; {cmd:extract_raw_node_data} returns it, with everything
else about the nodes.{p_end}

{pstd}
The option works for regression, for two classes, for ordinal responses and for the extensions of the model (a linear part, random intercepts,
censoring, heteroskedastic noise), whose picture has the trees of f only, and for the model that the cross-validated fit finally builds. Models of
more than two classes and those built on the fits (causal effects, survival, recurrent events, hurdles) refuse it.{p_end}

{title:Missing data and variable selection}

{pstd}
This section fits models to data with missing values and selects the predictors that matter (the methods are in {it:Missing data in bartMachine} and
{it:Variable selection by permutation} above).{p_end}

{pstd}
{bf:Incorporating missing data.} bartMachine handles missing values natively ("Missing Incorporated in Attributes", Twala et al. 2008; Kapelner and Bleich 2015): a splitting rule
sends the rows with a missing value to the left or to the right, or splits on whether the value is missing. In Stata {cmd:use_missing_data} turns this on
(without it, a missing predictor is an error). With {cmd:missing_indicators}, indicators of the missing values are added to the predictors. A model of all
201 automobiles:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/automobile.csv", clear}{p_end}
{p 8 12 2}{cmd:. bart_machine log_price `predictors', use_missing_data missing_indicators seed(1) threads(4) name(missing) nolog}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      201
    Response: log_price
    Predictors: symboling normalized_losses fuel_type aspiration num_doors body_style wheel_drive engine_location wheel_base length width height curb_weight engine_type num_cylinders engine_size fuel_system bore stroke compression_ratio horsepower peak_rpm city_mpg highway_mpg
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.409   ESS bulk =      9   ESS tail =     42
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model missing is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    Missing data feature ON
    training data size: n = 201 and p = 50 
    built in 0 secs on 4 cores, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 0.016 
    avg sigsq estimate after burn-in: 0.00879 
    split R-hat for f(x), largest of 50 training rows: 1.524 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: 0.00071 of the variance of y (4 chains) 
    
    in-sample statistics:
     L1 = 10.9 
     L2 = 0.95 
     rmse = 0.07 
     Pseudo-Rsq = 0.9811
    p-val for shapiro-wilk test of normality of residuals: 0.22953 
    p-val for zero-mean noise: 0.94426 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()


{pstd}
The model has the 41 rows with missing values, and p rose from 41 to 50. (For the least-squares estimate of σ² in the summary, a missing value is
replaced by the mean of its column.) The nine new predictors are a level of {cmd:engine_location}, a level of {cmd:engine_type} and two levels of
{cmd:fuel_system}, which only the rows with missing values have, and the indicators of the five predictors with missing values:{p_end}

{p 8 12 2}{cmd:. local new_features `e(features)'}{p_end}
{p 8 12 2}{cmd:. local new : list new_features - features_complete}{p_end}
{p 8 12 2}{cmd:. display "`new'"}{p_end}

    engine_location_rear engine_type_rotor fuel_system_4bbl fuel_system_spfi M_normalized_losses M_bore M_stroke M_horsepower M_peak_rpm


{pstd}
Missing values in new data are handled the same way, and they widen the credible intervals. For the rest of this section we use a model without the
indicators, and suppose that {cmd:curb_weight} and {cmd:symboling} of the 20th automobile were unknown:{p_end}

{p 8 12 2}{cmd:. bart_machine log_price `predictors', use_missing_data seed(1) num_chains(4) threads(`threads') name(missing2) nolog}{p_end}
{p 8 12 2}{cmd:. predict lo hi in 20, credible}{p_end}
{p 8 12 2}{cmd:. list lo hi in 20}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      201
    Response: log_price
    Predictors: symboling normalized_losses fuel_type aspiration num_doors body_style wheel_drive engine_location wheel_base length width height curb_weight engine_type num_cylinders engine_size fuel_system bore stroke compression_ratio horsepower peak_rpm city_mpg highway_mpg
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.060   ESS bulk =     50   ESS tail =    149
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model missing2 is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    Missing data feature ON
    training data size: n = 201 and p = 45 
    built in 0 secs on 4 cores, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 0.017 
    avg sigsq estimate after burn-in: 0.00923 
    split R-hat for f(x), largest of 50 training rows: 1.347 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: 0.00064 of the variance of y (4 chains) 
    
    in-sample statistics:
     L1 = 11.2 
     L2 = 1.01 
     rmse = 0.07 
     Pseudo-Rsq = 0.98
    p-val for shapiro-wilk test of normality of residuals: 0.58793 
    p-val for zero-mean noise: 0.96847 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()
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
To impute missing values instead, do so before fitting.{p_end}

{pstd}
{bf:Selecting variables.} Variable selection by permutation (Bleich et al. 2014) compares the inclusion proportions of the predictors, averaged over 10 models, with those of
100 models of permuted responses, all with 20 trees so that the predictors compete. Three rules select a predictor: the {it:local} one if its proportion
exceeds the 1 - α quantile of its own null distribution, the {it:global max} one if it exceeds that of the maximum over the predictors of the null
proportions, and the {it:global SE} one by a threshold from the mean and standard deviation of its null proportions with a multiplier shared by all
predictors. The local rule is the least strict and the global max rule the strictest. All these models have uniform split probabilities, whatever the
prior of the model: the sparse prior, on by default since bartMachine 2.3.0, piles the splits of every model, the null ones included, onto a few
predictors, which raises the cutoffs until hardly anything is selected. {helpb var_selection_by_permute} applies them, and
{cmd:bartmachine_graph var_selection_by_permute} draws the proportions and the cutoffs of the three rules. The models on permuted responses have one
chain, as in R:{p_end}

{p 8 12 2}{cmd:. var_selection_by_permute, num_chains(1) nolog}{p_end}
{p 8 12 2}{cmd:. bartmachine_graph var_selection_by_permute}{p_end}

    Variables selected (features of the model: a factor has one per level)
      local rule:      wheel_base width curb_weight horsepower city_mpg body_style_convertible engine_type_l engine_type_ohc
      global SE rule:  horsepower body_style_convertible
      global max rule: curb_weight horsepower


{pstd}
Which rule is best depends on how sparse the problem is, which is usually unknown. R's {cmd:var_selection_by_permute_cv} chooses the rule by
cross-validation, and here it chooses the local rule. The package has it as {helpb var_selection_by_permute##var_selection_by_permute_cv:var_selection_by_permute_cv}, with
R's results; it repeats the selection in every fold, so this page does not run it.{p_end}

{title:Priors and interactions}

{pstd}
This section shapes the prior of the model: weights on the predictors, which of them interact and which may interact, and a grid of split values.{p_end}

{pstd}
{bf:Informed prior information on covariates.} Prior information about the predictors can be given as weights ({cmd:cov_prior_vec()}), which the engine normalizes into probabilities: covariates
believed to matter are then proposed more often for splitting rules. We demonstrate with the Friedman (1991) function,{p_end}

{p 8 8 2}y = 10 sin(π x₁ x₂) + 20 (x₃ - 0.5)² + 10 x₄ + 5 x₅ + ε, ε ~ Nₙ(0, σ² I),   (7){p_end}

{pstd}
with 5 predictors that matter and 95 that do not, and σ = 1: 500 observations for training and 500 for testing (drawn by R with {cmd:set.seed(11)}). We
give the five true covariates ten times the weight of the others and compare the RMSE on the test data:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/friedman_informed_train.csv", clear}{p_end}
{p 8 12 2}{cmd:. local prior : display _dup(5) "10 " _dup(95) "1 "}{p_end}
{p 8 12 2}{cmd:. bart_machine y x1-x100, nosparse seed(1) num_chains(4) threads(`threads') name(uninformed) nolog}{p_end}
{p 8 12 2}{cmd:. estimates store uninformed}{p_end}
{p 8 12 2}{cmd:. bart_machine y x1-x100, cov_prior_vec(`prior') nosparse seed(1) num_chains(4) threads(`threads') name(informed) nolog}{p_end}
{p 8 12 2}{cmd:. estimates store informed}{p_end}
{p 8 12 2}{cmd:. bart_machine y x1-x100, sparse seed(1) num_chains(4) threads(`threads') name(sparse) nolog}{p_end}
{p 8 12 2}{cmd:. estimates store sparse}{p_end}
{p 8 12 2}{cmd:. import delimited using "`data'/friedman_informed_test.csv", clear}{p_end}
{p 8 12 2}{cmd:. estimates restore uninformed}{p_end}
{p 8 12 2}{cmd:. predict yhat_u}{p_end}
{p 8 12 2}{cmd:. bart_predict_for_test_data y yhat_u}{p_end}
{p 8 12 2}{cmd:. display "RMSE, uninformed: " %9.7f r(rmse)}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      500
    Response: y
    Predictors: x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15 x16 x17 x18 x19 x20 x21 x22 x23 x24 x25 x26 x27 x28 x29 x30 x31 x32 x33 x34 x35 x36 x37 x38 x39 x40 x41 x42 x43 x44 x45 x46 x47 x48 x49 x50 x51 x52 x53 x54 x55 x56 x57 x58 x59 x60 x61 x62 x63 x64 x65 x66 x67 x68 x69 x70 x71 x72 x73 x74 x75 x76 x77 x78 x79 x80 x81 x82 x83 x84 x85 x86 x87 x88 x89 x90 x91 x92 x93 x94 x95 x96 x97 x98 x99 x100
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.695   ESS bulk =      6   ESS tail =     31
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model uninformed is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    training data size: n = 500 and p = 100 
    built in 0.1 secs on 4 cores, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 5.267 
    avg sigsq estimate after burn-in: 2.12834 
    split R-hat for f(x), largest of 50 training rows: 1.806 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: 0.0049 of the variance of y (4 chains) 
    
    in-sample statistics:
     L1 = 417.26 
     L2 = 563.86 
     rmse = 1.06 
     Pseudo-Rsq = 0.9532
    p-val for shapiro-wilk test of normality of residuals: 0.0124 
    p-val for zero-mean noise: 0.98461 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()
    
    Bayesian additive regression trees: regression            Number of obs =      500
    Response: y
    Predictors: x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15 x16 x17 x18 x19 x20 x21 x22 x23 x24 x25 x26 x27 x28 x29 x30 x31 x32 x33 x34 x35 x36 x37 x38 x39 x40 x41 x42 x43 x44 x45 x46 x47 x48 x49 x50 x51 x52 x53 x54 x55 x56 x57 x58 x59 x60 x61 x62 x63 x64 x65 x66 x67 x68 x69 x70 x71 x72 x73 x74 x75 x76 x77 x78 x79 x80 x81 x82 x83 x84 x85 x86 x87 x88 x89 x90 x91 x92 x93 x94 x95 x96 x97 x98 x99 x100
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.320   ESS bulk =     10   ESS tail =     83
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model informed is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    training data size: n = 500 and p = 100 
    built in 0.1 secs on 4 cores, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 5.267 
    avg sigsq estimate after burn-in: 1.05519 
    split R-hat for f(x), largest of 50 training rows: 1.985 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: 0.0032 of the variance of y (4 chains) 
    
    in-sample statistics:
     L1 = 286.99 
     L2 = 261 
     rmse = 0.72 
     Pseudo-Rsq = 0.9783
    p-val for shapiro-wilk test of normality of residuals: 0.55206 
    p-val for zero-mean noise: 0.9939 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()
    
    Bayesian additive regression trees: regression            Number of obs =      500
    Response: y
    Predictors: x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15 x16 x17 x18 x19 x20 x21 x22 x23 x24 x25 x26 x27 x28 x29 x30 x31 x32 x33 x34 x35 x36 x37 x38 x39 x40 x41 x42 x43 x44 x45 x46 x47 x48 x49 x50 x51 x52 x53 x54 x55 x56 x57 x58 x59 x60 x61 x62 x63 x64 x65 x66 x67 x68 x69 x70 x71 x72 x73 x74 x75 x76 x77 x78 x79 x80 x81 x82 x83 x84 x85 x86 x87 x88 x89 x90 x91 x92 x93 x94 x95 x96 x97 x98 x99 x100
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.173   ESS bulk =     16   ESS tail =    173
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model sparse is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    training data size: n = 500 and p = 100 
    built in 0.1 secs on 4 cores, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 5.267 
    avg sigsq estimate after burn-in: 1.04388 
    split R-hat for f(x), largest of 50 training rows: 1.902 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: 0.0023 of the variance of y (4 chains) 
    
    in-sample statistics:
     L1 = 295.59 
     L2 = 272.99 
     rmse = 0.74 
     Pseudo-Rsq = 0.9774
    p-val for shapiro-wilk test of normality of residuals: 0.61453 
    p-val for zero-mean noise: 0.9675 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()
    Errors of yhat_u for y (500 observations), as R's:
      L1_err = 621.8223   L2_err = 1233.375   rmse = 1.570589   PseudoRsq = 0.8946511
    RMSE, uninformed: 1.5705892

{p 8 12 2}{cmd:. estimates restore informed}{p_end}
{p 8 12 2}{cmd:. predict yhat_i}{p_end}
{p 8 12 2}{cmd:. bart_predict_for_test_data y yhat_i}{p_end}
{p 8 12 2}{cmd:. display "RMSE, informed: " %9.7f r(rmse)}{p_end}

    Errors of yhat_i for y (500 observations), as R's:
      L1_err = 495.7605   L2_err = 778.081   rmse = 1.247462   PseudoRsq = 0.9335401
    RMSE, informed: 1.2474622


{pstd}
Both models turn off the sparse prior ({cmd:nosparse}), which is on by default since bartMachine 2.3.0, so that the weights are the only prior
information. A correctly informed prior improves the predictions substantially. Which predictors matter is often unknown; with {cmd:sparse} the weights
are parameters with the sparse Dirichlet prior of Linero (2018), drawn in every Gibbs iteration from the second half of the burn-in on; weights given
as above are then their prior means:{p_end}

{p 8 12 2}{cmd:. estimates restore sparse}{p_end}
{p 8 12 2}{cmd:. predict yhat_s}{p_end}
{p 8 12 2}{cmd:. bart_predict_for_test_data y yhat_s}{p_end}
{p 8 12 2}{cmd:. display "RMSE, sparse prior: " %9.7f r(rmse)}{p_end}

    Errors of yhat_s for y (500 observations), as R's:
      L1_err = 499.5404   L2_err = 756.9413   rmse = 1.230399   PseudoRsq = 0.9353458
    RMSE, sparse prior: 1.2303994


{pstd}
In R the posterior means of the weights ({cmd:bart_machine_sparse$fit$split_probs}) single out the five predictors that matter: 0.284, 0.253, 0.158, 0.142
and 0.089 for x₁, x₂, x₄, x₃ and x₅, and at most 0.007 for the others; the package does not return them. By default the weights of the indicators of a
factor's levels are divided by the number of levels, so that a factor has the weight of a numeric column. With {cmd:factor_orders(30)}, every factor with
more than two levels is represented by 30 numeric predictors instead, each with the levels in a random order, so that a split separates two random
sets of levels, as in flexBART (Deshpande 2025).{p_end}

{pstd}
{bf:Interaction effect detection.} Two variables interact in a tree if they appear together on a path from the root to a leaf: for each splitting rule on xⱼ we count the rules on xₖ
below it, adding the counts of (j, k) and (k, j). Summed over the trees and the posterior draws, and averaged over 25 models (of 20 trees, with
{helpb investigate_var_importance##interaction_investigator:interaction_investigator}), they show which interactions the model uses. On the Friedman function with 10 covariates
(500 observations, drawn by R with {cmd:set.seed(12)}):{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/friedman_interactions_train.csv", clear}{p_end}
{p 8 12 2}{cmd:. bart_machine y x1-x10, seed(1) num_chains(4) threads(`threads') name(fr10) nolog}{p_end}
{p 8 12 2}{cmd:. estimates store fr10}{p_end}
{p 8 12 2}{cmd:. interaction_investigator, num_replicates(25) num_trees(20) nolog}{p_end}
{p 8 12 2}{cmd:. bartmachine_graph interaction_investigator, num_var_plot(10)}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      500
    Response: y
    Predictors: x1 x2 x3 x4 x5 x6 x7 x8 x9 x10
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.253   ESS bulk =     12   ESS tail =     50
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model fr10 is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    training data size: n = 500 and p = 10 
    built in 0.1 secs on 4 cores, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 5.488 
    avg sigsq estimate after burn-in: 1.09211 
    split R-hat for f(x), largest of 50 training rows: 1.723 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: 0.002 of the variance of y (4 chains) 
    
    in-sample statistics:
     L1 = 326.83 
     L2 = 322.38 
     rmse = 0.8 
     Pseudo-Rsq = 0.9731
    p-val for shapiro-wilk test of normality of residuals: 0.73737 
    p-val for zero-mean noise: 0.9665 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()
    Interaction counts: mean over the models (r(sd): their standard deviation)
    (the matrix of 10 x 10 means is not shown here; the graph shows the largest)


{pstd}
The interaction between x₁ and x₂ is by far the most important one: the model finds the single true interaction, sin(π x₁ x₂). Which of these
interactions are {it:significant} is not addressed here.{p_end}

{pstd}
{bf:Interaction constraints.} {cmd:interaction_constraints()} restricts which predictors may interact: groups of predictors, separated by commas. Below splits on predictors of the
groups, a node may only split on a predictor that shares one group with all of them; predictors in no group are unconstrained. A group of one
predictor makes its effect additive. In the Friedman function only x₁ and x₂ interact, so we allow that interaction alone, and compare with the
default model on 1,000 test observations:{p_end}

{p 8 12 2}{cmd:. bart_machine y x1-x10, interaction_constraints(x1 x2, x3, x4, x5) seed(1) num_chains(4) threads(`threads') name(constrained) nolog}{p_end}
{p 8 12 2}{cmd:. estimates store constrained}{p_end}
{p 8 12 2}{cmd:. import delimited using "`data'/friedman_interactions_test.csv", clear}{p_end}
{p 8 12 2}{cmd:. estimates restore fr10}{p_end}
{p 8 12 2}{cmd:. predict yhat_d}{p_end}
{p 8 12 2}{cmd:. bart_predict_for_test_data y yhat_d}{p_end}
{p 8 12 2}{cmd:. display "RMSE, default: " %9.7f r(rmse)}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      500
    Response: y
    Predictors: x1 x2 x3 x4 x5 x6 x7 x8 x9 x10
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.115   ESS bulk =     26   ESS tail =    360
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model constrained is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    number of specified covariate interactivity constraints = 4.
    training data size: n = 500 and p = 10
    built in 0.1 secs on 4 cores, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 5.488 
    avg sigsq estimate after burn-in: 1.0696 
    split R-hat for f(x), largest of 50 training rows: 1.919 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: 0.0016 of the variance of y (4 chains) 
    
    in-sample statistics:
     L1 = 327.11 
     L2 = 330.63 
     rmse = 0.81 
     Pseudo-Rsq = 0.9724
    p-val for shapiro-wilk test of normality of residuals: 0.50813 
    p-val for zero-mean noise: 0.94309 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()
    Errors of yhat_d for y (1000 observations), as R's:
      L1_err = 960.7154   L2_err = 1484.468   rmse = 1.218388   PseudoRsq = 0.9399702
    RMSE, default: 1.2183876

{p 8 12 2}{cmd:. estimates restore constrained}{p_end}
{p 8 12 2}{cmd:. predict yhat_c}{p_end}
{p 8 12 2}{cmd:. bart_predict_for_test_data y yhat_c}{p_end}
{p 8 12 2}{cmd:. display "RMSE, constrained: " %9.7f r(rmse)}{p_end}

    Errors of yhat_c for y (1000 observations), as R's:
      L1_err = 937.6766   L2_err = 1396.516   rmse = 1.181743   PseudoRsq = 0.9435269
    RMSE, constrained: 1.1817426


{pstd}
The noise predictors x₆, …, x₁₀ belong to no group and remain unconstrained. Correct constraints improve the predictions, as an informed prior does.{p_end}

{pstd}
{bf:Split values from a grid.} By default the value of a splitting rule is drawn from the distinct values of the predictor in the node. With {cmd:num_cuts()} it is drawn from a grid of
that many evenly spaced cuts over the range of the predictor, which can help when predictors are heavy-tailed. Three log-normal predictors, two with a
linear effect (drawn by R with {cmd:set.seed(2)}):{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/heavy_tailed_train.csv", clear}{p_end}
{p 8 12 2}{cmd:. bart_machine y x1 x2 x3, seed(2) num_chains(4) threads(`threads') name(heavy) nolog}{p_end}
{p 8 12 2}{cmd:. estimates store heavy}{p_end}
{p 8 12 2}{cmd:. bart_machine y x1 x2 x3, num_cuts(100) seed(2) num_chains(4) threads(`threads') name(grid) nolog}{p_end}
{p 8 12 2}{cmd:. estimates store grid}{p_end}
{p 8 12 2}{cmd:. import delimited using "`data'/heavy_tailed_test.csv", clear}{p_end}
{p 8 12 2}{cmd:. estimates restore heavy}{p_end}
{p 8 12 2}{cmd:. predict yhat_h}{p_end}
{p 8 12 2}{cmd:. bart_predict_for_test_data y yhat_h}{p_end}
{p 8 12 2}{cmd:. display "RMSE, default: " %9.5f r(rmse)}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      300
    Response: y
    Predictors: x1 x2 x3
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.452   ESS bulk =      8   ESS tail =     42
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model heavy is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    training data size: n = 300 and p = 3 
    built in 0 secs on 4 cores, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 0.944 
    avg sigsq estimate after burn-in: 1.21417 
    split R-hat for f(x), largest of 50 training rows: 2.000 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: 0.000054 of the variance of y (4 chains) 
    
    in-sample statistics:
     L1 = 184.45 
     L2 = 186.77 
     rmse = 0.79 
     Pseudo-Rsq = 0.9995
    p-val for shapiro-wilk test of normality of residuals: 0.21174 
    p-val for zero-mean noise: 0.99367 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()
    
    Bayesian additive regression trees: regression            Number of obs =      300
    Response: y
    Predictors: x1 x2 x3
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.061   ESS bulk =     62   ESS tail =    337
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model grid is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    Split point grid ON: 100 evenly spaced cuts per predictor
    training data size: n = 300 and p = 3 
    built in 0 secs on 4 cores, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 0.944 
    avg sigsq estimate after burn-in: 1.54963 
    split R-hat for f(x), largest of 50 training rows: 1.647 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: 0.000026 of the variance of y (4 chains) 
    
    in-sample statistics:
     L1 = 261.07 
     L2 = 350.19 
     rmse = 1.08 
     Pseudo-Rsq = 0.999
    p-val for shapiro-wilk test of normality of residuals: 0.48637 
    p-val for zero-mean noise: 0.97965 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()
    Errors of yhat_h for y (1000 observations), as R's:
      L1_err = 6155.54   L2_err = 1786010   rmse = 42.26121   PseudoRsq = 0.5398572
    RMSE, default: 42.26121

{p 8 12 2}{cmd:. estimates restore grid}{p_end}
{p 8 12 2}{cmd:. predict yhat_g}{p_end}
{p 8 12 2}{cmd:. bart_predict_for_test_data y yhat_g}{p_end}
{p 8 12 2}{cmd:. display "RMSE, grid of 100 cuts: " %9.5f r(rmse)}{p_end}

    Errors of yhat_g for y (1000 observations), as R's:
      L1_err = 3672.51   L2_err = 1321460   rmse = 36.35189   PseudoRsq = 0.6595426
    RMSE, grid of 100 cuts: 36.35189


{pstd}
Over 20 such data sets the grid had the lower RMSE in all 20, but the RMSE is dominated by a few extreme observations: the median absolute error was
3% {it:higher} with the grid. For predictors without heavy tails it was neutral or slightly worse, so it is not the default.{p_end}

{title:Extensions of the model}

{pstd}
Version 2.3.0 of R's package extends the regression model in ways that keep its trees: a linear part and random intercepts, censored responses and
noise whose variance depends on the predictors (the subsections "A Linear Part and Random Intercepts", "Censored Responses" and "Heteroskedastic BART"
of R's vignette). The package has them too: options of {helpb bart_machine} give models with these additions, with R's numbers. Their
examples are in R's vignette; here several models are averaged, as in R's last subsection.{p_end}

{pstd}
{bf:Averaging several models.} The Gibbs sampler can spend a long time near one mode of the posterior, so models of the same data differ somewhat; averaging the predictions of
several models averages over such modes. R's {cmd:bartMachineArr} builds 9 more models with the settings of a model, whose seeds it derives from the
model's seed, and {cmd:predict_bartMachineArr} averages the predictions of the 10. {cmd:bart_machine_arr 10} builds R's 9 more, bit for bit (the names of the
10 are in {cmd:r(arr)}), and {cmd:predict, average()} averages the predictions as R does, here at the 1,000 test observations of the interaction constraints:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/friedman_interactions_train.csv", clear}{p_end}
{p 8 12 2}{cmd:. bart_machine y x1-x10, seed(1) num_chains(4) threads(`threads') name(arr) nolog}{p_end}
{p 8 12 2}{cmd:. bart_machine_arr 10, nolog}{p_end}
{p 8 12 2}{cmd:. local arr `r(arr)'}{p_end}
{p 8 12 2}{cmd:. import delimited using "`data'/friedman_interactions_test.csv", clear}{p_end}
{p 8 12 2}{cmd:. predict yhat_arr, average(`arr')}{p_end}
{p 8 12 2}{cmd:. bart_predict_for_test_data y yhat_arr}{p_end}
{p 8 12 2}{cmd:. display "RMSE of the average of the 10 models: " %9.6f r(rmse)}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      500
    Response: y
    Predictors: x1 x2 x3 x4 x5 x6 x7 x8 x9 x10
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.253   ESS bulk =     12   ESS tail =     50
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model arr is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    training data size: n = 500 and p = 10 
    built in 0.1 secs on 4 cores, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 5.488 
    avg sigsq estimate after burn-in: 1.09211 
    split R-hat for f(x), largest of 50 training rows: 1.723 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: 0.002 of the variance of y (4 chains) 
    
    in-sample statistics:
     L1 = 326.83 
     L2 = 322.38 
     rmse = 0.8 
     Pseudo-Rsq = 0.9731
    p-val for shapiro-wilk test of normality of residuals: 0.73737 
    p-val for zero-mean noise: 0.9665 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()
    (an array of 10 models, as R's bartMachineArr: arr arr_2 arr_3 arr_4 arr_5 arr_6 arr_7 arr_8 arr_9 arr_10; predict newvar, average(`r(arr)') averages them)
    Errors of yhat_arr for y (1000 observations), as R's:
      L1_err = 940.7044   L2_err = 1410.857   rmse = 1.187795   PseudoRsq = 0.942947
    RMSE of the average of the 10 models: 1.187795


{pstd}
The RMSE is lower than the 1.218 of the single model, at ten times the cost.{p_end}

{title:Saving and reproducing}

{pstd}
This section saves a model and reads it back, also in another language, and gets the same results again.{p_end}

{pstd}
{bf:Model persistence across sessions and languages.} A model is written to a file ({helpb bart_machine_save}) in the engine's own format, which the packages for every language read
alike: R reads it with {cmd:bart_machine_load()}, and a model built here predicts the same in R, Python or Julia.
{helpb bart_machine_save##bart_machine_load:bart_machine_load} loads a model and makes it the current one. The training data are not in the file; {cmd:bart_machine_save}
writes the classes and the roles of the variables in a JSON file beside it. R's example fits {cmd:bartMachine(X, y, seed = 1)} to the Friedman data above
and saves it; the file written here is R's, byte for byte, so it has R's size, and the model loaded from it predicts R's numbers:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/friedman_interactions_train.csv", clear}{p_end}
{p 8 12 2}{cmd:. bart_machine y x1-x10, seed(1) num_chains(4) threads(`threads') name(demo) nolog}{p_end}
{p 8 12 2}{cmd:. predict yhat_fit in 1/4}{p_end}
{p 8 12 2}{cmd:. local model "bart_demo.bart"}{p_end}
{p 8 12 2}{cmd:. bart_machine_save using "`model'", replace}{p_end}
{p 8 12 2}{cmd:. bartmachine_drop demo}{p_end}
{p 8 12 2}{cmd:. bart_machine_load using "`model'", name(demo)}{p_end}
{p 8 12 2}{cmd:. predict yhat_demo in 1/4}{p_end}
{p 8 12 2}{cmd:. list yhat_demo in 1/4}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      500
    Response: y
    Predictors: x1 x2 x3 x4 x5 x6 x7 x8 x9 x10
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.253   ESS bulk =     12   ESS tail =     50
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model demo is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    training data size: n = 500 and p = 10 
    built in 0.1 secs on 4 cores, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 5.488 
    avg sigsq estimate after burn-in: 1.09211 
    split R-hat for f(x), largest of 50 training rows: 1.723 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: 0.002 of the variance of y (4 chains) 
    
    in-sample statistics:
     L1 = 326.83 
     L2 = 322.38 
     rmse = 0.8 
     Pseudo-Rsq = 0.9731
    p-val for shapiro-wilk test of normality of residuals: 0.73737 
    p-val for zero-mean noise: 0.9665 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()
    model saved in bart_demo.bart, with the classes and the roles of the variables in bart_demo.bart.json
    dropped: demo
    
    Bayesian additive regression trees: regression            Number of obs =      500
    Response: y
    Predictors: x1 x2 x3 x4 x5 x6 x7 x8 x9 x10
    Trees = 50   draws = 1000   chains = 4   burn-in = 0
    Convergence (sigma^2):  R-hat =  1.253   ESS bulk =     12   ESS tail =     50
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model demo is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    training data size: n = unknown (loaded from a model file) and p = 10 
    built on 4 chains, 50 trees, 1000 post. samples 
    avg sigsq estimate after burn-in: 1.09211 
    split R-hat for f(x): NA (a loaded model has no training data) 
    sampling error of the mean prediction: NA (a loaded model has no training data) 
    
    no in-sample information available (a model file does not keep it)
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()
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
The commands that fit models again ({cmd:k_fold_cv}, {cmd:cov_importance_test}, ...) take the data in memory, so they work with a model that was loaded, given
the data. A loaded model predicts and gives intervals, and has its draws of σ² and its trees; what it does not have is the record of its sampler (the
burn-in and the acceptance of the proposals).{p_end}

{pstd}
{bf:Reproducibility.} {cmd:seed()} makes a model reproducible. Each chain has its own stream of the xoshiro256++ random number generator (Blackman and Vigna 2021), started from
the seed, so that with {cmd:num_chains()} a seeded model is the same for any number of threads, and on every platform:{p_end}

{p 8 12 2}{cmd:. bart_machine y x1-x10, num_chains(4) seed(1) threads(4) name(four) nolog}{p_end}
{p 8 12 2}{cmd:. predict p_four}{p_end}
{p 8 12 2}{cmd:. bart_machine y x1-x10, num_chains(4) seed(1) threads(1) name(one) nolog}{p_end}
{p 8 12 2}{cmd:. predict p_one}{p_end}
{p 8 12 2}{cmd:. count if p_four != p_one}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      500
    Response: y
    Predictors: x1 x2 x3 x4 x5 x6 x7 x8 x9 x10
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.253   ESS bulk =     12   ESS tail =     50
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model four is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    training data size: n = 500 and p = 10 
    built in 0.1 secs on 4 cores, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 5.488 
    avg sigsq estimate after burn-in: 1.09211 
    split R-hat for f(x), largest of 50 training rows: 1.723 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: 0.002 of the variance of y (4 chains) 
    
    in-sample statistics:
     L1 = 326.83 
     L2 = 322.38 
     rmse = 0.8 
     Pseudo-Rsq = 0.9731
    p-val for shapiro-wilk test of normality of residuals: 0.73737 
    p-val for zero-mean noise: 0.9665 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()
    
    Bayesian additive regression trees: regression            Number of obs =      500
    Response: y
    Predictors: x1 x2 x3 x4 x5 x6 x7 x8 x9 x10
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.253   ESS bulk =     12   ESS tail =     50
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model one is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    training data size: n = 500 and p = 10 
    built in 0.1 secs on 1 core, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 5.488 
    avg sigsq estimate after burn-in: 1.09211 
    split R-hat for f(x), largest of 50 training rows: 1.723 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: 0.002 of the variance of y (4 chains) 
    
    in-sample statistics:
     L1 = 326.83 
     L2 = 322.38 
     rmse = 0.8 
     Pseudo-Rsq = 0.9731
    p-val for shapiro-wilk test of normality of residuals: 0.73737 
    p-val for zero-mean noise: 0.9665 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()
      0


{pstd}
The seed also decides every random step of the commands that use it: the folds of {cmd:k_fold_cv}, the permutations of {cmd:cov_importance_test} and
{cmd:var_selection_by_permute}, and the models of {cmd:investigate_var_importance} and {cmd:interaction_investigator}. Calling one of them twice gives the same
result; to see how much a result varies, use another seed. Without a seed, models differ from run to run.{p_end}


{marker classification}{...}
{title:Features for classification}

{pstd}
The data are 332 Pima women, of whom 109 were diagnosed with diabetes, the response; there are seven continuous predictors, body metrics such as blood
pressure and glucose concentration, and no missing values. They are {cmd:Pima.te} of the R package MASS, which is under the GPL, so they are not in the
repository: they are downloaded from the Rdatasets collection the first time, and checked to be the data of R's vignette (by their SHA-256).{p_end}

{pstd}
A model for classification has the same settings except q and ν, as there is no σ². With {cmd:classification}, a response of two values makes a
classification model; it predicts the probability of the target class, which is "No" here, as in R, where it is the first level of the factor:
{cmd:encode} gives "No" the code 1, which {cmd:positive(1)} names. For classification, R's {cmd:bartMachineCV} chooses the hyperparameters by the out-of-fold
Brier score (the mean squared difference between the predicted probability and the 0/1 outcome; {cmd:loss_function(brier)}), over m ∈ {c -(}50, 200{c )-}. Since
bartMachine 2.3.0 a model for classification draws k ({cmd:sample_k}); its draws are more autocorrelated, so such a model keeps 1,500 posterior samples by
default instead of 1,000, about as many effective draws as 1,000 with a fixed k. As k is sampled, R tries only k = 2, the start of every chain; the
models of the folds have four chains here:{p_end}

{p 8 12 2}{cmd:. capture mkdir "`data'/downloaded"}{p_end}
{p 8 12 2}{cmd:. capture confirm file "`data'/downloaded/Pima.te.csv"}{p_end}
{p 8 12 2}{cmd:. if _rc copy "https://vincentarelbundock.github.io/Rdatasets/csv/MASS/Pima.te.csv" "`data'/downloaded/Pima.te.csv"}{p_end}
{p 8 12 2}{cmd:. checksum "`data'/downloaded/Pima.te.csv"}{p_end}
{p 8 12 2}{cmd:. assert r(filelen) == 10808 & r(checksum) == 100676406}{p_end}
{p 8 12 2}{cmd:. import delimited using "`data'/downloaded/Pima.te.csv", clear}{p_end}
{p 8 12 2}{cmd:. drop rownames}{p_end}
{p 8 12 2}{cmd:. encode type, generate(diabetes)}{p_end}
{p 8 12 2}{cmd:. bart_machine diabetes npreg glu bp skin bmi ped age, classification positive(1) seed(1) num_chains(4) threads(`threads') nolog}{p_end}
{p 8 12 2}{cmd:. k_fold_cv, k_cvs(2) num_trees_cvs(50 200) loss_function(brier) nolog}{p_end}
{p 8 12 2}{cmd:. local best `r(best_options)'}{p_end}
{p 8 12 2}{cmd:. display "the winner: `best'"}{p_end}
{p 8 12 2}{cmd:. bart_machine diabetes npreg glu bp skin bmi ped age, classification positive(1) `best' seed(1) threads(4) name(pima) nolog}{p_end}
{p 8 12 2}{cmd:. estimates store pima}{p_end}

    Bayesian additive regression trees: classification        Number of obs =      332
    Probability modelled: diabetes = 1
    Predictors: npreg glu bp skin bmi ped age
    Trees = 50   draws = 1500   chains = 4   burn-in = 250
    Convergence (number of leaves):  R-hat =  1.065   ESS bulk =     59   ESS tail =    142
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model bartmachine is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for classification
    
    k sampled: posterior mean 2.06, 95% interval 1.35 to 3.01
    training data size: n = 332 and p = 7 
    built in 0.1 secs on 4 cores, 4 chains, 50 trees, 250 burn-in and 1500 post. samples 
    
    split R-hat for f(x), largest of 50 training rows: 1.087 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error
    sampling error of the mean prediction: 0.00044 of the variance of y (4 chains)
    
    confusion matrix:
    
               predicted No predicted Yes model errors
    actual No       213.000        10.000        0.045
    actual Yes       39.000        70.000        0.358
    use errors        0.155         0.125        0.148
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()
    Cross-validation: 2 points of the grid, loss: brier
        1  k(2) num_trees(50)                       0.1579962
        2  k(2) num_trees(200)                      0.1577152  <- smallest
    the winner: k(2) num_trees(200)
    
    Bayesian additive regression trees: classification        Number of obs =      332
    Probability modelled: diabetes = 1
    Predictors: npreg glu bp skin bmi ped age
    Trees = 200   draws = 1500   chains = 4   burn-in = 250
    Convergence (number of leaves):  R-hat =  1.015   ESS bulk =    127   ESS tail =    347
    Model pima is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for classification
    
    k sampled: posterior mean 2.17, 95% interval 1.47 to 3.02
    training data size: n = 332 and p = 7 
    built in 0.3 secs on 4 cores, 200 trees, 250 burn-in and 1500 post. samples 
    
    split R-hat for f(x), largest of 50 training rows: 1.026 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error
    sampling error of the mean prediction: 0.00018 of the variance of y (4 chains)
    
    confusion matrix:
    
               predicted No predicted Yes model errors
    actual No       209.000        14.000        0.063
    actual Yes       38.000        71.000        0.349
    use errors        0.154         0.165        0.157
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()


{pstd}
With k drawn in every model, the grid compares only the numbers of trees: 200 trees win on these data, by a little.{p_end}

{pstd}
R's summary of a classification model gives the largest split R̂ of f(x) at 50 training rows and the confusion matrix of the training data, with the
error rates of the rows and of the columns. {cmd:bart_predict_for_test_data} makes the same counts of other predictions (the out-of-fold ones below):{p_end}

{p 8 12 2}{cmd:. estimates restore pima}{p_end}
{p 8 12 2}{cmd:. bart_machine}{p_end}

    Bayesian additive regression trees: classification        Number of obs =      332
    Probability modelled: diabetes = 1
    Predictors: npreg glu bp skin bmi ped age
    Trees = 200   draws = 1500   chains = 4   burn-in = 250
    Convergence (number of leaves):  R-hat =  1.015   ESS bulk =    127   ESS tail =    347
    Model pima is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for classification
    
    k sampled: posterior mean 2.17, 95% interval 1.47 to 3.02
    training data size: n = 332 and p = 7 
    built in 0.3 secs on 4 cores, 200 trees, 250 burn-in and 1500 post. samples 
    
    split R-hat for f(x), largest of 50 training rows: 1.026 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error
    sampling error of the mean prediction: 0.00018 of the variance of y (4 chains)
    
    confusion matrix:
    
               predicted No predicted Yes model errors
    actual No       209.000        14.000        0.063
    actual Yes       38.000        71.000        0.349
    use errors        0.154         0.165        0.157
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()


{pstd}
The model predicts "No" when the probability of "No" is above 0.5. With many "Yes" predicted as "No", we can raise that threshold to 0.7, which
predicts more "Yes". As R's vignette, we do so with a model of the default settings ({cmd:bartMachine(X, y, prob_rule_class = 0.7, seed = 1)}); the
threshold does not change the model, only its labels ({cmd:prob_rule_class(0.7)}):{p_end}

{p 8 12 2}{cmd:. bart_machine diabetes npreg glu bp skin bmi ped age, classification positive(1) seed(1) threads(4) name(pima07) nolog}{p_end}
{p 8 12 2}{cmd:. estimates store pima07}{p_end}
{p 8 12 2}{cmd:. bart_machine, prob_rule_class(0.7)}{p_end}

    Bayesian additive regression trees: classification        Number of obs =      332
    Probability modelled: diabetes = 1
    Predictors: npreg glu bp skin bmi ped age
    Trees = 50   draws = 1500   chains = 4   burn-in = 250
    Convergence (number of leaves):  R-hat =  1.065   ESS bulk =     59   ESS tail =    142
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model pima07 is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for classification
    
    k sampled: posterior mean 2.06, 95% interval 1.35 to 3.01
    training data size: n = 332 and p = 7 
    built in 0.1 secs on 4 cores, 50 trees, 250 burn-in and 1500 post. samples 
    
    split R-hat for f(x), largest of 50 training rows: 1.087 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error
    sampling error of the mean prediction: 0.00044 of the variance of y (4 chains)
    
    confusion matrix:
    
               predicted No predicted Yes model errors
    actual No       213.000        10.000        0.045
    actual Yes       39.000        70.000        0.358
    use errors        0.155         0.125        0.148
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()
    
    Bayesian additive regression trees: classification        Number of obs =      332
    Probability modelled: diabetes = 1
    Predictors: npreg glu bp skin bmi ped age
    Trees = 50   draws = 1500   chains = 4   burn-in = 250
    Convergence (number of leaves):  R-hat =  1.065   ESS bulk =     59   ESS tail =    142
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model pima07 is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for classification
    
    k sampled: posterior mean 2.06, 95% interval 1.35 to 3.01
    training data size: n = 332 and p = 7 
    built in 0.1 secs on 4 cores, 50 trees, 250 burn-in and 1500 post. samples 
    
    split R-hat for f(x), largest of 50 training rows: 1.087 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error
    sampling error of the mean prediction: 0.00044 of the variance of y (4 chains)
    
    confusion matrix:
    
               predicted No predicted Yes model errors
    actual No       176.000        47.000        0.211
    actual Yes       12.000        97.000        0.110
    use errors        0.064         0.326        0.178
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()


{pstd}
This lowers the error for "Yes" to 11%, at the expense of more errors for "No". The threshold can itself be cross-validated, on a loss that suits the
problem. Out-of-sample statistics, from 10-fold cross-validation:{p_end}

{p 8 12 2}{cmd:. estimates restore pima07}{p_end}
{p 8 12 2}{cmd:. k_fold_cv, k_folds(10) loss_function(brier) num_chains(4) generate(oofp) nolog}{p_end}
{p 8 12 2}{cmd:. bart_predict_for_test_data diabetes oofp1, classification positive(1)}{p_end}
{p 8 12 2}{cmd:. matrix list r(counts)}{p_end}

    Cross-validation: 1 point of the grid, loss: brier
        1  (the options of the model)               0.148596
    Errors of the probabilities oofp1 of diabetes == 1 (332 observations), as R's:
      actual by predicted (that class first): 197 26 / 49 60
      misclassification_error = 0.2259036   brier_score = 0.148596   log_loss = 0.4595751
                 positive       other
    positive     197.0000     26.0000
       other      49.0000     60.0000

{p 8 12 2}{cmd:. display "brier_score = " %9.7f r(brier_score)}{p_end}
{p 8 12 2}{cmd:. display "log_loss = " %9.7f r(log_loss)}{p_end}

    brier_score = 0.1485960
    log_loss = 0.4595751


{pstd}
Probabilities of "No" and class labels:{p_end}

{p 8 12 2}{cmd:. estimates restore pima}{p_end}
{p 8 12 2}{cmd:. predict pr in 1/2}{p_end}
{p 8 12 2}{cmd:. predict c in 1/2, class}{p_end}
{p 8 12 2}{cmd:. label values c diabetes}{p_end}
{p 8 12 2}{cmd:. list pr c in 1/2}{p_end}

                     pr             c
       1.     0.3634896           Yes
       2.     0.9020857            No


{pstd}
In the permutation tests of {it:Does a variable matter?}, the share of misclassified rows takes the place of the pseudo-R², and the p value is the share
of samples, again counting the model itself, with a {it:lower or equal} error. For {cmd:age}:{p_end}

{p 8 12 2}{cmd:. cov_importance_test age, nolog}{p_end}
{p 8 12 2}{cmd:. bartmachine_graph cov_importance_test}{p_end}

    Permutation test of age
      share misclassified of the model: 0.1566
      permutations: 100    p-value: 0.0792


{pstd}
Its effect, controlling for the other predictors, is not significant at the 5% level (p = 8/101 ≈ 0.079): 7 of the 100 null samples, built without the
information in {cmd:age}, classify at least as well as the model. Partial dependence is on the probit scale of the probability of "No", which falls with
glucose roughly linearly:{p_end}

{p 8 12 2}{cmd:. pd_plot glu}{p_end}

    Partial dependence on glu: posterior mean and 95% credible interval
                    value        mean       lower       upper
          v1      81.0000      1.3529      0.8501      1.9368
          v2      85.2000      1.2722      0.8581      1.7276
          v3      93.0000      1.2240      0.8313      1.6538
          v4     100.0000      1.1563      0.7758      1.5877
          v5     105.4000      0.9060      0.5343      1.2884
          v6     112.0000      0.7665      0.3830      1.1602
          v7     121.6000      0.7333      0.3635      1.1600
          v8     129.0000      0.5423      0.1415      0.9858
          v9     146.0000      0.2690     -0.1585      0.7365
         v10     169.9000     -0.5974     -1.2047     -0.0071
         v11     180.0000     -0.7580     -1.3948     -0.2114


{pstd}
Credible intervals are on the probability scale; prediction intervals do not exist for classification, as the probit model has no noise:{p_end}

{p 8 12 2}{cmd:. predict lo hi in 1/2, credible}{p_end}
{p 8 12 2}{cmd:. list lo hi in 1/2}{p_end}

                     lo            hi
       1.     0.1062716     0.6966924
       2.     0.6980883      0.989874


{pstd}
Whether the probabilities mean what they say is checked by {helpb check_calibration} (see {it:Calibration} above). For classification
it compares the predicted probability of the target level with its observed share:{p_end}

{p 8 12 2}{cmd:. check_calibration, seed(1) threads(`threads') name(calibration_pima) nolog}{p_end}

      level     test statistic df   p_value   n
    1    No location 0.1536027 NA 0.8779230 332
    2    No   spread 0.8364503 NA 0.4029016 332


{pstd}
{cmd:location} compares the number of subjects with "No" with the sum of their probabilities, and {cmd:spread} is the test of Spiegelhalter (1986), which is
positive if the probabilities are too close to 0 and 1. Neither rejects, and in the figure the observed shares follow the dashed line. For multiclass
and ordinal models there is a panel, and a pair of tests, for each level.{p_end}

{pstd}
The figure has the observed share of "No" in ten groups of subjects with similar out-of-fold probabilities, with 95% intervals. A calibrated model
follows the dashed line.{p_end}

{pstd}
{bf:More than two classes.} R's vignette then shows a model of three classes, the {cmd:iris} data of R, which are not among the data of this vignette; the package has multiclass
classification ({cmd:classification} with a response of three or more values, and {cmd:multiclass_method()} as R's {cmd:multiclass_method}), but this example is
left out.{p_end}

{pstd}
{bf:Ordinal responses.} R's vignette then models an ordered response of three or more levels, by a cumulative probit model (or a complementary log-log one) whose cutpoints
are drawn with the trees. The package fits it by an option of {helpb bart_machine}; for the example see R's vignette.{p_end}

{marker wrappers}{...}
{title:Models built on the fits}

{pstd}
bartMachine 2.3.0 builds several models from the same forests: causal effects of a binary treatment, survival times, competing risks, recurrent events
and responses with many zeros. Each derives data from the user's, fits one or more ordinary BART models to them and summarizes their posterior draws,
all in the C++ engine. In Stata they are {helpb bart_machine_causal}, {helpb bart_machine_survival},
{helpb bart_machine_survival##bart_machine_competing_risks:bart_machine_competing_risks} and {helpb bart_machine_hurdle}, with {cmd:predict} after them;
they take the options of {helpb bart_machine} ({cmd:num_trees()}, {cmd:num_samples()}, {cmd:seed()}, ...) for every forest, and {cmd:num_chains(4)}
stands for R's 4 cores. R draws the data of its examples with its random numbers; the repository has them as CSV files.{p_end}

{pstd}
{bf:Causal effects.} The effects are estimated as Hill (2011) proposed: the response surface f(x, z) is a BART model with the treatment as one more covariate, every unit
is predicted under treatment and under control, and the differences f(xᵢ, 1) - f(xᵢ, 0) of the posterior draws are draws of the individual effects.
Their averages over all units, the treated and the controls are draws of the average effect (ATE), the average effect on the treated (ATT) and on the
controls (ATC), in {cmd:e(estimates)}; they are averages over the units in the data, the conditional average effects of R's bartCause. The estimated
propensity score as a covariate protects against the confounding that the regularization of the trees can cause (Hahn, Murray and Carvalho 2020). A
binary response is fit by classification ({cmd:binary}), and the effects are then differences of probabilities.{p_end}

{pstd}
A binary treatment z whose effect grows with x₂, and a confounder x₁ that drives both the treatment and the response (500 rows drawn by R with
{cmd:set.seed(1)}, in {cmd:data/causal.csv}). The model builds a forest for the outcome, with the treatment and an estimated propensity score as covariates,
and one for the propensity score; the effects are differences of the outcome's posterior draws with the treatment set to 1 and to 0. Rows whose
propensity score is far from those of the other group are flagged (the rule "sd"):{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/causal.csv", clear}{p_end}
{p 8 12 2}{cmd:. bart_machine_causal y z x1 x2, seed(1) num_chains(4) threads(`threads') name(causal) nolog}{p_end}
{p 8 12 2}{cmd:. display "n = " e(N) " (" e(num_treated) " treated); overlap rule sd flags " e(num_flagged) " units"}{p_end}

    BART: causal                     Number of obs =      500
    Forests: outcome propensity   trees = 50   draws = 1000
                 estimate          sd       lower       upper           n
         ATE       1.2776      0.0990      1.0906      1.4795    500.0000
         ATT       1.2994      0.1066      1.0804      1.5169    263.0000
         ATC       1.2533      0.1070      1.0484      1.4643    237.0000
    n = 500 (263 treated); overlap rule sd flags 14 units


{pstd}
The effect of the treatment is 1 + x₂, whose mean is 1.5. R's {cmd:generics::tidy()} gives the estimates as a data frame with more digits; here the same
table:{p_end}

{p 8 12 2}{cmd:. matrix list e(estimates), format(%10.7f)}{p_end}

                 estimate          sd       lower       upper           n
         ATE    1.2775709   0.0989792   1.0906260   1.4795182 500.0000000
         ATT    1.2994313   0.1065732   1.0803694   1.5169098 263.0000000
         ATC    1.2533123   0.1070154   1.0483885   1.4642897 237.0000000


{pstd}
{cmd:predict} with {cmd:cate} gives the individual effects.{p_end}

{pstd}
Where treated and control units do not overlap, a unit's counterfactual prediction is an extrapolation and its posterior is much wider than that of
its factual prediction. Units are flagged by the rules of Hill and Su (2013), as in bartCause ({cmd:overlap_rule(sd)} or {cmd:overlap_rule(chisq)}), and are
left out of the averages with {cmd:exclude_flagged}.{p_end}

{pstd}
The sparse prior (see {it:Informed prior information on covariates}), the default of the other models, is off here ({cmd:nosparse}), in the model of the
response and in that of the treatment. It learns which predictors to split on, the treatment is one of them, and when its effect is small the prior
can give it too little weight. The table shows the trade-off: without the sparse prior a small effect is hardly shrunk, its intervals cover at their
stated rate and it is found more often; with it the estimates are more accurate when there is no effect, and slightly so when the effect is large, so
set {cmd:sparse} if you expect one of the two. When treatment was more likely for units with a higher expected response, the default overestimated absent
and small effects somewhat, mostly with 20 covariates. Binary responses were not studied.{p_end}

    Average effect  Sparse prior            Bias   RMSE  Coverage   Found
    ---------------------------------------------------------------------
    0               off (default)  0.025 (0.005)  0.176     96.4%    3.6%
                    on             0.016 (0.003)  0.112     99.2%    0.8%
    0.5             off (default) -0.010 (0.005)  0.185     95.1%   72.7%
                    on            -0.060 (0.006)  0.211     92.4%   51.6%
    1.5             off (default) -0.019 (0.006)  0.190     95.3%  100.0%
                    on            -0.014 (0.005)  0.177     95.9%   99.8%

{pstd}
Bias (its standard error in parentheses) and RMSE are those of the average effect, the coverage is that of its 95% interval, and an effect is found if
that interval excludes 0 (for no effect, that is an error). Each row is an average over 12 settings of 100 simulated data sets, run in R on the same
engine: a randomized, a confounded and a targeted treatment, 200 or 500 records, 5 or 20 covariates ({cmd:calibration/causal/small_effects/} in the
repository).{p_end}

{pstd}
{bf:Checking the assumptions.} An effect estimated from data that were not randomized rests on three things: units of both kinds that can be compared,
covariates that the adjustment balances, and no unmeasured confounder. {cmd:check_causal_assumptions} looks at the first two, and says for the third,
which no data can show, how strong such a confounder would have to be. Of its results, the balance of the covariates, the sensitivity of the average
effect (ATE), and the observed covariates as benchmarks:{p_end}

{p 8 12 2}{cmd:. quietly check_causal_assumptions, seed(1) threads(`threads') name(causal) nolog}{p_end}
{p 8 12 2}{cmd:. matrix BALANCE = r(balance)}{p_end}
{p 8 12 2}{cmd:. matrix BALANCE = BALANCE[1..., 3..4]}{p_end}
{p 8 12 2}{cmd:. matrix list BALANCE, format(%12.9f)}{p_end}

               difference  weighted_difference
          x1  0.635299786          0.067878309
          x2  0.007213029         -0.002564045

{p 8 12 2}{cmd:. matrix S = r(sensitivity)}{p_end}
{p 8 12 2}{cmd:. display "estimate = " %8.6f S[1,1] "   lower = " %8.6f S[1,2]}{p_end}
{p 8 12 2}{cmd:. display "strength_estimate = " %9.7f S[1,6] "   strength_interval = " %8.6f S[1,7]}{p_end}

    estimate = 1.277571   lower = 1.090626
    strength_estimate = 0.8171452   strength_interval = 0.754996

{p 8 12 2}{cmd:. matrix list r(benchmarks), format(%11.8f)}{p_end}

               difference      effect        bias
          x1   0.60590574  0.52674716  0.61065203
          x2  -0.03204808  0.44251918 -0.02713443


{pstd}
The propensity scores are estimated out of fold here, since scores that a model gives to the units it was fitted to make the balance look better than
it is. Before weighting, the means of x₁ differ by 0.64 standard deviations between the arms; weighting by the inverse propensity scores leaves 0.07,
below the 0.1 that is commonly taken as balanced (Austin 2009). (The estimates of the model do not use these weights: the balance shows how much its
response model has to adjust for, and whether the propensity scores capture it.) The sensitivity analysis uses the bias formula of VanderWeele and
Arah (2011). To bring the interval of the average effect to 0, a confounder would have to differ between the arms by 0.75 standard deviations {it:and}
change the response by 0.75 standard deviations for each of its own. The observed x₁ has 0.61 and 0.53, so a confounder stronger than the strongest
observed covariate would be needed. The formula assumes that the confounder acts alike on all units, treated or not.{p_end}

{pstd}
In the figure, a confounder on the solid curve would explain the estimate away, and one on the dashed curve would bring its 95% interval to 0. The
points are the observed covariates.{p_end}

{pstd}
{bf:Bayesian causal forests.} R's vignette goes on with the Bayesian causal forest of Hahn, Murray and Carvalho (2020), which models the response with one forest for the prognostic
part and another for the effect of the treatment, in one Gibbs sampler (R's {cmd:bart_machine_bcf}, and {cmd:bart_machine_causal(method = "bcf")}). The
package fits it by {helpb bart_machine_bcf}, with R's draws; for the example see R's vignette.{p_end}

{pstd}
{bf:Survival times.} Survival times are fit in discrete time (Sparapani et al. 2016). The distinct times, or a given number of quantiles of them, form a grid t₁ < … < t_K.
Every subject becomes a record for each grid time up to its own, with the response 1 at its time if it had the event then and 0 otherwise, and the
grid time as one more covariate. Probit BART of these records models the discrete hazard h(tⱼ | x) = Φ(f(tⱼ, x)) without assuming proportional
hazards, and every posterior draw of f gives one of the survival function S(tⱼ | x) = ∏_(l ≤ j) (1 - h(tₗ | x)).{p_end}

{pstd}
The survival times of 227 patients with advanced lung cancer, {cmd:lung} of the R package survival, which is under the LGPL, so it is downloaded like
{cmd:Pima.te}; as in R, the rows with a missing value in the five columns used are left out, and the event is {cmd:status == 2}. The model is a discrete-time
probit model on a grid of 20 times ({cmd:num_time_points(20)}), with the time as a covariate. {cmd:predict} gives the survival probability at a time of the
grid ({cmd:survival(#)}), the median survival time and the restricted mean survival time (RMST) up to a horizon ({cmd:rmst_horizon()}) with its credible
interval. The hazard ratio of two sets of rows is {helpb bart_machine_survival##bart_machine_hazard_ratio:bart_machine_hazard_ratio}, and the standard deviation of the
RMST and the interval of the median are given by {helpb bartmachine_curves}.{p_end}

{p 8 12 2}{cmd:. capture mkdir "`data'/downloaded"}{p_end}
{p 8 12 2}{cmd:. capture confirm file "`data'/downloaded/lung.csv"}{p_end}
{p 8 12 2}{cmd:. if _rc copy "https://vincentarelbundock.github.io/Rdatasets/csv/survival/cancer.csv" "`data'/downloaded/lung.csv"}{p_end}
{p 8 12 2}{cmd:. checksum "`data'/downloaded/lung.csv"}{p_end}
{p 8 12 2}{cmd:. assert r(filelen) == 7252 & r(checksum) == 741066387}{p_end}
{p 8 12 2}{cmd:. import delimited using "`data'/downloaded/lung.csv", clear}{p_end}
{p 8 12 2}{cmd:. drop rownames inst phkarno patkarno mealcal wtloss}{p_end}
{p 8 12 2}{cmd:. egen nmiss = rowmiss(_all)}{p_end}
{p 8 12 2}{cmd:. drop if nmiss > 0}{p_end}
{p 8 12 2}{cmd:. drop nmiss}{p_end}
{p 8 12 2}{cmd:. generate died = status == 2}{p_end}
{p 8 12 2}{cmd:. bart_machine_survival time died age sex phecog, num_time_points(20) seed(1) threads(4) name(surv) nolog}{p_end}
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
       1.     0.9370483     0.8798152     0.8242647     0.7711523     0.7220115     0.6769819
       2.     0.9690623     0.9375001     0.9071408     0.8772746     0.8488223     0.8215543


{pstd}
The first row is a man, the second a woman, both 62 years old with ECOG score 1. The median survival time, a time of the grid:{p_end}

{p 8 12 2}{cmd:. predict median, median}{p_end}
{p 8 12 2}{cmd:. list median}{p_end}

                 median
       1.           284
       2.           457


{pstd}
The restricted mean survival time up to 365 days, the expected days alive in the first year, with its credible interval:{p_end}

{p 8 12 2}{cmd:. predict rmst, rmst rmst_horizon(365)}{p_end}
{p 8 12 2}{cmd:. predict rmst_lo rmst_hi, credible rmst_horizon(365)}{p_end}
{p 8 12 2}{cmd:. list rmst rmst_lo rmst_hi}{p_end}

                   rmst       rmst_lo       rmst_hi
       1.      256.0467      224.5189       286.168
       2.      300.6907      267.8938      327.9083


{pstd}
{bf:Checking the predictions.} {cmd:check_survival_predictions} predicts every patient out of fold and compares with what happened:{p_end}

{p 8 12 2}{cmd:. restore, preserve}{p_end}
{p 8 12 2}{cmd:. check_survival_predictions, seed(1) threads(`threads') noplot nolog}{p_end}

    Survival predictions of 227 subjects (164 events), out of fold (5 folds)
    
    summary:
                 measure estimate lower upper
             concordance   0.6180 0.567 0.669
        integrated_brier   0.1751    NA    NA
     integrated_brier_km   0.1841    NA    NA
            scaled_brier   0.0491    NA    NA
    
    risk groups:
                group   n observed expected statistic p_value
     1 (highest risk)  75       59     73.1   -1.7784  0.0753
                    2  76       62     48.4    2.0491  0.0405
      3 (lowest risk)  76       43     42.9    0.0239  0.9809
                  all 227      164    164.4   -0.0331  0.9736


{pstd}
The concordance index (Harrell, Lee and Mark 1996) is the share of the pairs of patients whose order the model predicts, where 0.5 is chance. The
Brier score, averaged over time and weighted for censoring (Graf et al. 1999), is 5% lower than that of the Kaplan-Meier curve as everyone's
prediction. So three covariates say something about survival in these data, but not much. The number of deaths is right on the whole, but the model
separates the risk groups somewhat too much: fewer deaths than expected at the highest risk and more in the middle. A plot shows the predicted curves
of the groups with their Kaplan-Meier curves. The function also takes regression models with right-censored times, but not competing risks or
recurrent events.{p_end}

{pstd}
{bf:Competing risks and recurrent events.} Two models for events beyond a single survival time: events of several types, the first of which ends the time at risk, and events that can happen
again.{p_end}

{pstd}
{bf:Competing risks.} The model of competing risks is that of Sparapani et al. (2020). Its likelihood is a product over the forests of the causes, so their posteriors are
independent and their draws can be paired.{p_end}

{pstd}
With causes 1, ..., C of the event (and 0 for censoring), a forest per cause c gives the probability of an event of cause c at each time for the
subjects at risk who had none of the events of causes 1, …, c - 1 there (as R's {cmd:bart_machine_competing_risks}); the cumulative incidence of each
cause follows ({cmd:predict, incidence(#)}). 400 subjects with two causes whose hazards grow with x₁ and x₂ (drawn by R with {cmd:set.seed(2)}), on R's grid
of 15 times:{p_end}

{p 8 12 2}{cmd:. restore}{p_end}
{p 8 12 2}{cmd:. import delimited using "`data'/competing_risks.csv", clear}{p_end}
{p 8 12 2}{cmd:. bart_machine_competing_risks time cause x1 x2, num_time_points(15) seed(1) num_chains(4) threads(`threads') name(risks) nolog}{p_end}
{p 8 12 2}{cmd:. matrix list e(times)}{p_end}

    BART: competing_risks                     Number of obs =      400
    Forests: event_1 event_2   trees = 50   draws = 1000
                       t1          t2          t3          t4          t5          t6          t7          t8          t9         t10         t11         t12         t13         t14         t15
        time       0.1275      0.2203      0.3499      0.4944      0.6255      0.7917      0.9849      1.2438      1.4181      1.6174      1.9339      2.3151      3.1345      4.1114     12.7674


{pstd}
{bf:Recurrent events.} Recurrent events are modeled as by Sparapani et al. (2020). Each subject has a list of event times and an end of follow-up; its records run to the end
of follow-up and carry, besides the covariates and the grid time, the number of its earlier events and the time since the last one, so the intensity
can depend on the history. The command is {helpb bart_machine_survival##bart_machine_recurrent:bart_machine_recurrent}, whose data are a history of event times per
subject.{p_end}

{pstd}
{bf:Responses with many zeros.} A response that is zero for many rows and positive otherwise, such as an amount spent or an area burnt, fits a single BART model badly: its noise is
neither normal nor of constant variance. A hurdle model fits two forests, as in the two-part models of Linero et al. (2020): probit BART of whether
y > 0, with probability p(x), and BART regression of log y (the log scale is the default) on the rows with y > 0, with mean μ(x) and error variance σ².
Each pair of posterior draws gives a draw of the mean response p(x) exp(μ(x) + σ² / 2) and one from the posterior predictive distribution, which is
zero with probability 1 - p(x) and log-normal otherwise.{p_end}

{pstd}
500 rows whose response is 0 with a probability that falls with x₁ (drawn by R with {cmd:set.seed(4)}), predicted at x₁ = 0.1 and 0.9 with x₂ = 0.5:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/hurdle.csv", clear}{p_end}
{p 8 12 2}{cmd:. bart_machine_hurdle y x1 x2, seed(1) num_chains(4) threads(`threads') name(hurdle) nolog}{p_end}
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
       1.      1.378722     0.5888176      2.453099             0       9.01266     0.7445192      5.416621
       2.      3.308871      2.353925      4.550018             0      9.544121     0.1923725      4.101944


{pstd}
{cmd:yhat} ({cmd:predict} with {cmd:mean}) is the posterior mean of E(y | x) with its credible interval; the prediction interval of a new response starts at zero
for both rows. The probability of a zero ({cmd:probzero}) falls from 0.745 to 0.192 between the two rows; {cmd:positive} gives the mean of the positive part.{p_end}

{pstd}
{bf:Prior weights, constraints and missing values.} The models add columns after the covariates: {cmd:treatment} and {cmd:propensity_score}, or {cmd:time}. A prior vector with a weight per column of the covariates
gives the added columns weight 1. An added column that no group of {cmd:interaction_constraints()} names joins every group, so it interacts with every
covariate: by default the treatment effect can vary with the covariates and the hazard with time. A group may also name an added column, which then
belongs to the groups that name it only. Missing values in the covariates are handled by the trees as in plain models (Kapelner and Bleich 2015), in
the propensity model and the person-time records too.{p_end}

{pstd}
The options of the forests apply to every forest of a model: missing values in the covariates ({cmd:use_missing_data}, {cmd:missing_indicators}), prior
weights ({cmd:cov_prior_vec()}) and interaction constraints, which may name the columns that the model adds (here {cmd:propensity_score} and {cmd:treatment}). 500
rows with a constant effect of 1.5, of which a quarter miss x₂ (drawn by R with {cmd:set.seed(5)}); with the treatment in a group of its own, the effect
cannot depend on the covariates:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/wrapper_options.csv", clear}{p_end}
{p 8 12 2}{cmd:. bart_machine_causal y z x1 x2, use_missing_data interaction_constraints(x1 x2 propensity_score, treatment) seed(1) num_chains(4) threads(`threads') name(options) nolog}{p_end}

    BART: causal                     Number of obs =      500
    Forests: outcome propensity   trees = 50   draws = 1000
                 estimate          sd       lower       upper           n
         ATE       1.4545      0.1077      1.2471      1.6787    500.0000
         ATT       1.4545      0.1077      1.2471      1.6787    247.0000
         ATC       1.4545      0.1077      1.2471      1.6787    253.0000


{pstd}
The individual effects are all the same:{p_end}

{p 8 12 2}{cmd:. predict cate, cate}{p_end}
{p 8 12 2}{cmd:. summarize cate}{p_end}

        Variable |        Obs        Mean    Std. dev.       Min        Max
            cate |        500    1.454538 2.301295e-16   1.454538   1.454538


{title:Calibration and other packages}

{pstd}
R's vignette introduces here the other BART packages of R and summarizes a study that checks the accuracy and the calibration of the intervals of
bartMachine and of those packages. The study, which needs R and those packages, is in the repository's {cmd:calibration-report.md}.{p_end}

{title:Interoperability}

{pstd}
{bf:Other languages.} R's vignette moves the model of {it:Model persistence across sessions and languages} between languages, through a file of four rows that R writes; that
example is not repeated here. Its other subsections, on other R packages and on AI assistants, concern R alone.{p_end}

{title:Discussion}

{pstd}
The package brings the engine of the R package to Stata, with the same models, the same numbers and the same files. What R adds on top of the engine
is mostly a few Stata commands, as this page shows. Every function of R's package has a counterpart in the package, under R's name in the style of
Stata; {cmd:bindings/LANGUAGES.md} in the repository lists them, and the few things that only R has, such as drawing every tree to a file and the plots of
{cmd:check_assumption_independence}.{p_end}

{pstd}
{bf:Future work.} R's vignette ends with what is planned for bartMachine; the versions and their order are a plan and may change, and {cmd:ROADMAP.md} in the repository has
the details and the current state. New models will be optional: unless they are turned on, the engine keeps fitting the model described here. R's
package and those of the other languages already have quantile BART, errors from a Dirichlet-process mixture, and log-linear trees for counts and for
many classes. Soft splits are a research project. Predictions can already use a GPU, with a library that is built separately ({cmd:gpu/README.md} in the
repository); it is off by default, and models are always fitted on the CPU. Prebuilt libraries and tests on AMD and Apple GPUs are planned for version
2.5.0.{p_end}


{title:Also see}

{pstd}
{help bartmachine}; the theory:
{browse "https://github.com/kapelner/bartMachine/blob/master/stata/bartmachine_vignette_theory.md":bartmachine_vignette_theory.md}{p_end}
