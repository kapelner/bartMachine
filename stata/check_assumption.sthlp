{smcl}
{* *! version 2.3.0-beta  22dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 28 30 2}{...}
{p2col:{cmd:check_assumption} {hline 2}}tests of the assumptions about the noise of a regression{p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:check_assumption homoskedasticity} [{cmd:,} {opt tests(names)} {opt residuals(string)} {opt k_folds(#)} {opt num_permutations(#)} {opt hetero_plot(string)} {opt noplot} {opt name(name)} {it:options}]

{p 8 20 2}
{cmd:check_assumption independence}{cmd:,} {opth order(varname)} | {opth groups(varname)} | {opth coordinates(varlist)} [{opt tests(names)} {opt max_lag(#)}
{opt k_neighbors(#)} {opt num_permutations(#)} {opt bart_permutations(#)} {it:options}]

{p 8 20 2}
{cmd:check_assumption error_normality} [{cmd:,} {opt noplot} {opt name(name)} {it:options}]

{synoptset 30 tabbed}{...}
{synopthdr}
{synoptline}
{syntab:homoskedasticity}
{synopt:{opt tests(names)}}some of {cmd:breusch_pagan}, {cmd:white} and {cmd:bart}; default all{p_end}
{synopt:{opt residuals(string)}}{cmd:in_sample} (the default), or {cmd:out_of_fold}: test the residuals of models of other folds; they reject too often{p_end}
{synopt:{opt k_folds(#)}}with {opt residuals(out_of_fold)}: the number of folds; default 5{p_end}
{synopt:{opt num_permutations(#)}}of the test {cmd:bart}; default 50{p_end}
{synopt:{opt hetero_plot(string)}}the plot is against the fitted values, {cmd:yhats} (default), or the response, {cmd:ys}{p_end}
{syntab:independence}
{synopt:{opth order(varname)}}a number by which the observations are sorted, such as the time{p_end}
{synopt:{opth groups(varname)}}the group of each observation, such as the person or the site{p_end}
{synopt:{opth coordinates(varlist)}}the place of each observation, a variable per dimension{p_end}
{synopt:{opt tests(names)}}some of those below; default every one that the structures given allow{p_end}
{synopt:{opt max_lag(#)}}the largest lag of the Ljung-Box test; default the smaller of 10 and a fifth of the observations{p_end}
{synopt:{opt k_neighbors(#)}}the nearest neighbours of an observation, for Moran's I; default 8{p_end}
{synopt:{opt num_permutations(#)}}of the Durbin-Watson, the group and Moran's I tests; default 199{p_end}
{synopt:{opt bart_permutations(#)}}the permuted fits of each of the tests with BART; default 39{p_end}
{syntab:error_normality and homoskedasticity}
{synopt:{opt noplot}}no plot of the residuals{p_end}
{synopt:{opt name(name)}}name of the graph; default {cmd:bartmachine}{p_end}
{syntab:all}
{synopt:{opt num_trees(#)}}the trees of the models of the tests with BART; default 20{p_end}
{synopt:{opt seed(#)}}seed of the random numbers of the check{p_end}
{synopt:{opt generate(newvar)}}keep the residuals that were tested{p_end}
{synopt:{opt threads(#)}}number of threads; by default all processors{p_end}
{synopt:{opt nolog}}do not show the progress{p_end}
{synoptline}
{p 4 6 2}
Options are written in full and in lowercase; they cannot be abbreviated.{p_end}


{title:Description}

{pstd}
Tests what the model assumes about its noise, for the regression that {helpb bart_machine} fitted last, at its estimation sample, which must still be in memory in the same
order. A small p-value is evidence against the assumption.

{pstd}
{cmd:homoskedasticity} (R's {cmd:check_assumption_homoskedasticity()}) asks whether the noise has the same variance everywhere: {cmd:breusch_pagan} regresses the squared
residuals on the predictors, {cmd:white} on the fitted values and their squares, and {cmd:bart} compares a BART model of them with models of permutations. If it has not, the
option {opt heteroskedastic} of {helpb bart_machine} models the variance. It draws the residuals that were tested against their fitted values, as R does.

{pstd}
{cmd:independence} (R's {cmd:check_assumption_independence()}) asks whether the noise of different observations is independent, along the structures that you name: in an
{opt order()} the tests {cmd:ljung_box}, {cmd:durbin_watson} and {cmd:bart_order}; for {opt groups()} {cmd:groups}, whose statistic is the intraclass correlation, and
{cmd:bart_groups}; for {opt coordinates()} {cmd:morans_i} and {cmd:bart_coordinates}. If groups differ, refit with {opt random_intercepts()}.

{pstd}
{cmd:error_normality} gives the tests of R's {cmd:check_assumption_error_normality()}: Shapiro and Wilk's ({cmd:shapiro_wilk}) and the t-test of a mean of zero
({cmd:t_test_mean_zero}). It draws the normal QQ plot of the residuals. This test alone also takes the regressions with more than trees ({opt linear_covariates()}, {opt heteroskedastic}, ...).


{title:Examples}

{phang2}{cmd:. bart_machine price mpg weight i.foreign, seed(1) num_chains(4)}{p_end}
{phang2}{cmd:. check_assumption homoskedasticity, seed(1)}{p_end}
{phang2}{cmd:. check_assumption independence, groups(rep78) seed(1)}{p_end}
{phang2}{cmd:. check_assumption error_normality}{p_end}
{phang2}{cmd:. check_assumption error_normality, noplot}{p_end}


{title:Stored results}

{pstd}
{cmd:check_assumption} stores the following in {cmd:r()}:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Scalars}{p_end}
{synopt:{cmd:r(num_tests)}}number of tests{p_end}
{synopt:{cmd:r(min_p)}}the smallest p-value{p_end}
{p2col 5 24 28 2: Macros}{p_end}
{synopt:{cmd:r(names)}}the names of the tests{p_end}
{p2col 5 24 28 2: Matrices}{p_end}
{synopt:{cmd:r(tests)}}tests by statistic, df (missing if it has none), p_value, n{p_end}


{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
