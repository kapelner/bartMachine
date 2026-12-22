% BARTMACHINE Bayesian additive regression trees (BART), for MATLAB and GNU Octave
% Version 2.3.0 (engine of bartMachine 2.3.0)
%
% Building the MEX file, once
%   make                          - compiles the engine (a C++17 compiler is needed)
%
% Models
%   bartmachine.fit               - fits a model for regression or classification
%   bartmachine.BartMachine       - a fitted model: predict, intervals, draws, what is in it, plots
%   bartmachine.load              - a model from a file that any language's package wrote
%   bartmachine.fromBytes         - a model from bytes
%   bartmachine.defaultOptions    - the options of a model and their defaults
%
%   bartmachine.fitMulticlass     - a model of three or more classes (fit makes one when y has more than two)
%   bartmachine.MulticlassModel   - its class: predict, predictClass, posterior, credibleIntervals, partialDependence, varImportance,
%                                   convergenceDiagnostics, errors, fitResults
%
% The models built on the fits (help bartmachine.WrapperModel)
%   bartmachine.fitCausal         - causal effects of a binary treatment
%   bartmachine.fitSurvival       - discrete-time survival
%   bartmachine.fitCompetingRisks - competing risks
%   bartmachine.fitRecurrent      - recurrent events
%   bartmachine.fitHurdle         - a two-part model of a response with zeros
%   bartmachine.WrapperModel      - their class: predict, hazardRatio, estimates, tidy, augment, summary, fitResults, toBytes, save
%
% Models whose sampler does more than the trees
%   bartmachine.fitExtended       - a linear part, random intercepts, censored responses, heteroskedastic noise
%   bartmachine.fitOrdinal        - an ordinal response
%   bartmachine.ExtendedModel     - their class: predict, predictClass, linearPart, cutpoints, aftSurvival, treeModel, summary, fitResults
%   bartmachine.fitBcf            - a Bayesian causal forest (R's bart_machine_bcf)
%   bartmachine.BcfModel          - its class: predict, estimates, summary, summaryText, fitResults
%
% Methods of a model (help bartmachine.BartMachine)
%   predict, predictClass, posterior, credibleIntervals, predictionIntervals, partialDependence
%   sigsqs, splitCounts, inclusionProportions, splitProbabilities, splitConcentrations, interactionCounts, convergence, treeDepths, treeNumNodes,
%   samplerRecord
%   summary, summaryValues, tidy, glance (R's summary(), tidy() and glance())
%   checkAssumptionHomoskedasticity, checkAssumptionIndependence, checkAssumptionErrorNormality (R's check_assumption_...)
%   convergenceDiagnostics (a bartmachine.ConvergenceDiagnostics, shown as R's print()), leaves, sameLeaf, projectionWeights, nodeTable
%   toBytes, save, delete
%   plotConvergenceDiagnostics, plotYVsYhat, plotSigsqsHistogram, plotPartialDependence
%
% Many models
%   bartmachine.fitArray          - R's bartMachineArr: a model and replicates of it
%   bartmachine.averagePrediction - the average of the predictions of several models (R's predict() of a bartMachineArr)
%   bartmachine.crossValidate     - out-of-fold predictions over a grid of hyperparameters, with R's errors (R's k_fold_cv)
%   bartmachine.fitCv             - chooses the hyperparameters by cross-validation and fits the model with them (R's bartMachineCV)
%   bartmachine.regressionErrors  - L1, L2, RMSE and pseudo R^2 of predictions, as R's
%   bartmachine.classificationErrors - counts, misclassification, Brier score and log loss of probabilities, as R's
%   bartmachine.permutationTest   - tests whether columns matter ('StopAlpha' stops early)
%   bartmachine.linearityTest     - tests whether y depends on X beyond a linear model (R's linearity_test)
%   bartmachine.olsResiduals      - the residuals of the least-squares regression of y on X
%   bartmachine.modelMatrix       - the matrix the trees split on and the names of its columns (R's dummify_data)
%   bartmachine.selectVariables   - chooses the features that matter
%   bartmachine.selectVariablesCv - chooses the rule of selection by cross-validation, and the features (R's var_selection_by_permute_cv)
%   bartmachine.varImportance     - the share of the splits of each feature, over several models
%   bartmachine.interactions      - how often pairs of features interact
%   bartmachine.rmseByNumTrees    - the error by the number of trees
%   bartmachine.plot              - draws the result of one of the five functions above
%
% 'Verbose', true, off by default, prints R's messages (fit, fitCv, ...) and gives R's warnings (unknown features of new data; too few permutations)
%
% Versions
%   bartmachine.version           - of the toolbox
%   bartmachine.engineVersion     - of the C++ engine
%   bartmachine.buildInfo         - how the engine was compiled
%
% The guide is doc/GettingStarted.m: addpath('doc'); publish('GettingStarted.m') in MATLAB, or run it. The counterpart of R's vignette is
% doc/Vignette.m, published or run the same way from the folder doc. The tests are tests/runTests.m.
%
% To cite: Kapelner, A. and Bleich, J. (2016). bartMachine: Machine Learning with Bayesian Additive Regression Trees. Journal of Statistical
% Software, 70(4), 1-40. doi:10.18637/jss.v070.i04
%
% Copyright (c) 2014 Adam Kapelner and Justin Bleich, MIT license.
