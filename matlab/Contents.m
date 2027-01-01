% BARTMACHINE Bayesian additive regression trees (BART), for MATLAB and GNU Octave
% Version 2.4.0 (engine of bartMachine 2.4.0)
%
% Building the MEX file, once
%   make                          - compiles the engine (a C++17 compiler is needed)
%
% Models
%   bartmachine.bartMachine                  - fits a model for regression or classification
%   bartmachine.BartModel                    - a fitted model: predict, intervals, draws, what is in it, plots
%   bartmachine.bartMachineLoad              - a model from a file that any language's package wrote
%   bartmachine.fromBytes                    - a model from bytes
%   bartmachine.defaultOptions               - the options of a model and their defaults
%   bartmachine.BartMachineBuild             - a model that is built in the background ('Wait', false): bartMachineProgress, bartMachineWatch, bartMachineStop, bartMachineWait
%
%   bartmachine.bartMachineMulticlass        - a model of three or more classes (bartMachine makes one when y has more than two)
%   bartmachine.MulticlassModel              - its class: predict, predictClass, bartPredictForTestData, bartMachineGetPosterior, calcCredibleIntervals,
%                                              pdPlot, investigateVarImportance, bartMachineConvergenceDiagnostics, errors, fitResults
%
% The models built on the fits (help bartmachine.WrapperModel)
%   bartmachine.bartMachineCausal            - causal effects of a binary treatment
%   bartmachine.bartMachineSurvival          - discrete-time survival
%   bartmachine.bartMachineCompetingRisks    - competing risks
%   bartmachine.bartMachineRecurrent         - recurrent events
%   bartmachine.bartMachineHurdle            - a two-part model of a response with zeros
%   bartmachine.bartMachineCount             - Poisson and negative binomial regression of counts
%   bartmachine.WrapperModel                 - their class: predict, bartMachineHazardRatio, estimates, tidy, augment, summary, summaryValues, fitResults, toBytes,
%                                              bartMachineSave
%
% Models whose sampler does more than the trees
%   bartmachine.bartMachineExtended          - a linear part, random intercepts, censored responses, heteroskedastic noise, nonparametric errors
%   bartmachine.bartMachineOrdinal           - an ordinal response
%   bartmachine.ExtendedModel                - their class: predict, predictClass, bartMachineGetSdPosterior, getLinearPart, getCutpoints, getErrorDensity, bartMachineAftSurvival,
%                                              bartMachineConvergenceDiagnostics, treeModel, summary, summaryValues, fitResults
%   bartmachine.bartMachineBcf               - a Bayesian causal forest (R's bart_machine_bcf)
%   bartmachine.BcfModel                     - its class: bcfEffects, estimates, tidy, augment, summary, summaryValues, fitResults
%
% Methods of a model (help bartmachine.BartModel)
%   predict, predictClass, bartPredictForTestData, bartMachineGetPosterior, calcCredibleIntervals, calcPredictionIntervals, pdPlot
%   getSigsqs, getVarCountsOverChain, getVarPropsOverChain, splitProbabilities, splitConcentrations, interactionCounts, convergence, treeDepths, treeNumNodes,
%   samplerRecord
%   summary, summaryValues, tidy, glance (R's summary(), tidy() and glance())
%   checkAssumptionHomoskedasticity, checkAssumptionIndependence, checkAssumptionErrorNormality (R's check_assumption_...)
%   checkCalibration, logPredictiveDensity, checkPosteriorPredictive, checkSurvivalPredictions, checkCausalAssumptions, checkSystematicErrorRegions,
%   checkExtrapolation (of every kind of model that R's functions take: help bartmachine.CheckedModel; each gives a bartmachine.ModelCheck, shown as R's print())
%   bartMachineConvergenceDiagnostics (a bartmachine.ConvergenceDiagnostics, shown as R's print()), leaves,
%   nodePredictionTrainingDataIndices, getProjectionWeights, extractRawNodeData
%   toBytes, bartMachineSave, delete
%   plotConvergenceDiagnostics, plotYVsYhat, plotSigsqsHistogram
%
% Many models
%   bartmachine.bartMachineArr               - R's bartMachineArr: a model and replicates of it
%   bartmachine.predictBartMachineArr        - the average of the predictions of several models (R's predict() of a bartMachineArr)
%   bartmachine.kFoldCv                      - out-of-fold predictions over a grid of hyperparameters, with R's errors (R's k_fold_cv)
%   bartmachine.bartMachineCV                - chooses the hyperparameters by cross-validation and fits the model with them (R's bartMachineCV)
%   bartmachine.regressionErrors             - L1, L2, RMSE and pseudo R^2 of predictions, as R's
%   bartmachine.classificationErrors         - counts, misclassification, Brier score and log loss of probabilities, as R's
%   bartmachine.covImportanceTest            - tests whether columns matter ('StopAlpha' stops early)
%   bartmachine.linearityTest                - tests whether y depends on X beyond a linear model (R's linearity_test)
%   bartmachine.olsResiduals                 - the residuals of the least-squares regression of y on X
%   bartmachine.dummifyData                  - the matrix the trees split on and the names of its columns (R's dummify_data)
%   bartmachine.varSelectionByPermute        - chooses the features that matter
%   bartmachine.varSelectionByPermuteCv      - chooses the rule of selection by cross-validation, and the features (R's var_selection_by_permute_cv)
%   bartmachine.investigateVarImportance     - the share of the splits of each feature, over several models
%   bartmachine.interactionInvestigator      - how often pairs of features interact
%   bartmachine.rmseByNumTrees               - the error by the number of trees
%   bartmachine.plot                         - draws the result of one of the five functions above
%
% 'Verbose', true, off by default, prints R's messages (bartMachine, bartMachineCV, ...) and gives R's warnings (unknown features of new data; too few permutations)
%
% Versions
%   bartmachine.version                      - of the toolbox
%   bartmachine.engineVersion                - of the C++ engine
%   bartmachine.bartMachineBuildInfo         - how the engine was compiled
%
% Prediction on a GPU
%   bartmachine.setBartMachineGpu            - 'auto', 'off' or a vendor
%   bartmachine.bartMachineGpuStatus         - the GPU that predictions use, or why it is the CPU
%   bartmachine.bartMachineGpuDevices        - the GPUs of this computer
%
% The guide is doc/GettingStarted.m: addpath('doc'); publish('GettingStarted.m') in MATLAB, or run it. The counterpart of R's vignette is
% doc/Vignette.m, published or run the same way from the folder doc. The tests are tests/runTests.m.
%
% To cite: Kapelner, A. and Bleich, J. (2016). bartMachine: Machine Learning with Bayesian Additive Regression Trees. Journal of Statistical
% Software, 70(4), 1-40. doi:10.18637/jss.v070.i04
%
% Copyright (c) 2014 Adam Kapelner, MIT license.
