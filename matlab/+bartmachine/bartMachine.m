function model = bartMachine(X, y, varargin)
%bartmachine.bartMachine Fits a BART model.
%   model = bartmachine.bartMachine(X, y) fits Bayesian additive regression trees to the response y.
%
%   X is a numeric matrix with a row per observation, whose columns are then called x1, x2, ..., or a table, or a struct with a field per column.
%   Columns of texts (cellstr, string, categorical) are factors; their levels are sorted by their bytes. NaN, <undefined>, <missing> and '' are
%   missing values, which need 'UseMissingData', true.
%
%   y is numeric for a regression. A logical, cellstr, string or categorical y with two values makes a classification, whose predictions are the
%   probability of the second class in sorted order.
%
%   bartmachine.bartMachine(X, y, Name, Value, ...) sets options. Names are taken without regard to case and underscores. An empty value is the default.
%     'Classification'      true if numbers in y are classes
%     'PositiveClass'       the class whose probability is predicted
%     'NumThreads'          by default the number of processors
%     'Progress'            a function handle that is called now and then with the share of the work that is done; if it returns false, the fit stops
%     'Verbose'             true prints what R's bartMachine(verbose = TRUE) prints before the sampler starts
%     'PrintTreeIllustrations'  true also draws the trees to PNG files in the current folder, a file per posterior sample with its trees side by side:
%                           BART_sample_00001.png, BART_sample_00002.png, ... At a split is its rule, which sends a row to the left, at a leaf its value.
%                           This is slow, and there are as many files as samples: use it with few trees and samples. Not for three or more classes, as in R.
%     'Wait'                false returns a bartmachine.BartMachineBuild at once, while the model is built in the background: its bartMachineProgress tells how
%                           far it is, bartMachineStop ends it early and bartMachineWait gives the model. Not for three or more classes that have no order,
%                           and without 'Progress'
%   and the options of the model, whose defaults bartmachine.defaultOptions gives:
%     'NumTrees'            trees in the sum
%     'NumBurnIn'           first iterations of every chain, which are dropped
%     'NumSamples'          posterior draws that are kept, in all chains together (0, the default: 1500 for classification with a sampled K, else 1000)
%     'Alpha', 'Beta'       the prior probability that a node at depth d is split is Alpha * (1 + d)^(-Beta)
%     'K'                   shrinkage of the leaf values: larger is smoother. The default is 2, and 5 with 'Quantile'
%     'Q', 'Nu'             the prior of sigma^2: the quantile at which the estimate from the data is put, and its degrees of freedom (regression)
%     'MhProbSteps'         how often the sampler tries to grow, prune and change a tree: three weights
%     'NumChains'           independent chains; 0: one per thread
%     'Thin'                keep every Thin-th draw of a chain
%     'NumCuts'             split values from a grid of so many in the range of a column; 0: those of the data
%     'DispersedStarts'     start the chains from trees drawn from the prior
%     'ChangeAnyNode'       the change step may alter any split and not only the lowest ones
%     'SampleK'             draw the shrinkage along with the trees, K being the start: 1 always, 0 never, -1 (the default) for classification only
%     'Sparse'              learn which predictors to split on (Linero's sparse prior), for many predictors of which few matter: 1 (true), 0 (false), or
%                           -1 (the default): on, but off for bartMachineCausal, whose small average effects it shrinks
%     'NumWarmStart'        so many burn-in iterations build every tree anew from its root
%     'FactorOrders'        split a factor of many levels by so many random orders of its levels; 0: an indicator per level
%     'UseMissingData'      let the trees send missing values left or right; without it they are an error
%     'MissingIndicators'   with UseMissingData, also add a feature that says where each feature is missing
%     'SSqY'                the estimate for the prior of sigma^2: 'mse' of a linear regression, or 'var', the variance of y
%     'SigSqEst'            that estimate itself, on the scale of y
%     'ResponseTransform'   'none' (the default), or 'log': a regression of log(y), y above 0, whose predictions, intervals and errors of kFoldCv are on the
%                           scale of y. The model is a bartmachine.ExtendedModel. For bartMachine, bartMachineExtended, bartMachineCV and kFoldCv
%     'Quantile'            a probability strictly between 0 and 1: a regression of that quantile of y instead of its mean, such as 0.5 for the median (quantile
%                           BART). The model is a bartmachine.ExtendedModel. For bartMachine, bartMachineExtended and kFoldCv, whose errors are then the check
%                           loss. Not to be confused with 'Q'
%     'NonparametricErrors' true: the errors of a regression are a Dirichlet-process mixture of normals, estimated with the trees, instead of normal. The model is a
%                           bartmachine.ExtendedModel, whose getErrorDensity gives their density. For bartMachine and bartMachineExtended, with 'LinearCovariates' or
%                           without
%     'ErrorPrior'          with 'NonparametricErrors': a struct with any of the parts of their prior: Nu (10; above 2), Q (0.95), MeanScale (10), MaxClusters (a tenth
%                           of the number of rows, rounded down, at least 2), Power (0.5), Concentration (sampled unless it is given)
%     'Seed'                of the random numbers; without it every fit differs
%     'CovPriorVec'         a weight per column of the data: how often it is proposed for a split
%     'InteractionConstraints'  a cell of groups of columns (names or numbers) that may interact
%     'KeepLeafYAvg'        keep the average response in every leaf, for the posterior means of BartModel.extractRawNodeData; changes no draw
%
%   If y has more than two classes (texts, or numbers with 'Classification', true), the result is a bartmachine.MulticlassModel, as from
%   bartmachine.bartMachineMulticlass, whose options ('MulticlassMethod', 'ClassOrder', ...) bartMachine then takes; if y is an ordinal categorical of more than two categories, it
%   is a bartmachine.ExtendedModel, as from bartmachine.bartMachineOrdinal (as R's ordered factors).
%
%   With 'Seed' and 'NumChains' the model is the same on every machine, in every language and for any number of threads. Ctrl+C stops a fit.
%
%   Example:
%       X = rand(200, 3);  y = 10 * sin(pi * X(:, 1) .* X(:, 2)) + randn(200, 1);
%       model = bartmachine.bartMachine(X, y, 'Seed', 1, 'NumChains', 4);
%       yhat = predict(model, X);
%
%   See also bartmachine.BartModel, bartmachine.defaultOptions, bartmachine.bartMachineCV, bartmachine.bartMachineExtended, bartmachine.bartMachineLoad.
if isa(y, 'categorical') && isordinal(y) && numel(categories(y)) > 2
    model = bartmachine.bartMachineOrdinal(X, y, varargin{:});
    return
elseif bartmachine.internal.isMulticlass(y, varargin)
    [waits, others] = withoutWait(varargin);
    if ~waits, bartmachine.internal.fail('wait = FALSE does not go with a response of more than two unordered classes.'); end
    model = bartmachine.bartMachineMulticlass(X, y, others{:});
    return
end
[columns, numbers, engine, call, classes] = bartmachine.internal.problem(X, y, varargin, struct('PrintTreeIllustrations', false, 'Wait', true));
if (isfield(engine, 'response_transform') && strcmp(engine.response_transform, 'log')) || isfield(engine, 'quantile') || ...
        (isfield(engine, 'nonparametric_errors') && engine.nonparametric_errors)
    model = bartmachine.bartMachineExtended(X, y, varargin{:});
    return
end
wait = bartmachine.internal.waitOption(call);
if call.Verbose, bartmachine.internal.printFit(columns, numbers, engine, classes, isinteger(y)); end
if wait
    model = bartmachine.internal.completeModel(false, bartmachine.internal.bartmex('fit', columns, numbers, engine), classes, call);
else
    model = bartmachine.BartMachineBuild(bartmachine.internal.bartmex('kfit', columns, numbers, engine), false, classes, call);
end
end

function [waits, others] = withoutWait(arguments)
% Whether the pairs of options have no 'Wait', false, and the others of them
is = false(1, numel(arguments));
waits = true;
for i = 1:2:numel(arguments) - 1
    if (ischar(arguments{i}) || isa(arguments{i}, 'string')) && strcmpi(char(arguments{i}), 'wait')
        is(i:i + 1) = true;
        waits = isempty(arguments{i + 1}) || ~isequal(double(arguments{i + 1}), 0);
    end
end
others = arguments(~is);
end
