function [model, cv] = bartMachineCV(X, y, varargin)
%bartmachine.bartMachineCV Chooses the hyperparameters by cross-validation and fits the model with the best ones (R: bartMachineCV).
%   [model, cv] = bartmachine.bartMachineCV(X, y) tries settings of the number of trees, K, Nu and Q (and Alpha and NumCuts) by cross-validation and builds
%   the model of all rows with the best one, a bartmachine.BartModel like any other. X and y are as for bartmachine.bartMachine. cv has
%     CvStats   the settings tried in the order of their errors, the chosen one first (R's cv_stats), a table in MATLAB and a struct of columns in
%               Octave: k, nu, q, num_trees, oos_error, percent_diff (from the lowest; for 'log_density', whose errors can have any sign, that of the
%               exponentials), alpha, num_cuts (NaN: the values of the data) and share (of the length of the chains that the error is from), and with
%               two values of SampleKCvs, SparseCvs or HeteroskedasticCvs also sample_k, sparse or heteroskedastic (1 or 0)
%     Folds     the fold of every row
%     CvTrials  the trials of a search in their order, in the same form ([] for a grid)
%
%   Options, besides those of bartmachine.bartMachine. What is not given has R's default:
%     'NumTreesCvs'   the numbers of trees to try ([50 200])
%     'KCvs'          the values of K ([2 3 5]; [0.5 1 2] for classification, [1 2 3.5] for logit, or only 2 if K is sampled; [0.5 1 2] for an ordinal response)
%     'NuQCvs'        pairs of Nu and Q, a row each (regression; [3 0.9; 3 0.99; 10 0.75])
%     'AlphaCvs', 'NumCutsCvs'  the values of Alpha and NumCuts (0: splits at the values of the data), by default those of the options
%     'SampleKCvs'    [false true] compares a K that is drawn with the trees with the fixed values of K, one more setting for each combination of the others
%     'SparseCvs'     [true false] compares models with and without the sparse prior, twice the grid. Neither is for more than two unordered classes
%     'HeteroskedasticCvs'  [false true] compares regressions with a constant variance of the noise with heteroskedastic ones, by 'log_density' unless
%                     'LossFunction' says otherwise. Nu and Q have no effect on the latter, so only the first pair of NuQCvs is tried with them
%     'Heteroskedastic'  true for a regression whose models are all heteroskedastic (then without 'HeteroskedasticCvs'), by a forest of
%                     'NumVarianceTrees' (50) trees with the prior 'VariancePriorSd' (1.5), as in bartmachine.bartMachineExtended
%     'KFolds'        5; 'FoldsVec': the fold, 1, 2, ..., of every row, by default at random
%     'LossFunction'  for classification: 'brier' (the default), 'log' or 'misclassification', which predicts the class above 'ProbRuleClass' (0.5);
%                     for an ordinal response also 'rps', the ranked probability score, its default. For regression 'rmse'
%                     (the default) or 'log_density', minus the mean log predictive density of the held-out responses on the scale of y, which
%                     judges the whole predictive distribution and not only the mean
%     'Search'        'grid' (the default) tries every combination; 'random', 'halving' and 'bayesopt' search between the smallest and the largest
%                     of the values, with the work of 'SearchBudget' settings (by default the size of the grid)
%     'CvChainShare'  the share of the burn-in and the samples that the models of the folds have (1)
%     'ShareModels'   whether settings that differ in Nu and Q only share their models where that is accurate (true)
%     'Verbose'       true prints R's lines about the settings tried, the one chosen and the model built with it
%     'PrintTreeIllustrations'  true draws the trees of the model that is built, as in bartmachine.bartMachine
%     'Wait'          false returns a bartmachine.BartMachineBuild at once, as in bartmachine.bartMachine: [model, cv] = bartMachineWait(build) gives what is described here. A
%                     stop during the cross-validation leaves nothing; after it, only the last model has fewer draws. 'Verbose' then prints only that it began
%
%   If y has more than two classes, model is a bartmachine.MulticlassModel, from a grid of 'NumTreesCvs', 'KCvs' and 'AlphaCvs' only; the options of
%   bartmachine.bartMachineMulticlass may be given too, and CvStats has k, num_trees, alpha, brier_score, log_loss, misclassification_error, oos_error
%   and percent_diff. With 'ResponseTransform', 'log' it is a bartmachine.ExtendedModel, and the errors are those of log(y), as in R, but 'log_density'
%   is of the density of y. If the chosen model is heteroskedastic (its property Heteroskedastic), it is a bartmachine.ExtendedModel too.
%
%   An ordinal response is an ordinal categorical, or any y with its values from the lowest to the highest as 'Levels'; the options of
%   bartmachine.bartMachineOrdinal ('OrdinalLink', 'LinearCovariates', 'RandomIntercepts') may then be given too. model is then a
%   bartmachine.ExtendedModel, chosen by any 'Search'; there is no 'NuQCvs', and 'KCvs' has one value with the link 'cloglog', whose prior has no K.
%
%   Example:
%       [model, cv] = bartmachine.bartMachineCV(X, y, 'Search', 'bayesopt', 'SearchBudget', 10, 'Seed', 1, 'NumChains', 4);
%
%   See also bartmachine.kFoldCv, bartmachine.bartMachine.
own = struct('NumTreesCvs', [], 'KCvs', [], 'NuQCvs', [], 'AlphaCvs', [], 'NumCutsCvs', [], 'SampleKCvs', [], 'SparseCvs', [], ...
             'HeteroskedasticCvs', [], 'Heteroskedastic', [], 'NumVarianceTrees', [], 'VariancePriorSd', [], 'KFolds', [], 'FoldsVec', [], 'LossFunction', [], 'ProbRuleClass', [], ...
             'Search', [], 'SearchBudget', [], 'CvChainShare', [], 'ShareModels', [], 'PrintTreeIllustrations', false, 'Wait', true);
ordinal = bartmachine.internal.isOrdinal(y, varargin);
if ordinal
    own.LossFunction = 'rps';
    [columns, codes, levels, engine, o, call] = bartmachine.internal.ordinalProblem(X, y, varargin, own);
    options = cvOptions(call);
    messages = @(r) bartmachine.internal.printText(bartmachine.internal.bartmex('xcv_messages', engine, o, options, r));
    make = @(id, extended) bartmachine.ExtendedModel(id, levels);
    fit = {'xfit_ordinal_cv', columns, codes, engine, o, options};
elseif bartmachine.internal.isMulticlass(y, varargin)
    [columns, codes, texts, labels, engine, m, call] = bartmachine.internal.multiclassProblem(X, y, varargin, own);
    if call.PrintTreeIllustrations, bartmachine.internal.fail('PrintTreeIllustrations is not available for models of three or more classes'); end
    options = cvOptions(call);
    messages = @(r) bartmachine.internal.printText(bartmachine.internal.bartmex('mcv_messages', engine, m, options, r));
    make = @(id, extended) bartmachine.MulticlassModel(id, labels);
    fit = {'mfit_cv', columns, codes, texts, engine, m, options};
else
    [columns, numbers, engine, call, classes] = bartmachine.internal.problem(X, y, varargin, own);
    options = cvOptions(call);
    messages = @(r) bartmachine.internal.printText(bartmachine.internal.bartmex('cv_messages', engine, options, r));
    make = @(id, extended) plainOrExtended(id, extended, classes);
    ofLog = isfield(engine, 'response_transform') && strcmp(engine.response_transform, 'log');
    prior = ~isempty(call.VariancePriorSd);  % which the engine refuses without heteroskedastic models
    if prior && ~isempty(classes), bartmachine.internal.fail('VariancePriorSd needs a numeric response'); end
    if isempty(classes) && (prior || (isfield(options, 'heteroskedastic_cvs') && any(options.heteroskedastic_cvs)))
        % the chosen model is of one of two kinds
        forest = struct();
        if ~isempty(call.NumVarianceTrees), forest.num_variance_trees = double(call.NumVarianceTrees); end
        if prior, forest.variance_prior_sd = double(call.VariancePriorSd); end
        fit = {'xfit_regression_cv', columns, numbers, engine, forest, options};
    elseif ofLog
        fit = {'xfit_cv', columns, numbers, engine, options};
    else
        fit = {'fit_cv', columns, numbers, engine, options};
    end
end
if ~bartmachine.internal.waitOption(call)
    id = bartmachine.internal.bartmex(['k' fit{1}], fit{2:end});
    model = bartmachine.BartMachineBuild(id, @(id, extended, r) complete(make(id, extended), r, call));
    cv = [];  % bartMachineWait gives it
    if call.Verbose, fprintf('bartMachine cross-validates in the background...\n'); end
    return
end
if call.Verbose, messages([]); end
if strcmp(fit{1}, 'xfit_regression_cv')
    [id, r, extended] = bartmachine.internal.bartmex(fit{:});
else
    [id, r] = bartmachine.internal.bartmex(fit{:});
    extended = strcmp(fit{1}, 'xfit_cv');
end
model = make(id, extended);
if call.Verbose
    messages(r);
    % then what R prints of the model that is built with the chosen setting
    if isa(model, 'bartmachine.MulticlassModel')
        bartmachine.internal.printText(bartmachine.internal.bartmex('mfit_messages', numel(labels), m));
    else
        engine.num_trees = r.num_trees(1);
        engine.num_cuts = r.num_cuts(1);
        if isnan(engine.num_cuts), engine.num_cuts = 0; end
        if ordinal
            bartmachine.internal.printText(bartmachine.internal.bartmex('xfit_messages', columns, engine, o, true, '1', false));
        else
            bartmachine.internal.printFit(columns, numbers, engine, classes, isinteger(y) && ~ofLog);
        end
    end
end
[model, cv] = complete(model, r, call);
end

function model = plainOrExtended(id, extended, classes)
if extended, model = bartmachine.ExtendedModel(id); else, model = bartmachine.BartModel(id, classes); end
end

function [model, cv] = complete(model, r, call)
% What bartMachineCV returns, of its model and the results of the engine, with the trees drawn if 'PrintTreeIllustrations' asks for it
if call.PrintTreeIllustrations
    drawn = model;
    if isa(model, 'bartmachine.ExtendedModel'), drawn = treeModel(model); end
    bartmachine.internal.illustrate(drawn, call.Verbose);
end
names = fieldnames(r);
trial = names(strncmp(names, 'trial_', 6));
trials = struct();
for i = 1:numel(trial)
    trials.(trial{i}(7:end)) = r.(trial{i});
end
cv = struct('CvStats', bartmachine.internal.asTable(rmfield(r, [trial; {'folds'}])), 'Folds', r.folds, 'CvTrials', []);
if ~isempty(trial), cv.CvTrials = bartmachine.internal.asTable(trials); end
end

function o = cvOptions(call)
% The options of the cross-validation under the names of the engine; those that are not given are left out
names = struct('NumTreesCvs', 'num_trees_cvs', 'KCvs', 'k_cvs', 'AlphaCvs', 'alpha_cvs', 'NumCutsCvs', 'num_cuts_cvs', 'SampleKCvs', 'sample_k_cvs', 'SparseCvs', 'sparse_cvs', ...
               'HeteroskedasticCvs', 'heteroskedastic_cvs', 'KFolds', 'num_folds', 'FoldsVec', 'folds', 'ProbRuleClass', 'prob_rule', 'SearchBudget', 'search_budget', 'CvChainShare', 'cv_chain_share', 'ShareModels', 'share_models');
o = struct();
keys = fieldnames(names);
for i = 1:numel(keys)
    value = call.(keys{i});
    if isempty(value), continue, end
    if ~((isnumeric(value) || islogical(value)) && isreal(value)), error('bartmachine:type', '%s must be numbers', keys{i}); end
    o.(names.(keys{i})) = double(value(:)');
end
if ~isempty(call.Heteroskedastic)
    if ~isempty(call.HeteroskedasticCvs), bartmachine.internal.fail('give HeteroskedasticCvs or Heteroskedastic, not both'); end
    if call.Heteroskedastic, o.heteroskedastic_cvs = 1; end
end
if ~isempty(call.NuQCvs)
    if ~isnumeric(call.NuQCvs) || size(call.NuQCvs, 2) ~= 2, error('bartmachine:type', 'NuQCvs must have a row [nu q] per pair'); end
    o.nu_cvs = double(call.NuQCvs(:, 1)');
    o.q_cvs = double(call.NuQCvs(:, 2)');
end
if ~isempty(call.LossFunction), o.loss = bartmachine.internal.lossCode(call.LossFunction, isfield(call, 'Levels')); end
if ~isempty(call.Search), o.search = bartmachine.internal.choice(call.Search, {'grid', 'random', 'halving', 'bayesopt'}, 'Search'); end
if isfield(o, 'folds') && ~isfield(o, 'num_folds'), o.num_folds = max(o.folds); end
end
