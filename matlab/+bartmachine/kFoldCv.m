function result = kFoldCv(X, y, grid, varargin)
%bartmachine.kFoldCv Cross-validation over a grid of hyperparameters, with R's errors (R: k_fold_cv).
%   result = bartmachine.kFoldCv(X, y, grid) builds models for every combination of the values in grid, a struct with any of the fields K, Q,
%   Nu, Alpha and NumTrees, on all folds but one, and predicts the rows of that fold:
%       cv = bartmachine.kFoldCv(X, y, struct('K', [1 2 3 5]), 'Seed', 1);
%       cv.rmse, cv.Points(cv.Best)
%   The result has
%     Points       a struct array with the combinations
%     Predictions  the out-of-fold predictions, rows x points (for classification, probabilities)
%     Folds        the fold of every row
%     and the errors, one per point, under R's names. Regression: L1_err, L2_err, rmse, PseudoRsq, or with 'Quantile' check_loss,
%     PseudoR1 and share_below (see bartPredictForTestData of bartmachine.ExtendedModel). Classification: confusion_matrix (3 x 3 x
%     points: actual classes in rows, predicted ones in columns, in the order of Classes, the one whose probability is predicted first, and the
%     shares of errors in the margins), misclassification_error (rounded to 3 decimals as in R), brier_score, log_loss
%                  With 'LossFunction', 'log_density' also log_density, the mean log predictive density of the responses on the scale of y (larger is
%                  better), and pointwise_log_density, that of every response, rows x points
%     oos_error    the one to compare: rmse, check_loss or the one of 'LossFunction' (minus log_density)
%     Best         the number of the point with the smallest oos_error ([] if none is defined)
%   As in R, a fold's model of a regression has one chain unless 'NumChains' is given. bartmachine.bartMachineCV also builds the model with the best setting.
%
%   A struct array of more than one element is a list of points instead, each with the same fields, e.g. to pair Nu and Q as R's nu_q_cvs:
%       grid = struct('Nu', {3, 3, 10}, 'Q', {0.9, 0.99, 0.75});
%
%   Options, besides those of bartmachine.bartMachine:
%     'KFolds'  5 by default
%     'FoldsVec'  the fold, 1, ..., KFolds, of every row; by default at random
%     'LossFunction'  for classification: 'brier' (the default), 'log' or 'misclassification'; for an ordinal response also 'rps', its default.
%                     For regression 'rmse' (the default) or 'log_density', minus the mean log predictive density, which judges the whole predictive
%                     distribution and not only the mean; the models of the folds then have other seeds, as in R
%     'Heteroskedastic'  true for regressions with a noise whose standard deviation depends on the predictors, by a forest of 'NumVarianceTrees' (50)
%                     trees with the prior 'VariancePriorSd' (1.5), as in bartmachine.bartMachineExtended; Nu and Q have no effect on them
%     'ProbRuleClass'  the probability above which the class is predicted (0.5)
%     'SummarizePosteriorVia'  for regression: whether the prediction of a row is the 'mean' (the default), the 'median' or the 'mode' of its posterior draws,
%                     as in predict of bartmachine.BartModel. The errors are those of these predictions
%                     (a warning, bartmachine:unreliableMeans, says if a few extreme draws rule some of the means of models of log(y): use the median)
%
%   An ordinal response is an ordinal categorical, or any y with its values from the lowest to the highest as 'Levels'; the options of
%   bartmachine.bartMachineOrdinal ('OrdinalLink', 'LinearCovariates', 'RandomIntercepts') may then be given too. The grid then has no Nu
%   and Q, Predictions are the probabilities of the levels (rows x levels x points), Classes the levels, confusion_matrix is (levels + 1) x (levels + 1) x points, and
%   there is also ranked_probability_score, the sum over the cutpoints of the Brier scores of P(y <= level), which 'LossFunction', 'rps' names.
%
%   See also bartmachine.bartMachineCV, bartmachine.bartMachine.
if nargin < 3 || isempty(grid), grid = struct(); end
if ~isstruct(grid) || isempty(grid), error('bartmachine:type', 'the grid must be a struct'); end
own = struct('KFolds', 5, 'FoldsVec', [], 'LossFunction', 'brier', 'ProbRuleClass', 0.5, 'Heteroskedastic', false, 'NumVarianceTrees', [], ...
             'VariancePriorSd', [], 'SummarizePosteriorVia', 'mean');
ordinal = bartmachine.internal.isOrdinal(y, varargin);
if ordinal
    own.LossFunction = 'rps';
    [columns, codes, levels, engine, o, call] = bartmachine.internal.ordinalProblem(X, y, varargin, own);
else
    [columns, numbers, engine, call, classes] = bartmachine.internal.problem(X, y, varargin, own);
end
heteroskedastic = ~isempty(call.Heteroskedastic) && logical(call.Heteroskedastic);
ofNoise = heteroskedastic || ~isempty(call.VariancePriorSd);  % the engine refuses the prior without heteroskedastic models
if ofNoise && (ordinal || ~isempty(classes)), bartmachine.internal.fail('Heteroskedastic needs a numeric response'); end
if ordinal && ~strcmp(call.SummarizePosteriorVia, 'mean')
    bartmachine.internal.fail('SummarizePosteriorVia is for regression: the predictions of this model are the posterior means of class probabilities');
end
allowed = {'K', 'Q', 'Nu', 'Alpha', 'NumTrees'};
names = fieldnames(grid);
points = struct();
if ~isscalar(grid)
    % a list of points: each element of the struct array is one
    list = grid(:)';
    for p = 1:numel(list)
        for i = 1:numel(names)
            which = find(strcmpi(strrep(names{i}, '_', ''), allowed), 1);
            if isempty(which), bartmachine.internal.fail('%s cannot be in the grid: it can have K, Q, Nu, Alpha and NumTrees', names{i}); end
            value = double(list(p).(names{i}));
            if ~isscalar(value), bartmachine.internal.fail('every point of the grid needs one value of each field'); end
            points(p).(allowed{which}) = value;
        end
    end
    grid = struct();
    names = {};
end
for i = 1:numel(names)
    which = find(strcmpi(strrep(names{i}, '_', ''), allowed), 1);
    if isempty(which), bartmachine.internal.fail('%s cannot be in the grid: it can have K, Q, Nu, Alpha and NumTrees', names{i}); end
    values = double(grid.(names{i})(:));
    if isempty(values), bartmachine.internal.fail('a part of the grid is empty'); end
    % every earlier point with every value of this one, the last name varying fastest
    count = numel(points);
    points = repmat(points(:)', numel(values), 1);
    for v = 1:numel(values)
        for c = 1:count
            points(v, c).(allowed{which}) = values(v);
        end
    end
    points = points(:)';
end
engineNames = struct('K', 'k', 'Q', 'q', 'Nu', 'nu', 'Alpha', 'alpha', 'NumTrees', 'num_trees');
given = struct();
names = fieldnames(points);
for i = 1:numel(names)
    given.(engineNames.(names{i})) = [points.(names{i})];
end
if ordinal
    a = struct('num_points', numel(points), 'folds', double(call.FoldsVec(:)'), 'num_folds', call.KFolds, ...
               'loss', bartmachine.internal.lossCode(call.LossFunction, true));
    names = fieldnames(given);
    for i = 1:numel(names), a.(['grid_' names{i}]) = given.(names{i}); end
    r = bartmachine.internal.ordinalCall('k_fold_cv', columns, codes, engine, o, a);
    K = numel(levels);
    result = struct('Points', {points}, 'Predictions', reshape(r.phat, [], K, numel(points)), 'Folds', r.folds, 'Classes', {levels}, ...
                    'confusion_matrix', reshape(r.confusion_matrix, K + 1, K + 1, []));
    errors = {'misclassification_error', 'ranked_probability_score', 'brier_score', 'log_loss', 'oos_error'};
    for i = 1:numel(errors), result.(errors{i}) = r.(errors{i})'; end
    result.Best = r.best + 1;
    if isnan(r.best), result.Best = []; end
    return
end
command = 'cv';
last = double(call.ProbRuleClass);
if ofNoise
    command = 'xcv';
    last = struct('heteroskedastic', double(heteroskedastic));
    if ~isempty(call.NumVarianceTrees), last.num_variance_trees = double(call.NumVarianceTrees); end
    if ~isempty(call.VariancePriorSd), last.variance_prior_sd = double(call.VariancePriorSd); end
end
r = bartmachine.internal.bartmex(command, columns, numbers, engine, given, double(call.FoldsVec(:)'), call.KFolds, ...
                                 bartmachine.internal.lossCode(call.LossFunction, false), last, char(call.SummarizePosteriorVia));
bartmachine.internal.warnOfUnreliableMeans(r, numel(r.folds));
result = struct('Points', {points}, 'Predictions', r.y_hat, 'Folds', r.folds);
errors = {'L1_err', 'L2_err', 'rmse', 'PseudoRsq'};
if isfield(r, 'check_loss'), errors = {'check_loss', 'PseudoR1', 'share_below'}; end
if ~isempty(classes)
    errors = {'misclassification_error', 'brier_score', 'log_loss'};
    result.Classes = classes([2 1]);
    result.confusion_matrix = reshape(r.confusion_matrix, 3, 3, []);
end
if isfield(r, 'log_density')
    errors{end + 1} = 'log_density';
    result.pointwise_log_density = r.pointwise_log_density;
end
for i = 1:numel(errors), result.(errors{i}) = r.(errors{i})'; end
result.oos_error = r.oos_error';
result.Best = r.best + 1;  % the engine counts the points from 0
if isnan(r.best), result.Best = []; end
end
