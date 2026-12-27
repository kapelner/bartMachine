function result = varSelectionByPermuteCv(X, y, varargin)
%bartmachine.varSelectionByPermuteCv Chooses the rule of selection by cross-validation, and the features with it (R: var_selection_by_permute_cv).
%   result = bartmachine.varSelectionByPermuteCv(X, y) selects features on all folds but one with each of the three rules of bartmachine.varSelectionByPermute,
%   predicts the rows of that fold with a model of those features, and then selects from all rows with the rule that predicts best. The result has
%     BestMethod        'local', 'global_max' or 'global_se'
%     ImportantVars     the names of the features that this rule selects from all rows (possibly none)
%     ErrorByMethod     folds x 3: the squared errors, or the numbers misclassified, of the three rules in the order above
%     Folds             the fold of every row
%     Features, InclusionProportions, Chosen  of all rows: the features, their average shares of the splits, and whether each rule selects them
%                       (features x 3)
%
%   Options:
%     'KFolds'           5; 'FoldsVec': the fold, 1, ..., KFolds, of every row, by default at random
%     'NumReplicates'    models whose shares are averaged (5)
%     'NumPermutations'  100; the level Alpha needs at least 1 / Alpha - 1
%     'NumTrees'         of the models that select (20); 'NumTreesFinal': of those that predict (50)
%     'Alpha'            the level (0.05)
%     'ProbRuleClass'    for classification, the probability above which the class is predicted (0.5)
%     'Model', 'Classification', 'PositiveClass', 'NumThreads', 'Progress', 'Verbose'  as in bartmachine.varSelectionByPermute
%
%   As in R, for classification the models that select have a chain per thread, so the result depends on 'NumThreads', also with 'Seed' and 'NumChains'.
%
%   An ordinal response is an ordinal categorical, or any y with its values from the lowest to the highest as 'Levels' in 'Model', where the options of
%   bartmachine.bartMachineOrdinal may be too. The selection is among the features of the trees (linear covariates and random intercepts are in every model), and as in R
%   the models then have a chain per thread, so the result depends on 'NumThreads'.
%   ErrorByMethod then has the sums of the ranked probability scores of the rows.
%
%   See also bartmachine.varSelectionByPermute, bartmachine.bartMachineCV.
own = struct('KFolds', 5, 'FoldsVec', [], 'NumReplicates', 5, 'NumPermutations', 100, 'NumTrees', 20, 'NumTreesFinal', 50, 'Alpha', 0.05, 'ProbRuleClass', 0.5, ...
             'Model', {{}}, 'Classification', [], 'PositiveClass', [], 'NumThreads', [], 'Progress', [], 'Verbose', false);
[engine, call] = bartmachine.internal.parseOptions(varargin, own, {});
if ~isempty(fieldnames(engine)), bartmachine.internal.fail('the options of the models are given in ''Model'''); end
if ~iscell(call.Model), error('bartmachine:type', 'Model must be a cell of names and values'); end
shared = {'Classification', call.Classification, 'PositiveClass', call.PositiveClass, 'NumThreads', call.NumThreads, 'Progress', call.Progress};
ordinal = bartmachine.internal.isOrdinal(y, [call.Model(:)', shared]);
if ordinal
    [columns, codes, ~, engine, o] = bartmachine.internal.ordinalProblem(X, y, [call.Model(:)', shared(5:end)], struct());
else
    [columns, numbers, engine] = bartmachine.internal.problem(X, y, [call.Model(:)', shared], struct());
end
if call.Verbose
    bartmachine.internal.warnText('bartmachine:permutations', bartmachine.internal.bartmex('permutations_warning', call.NumPermutations, call.Alpha));
end
settings = struct('folds', double(call.FoldsVec(:)'), 'num_folds', call.KFolds, 'num_replicates', call.NumReplicates, 'num_permutations', call.NumPermutations, ...
                  'num_trees', call.NumTrees, 'num_trees_final', call.NumTreesFinal, 'alpha', call.Alpha, 'prob_rule', call.ProbRuleClass);
if ordinal
    [r, features] = bartmachine.internal.ordinalCall('select_variables_cv', columns, codes, engine, o, settings);
else
    [r, features] = bartmachine.internal.bartmex('select_cv', columns, numbers, engine, settings);
    features = bartmachine.internal.utf8text(features);
end
rules = {'local', 'global_max', 'global_se'};
% the engine counts the rules and the features from 0
result = struct('BestMethod', rules{r.best_method + 1}, 'ImportantVars', {features(r.important_vars_cv(:)' + 1)}, 'ErrorByMethod', r.error_by_method, ...
                'Folds', r.folds, 'Features', {features}, 'InclusionProportions', r.inclusion', 'Chosen', r.chosen ~= 0);
end
