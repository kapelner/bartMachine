function result = investigateVarImportance(X, y, varargin)
%bartmachine.investigateVarImportance How much of the splits each feature gets (R: investigate_var_importance).
%   result = bartmachine.investigateVarImportance(X, y) builds several models of the data and gives result.Features, result.Proportions (models x features:
%   the share of each feature among the splits of every model) and their result.Mean and result.Sd over the models.
%   bartmachine.plot(result) draws the average shares with their standard errors, largest first.
%
%   Options, besides those of bartmachine.bartMachine:
%     'NumReplicates'  the number of models (5)
%     'Type'           'splits' (the default), or 'trees': counts the trees that use a feature and not its splits
%   For more than two classes, investigateVarImportance is a method of the bartmachine.MulticlassModel, which fits no other models.
%   'NumTrees' is 20 by default here: few trees make the features compete for the splits.
%
%   An ordinal response is an ordinal categorical, or any y with its values from the lowest to the highest as 'Levels'; the options of
%   bartmachine.bartMachineOrdinal ('OrdinalLink', 'LinearCovariates', 'RandomIntercepts') may then be given too. Its linear covariates
%   and random intercepts are no features.
%
%   The proportions say how the trees use the features, not whether a feature matters: a
%   factor has a proportion per level (add them up for the column), and strong features
%   take splits from the others. To ask whether a column matters, use covImportanceTest.
%
%   See also bartmachine.plot, bartmachine.varSelectionByPermute, bartmachine.interactionInvestigator.
own = struct('NumReplicates', 5, 'Type', 'splits');
ordinal = bartmachine.internal.isOrdinal(y, varargin);
if ordinal
    [columns, codes, ~, engine, o, call] = bartmachine.internal.ordinalProblem(X, y, [{'NumTrees', 20}, varargin], own);
else
    [columns, numbers, engine, call] = bartmachine.internal.problem(X, y, [{'NumTrees', 20}, varargin], own);
end
if call.NumReplicates < 2, bartmachine.internal.fail('NumReplicates must be at least 2'); end
countTrees = bartmachine.internal.choice(call.Type, {'splits', 'trees'}, 'Type') == 1;
if ordinal
    [r, features] = bartmachine.internal.ordinalCall('replicate_inclusion', columns, codes, engine, o, ...
                                                     struct('num_replicates', call.NumReplicates, 'count_trees', double(countTrees)));
else
    r = bartmachine.internal.bartmex('inclusion', columns, numbers, engine, call.NumReplicates, countTrees);
    features = bartmachine.internal.utf8text(r.features);
end
result = struct('Features', {features}, 'Proportions', r.shares, 'Mean', bartmachine.internal.reduce(r.shares, 1, true), 'Sd', std(r.shares, 0, 1), ...
                'Plot', struct('Kind', 'var_importance', 'num_replicates', call.NumReplicates));
end
