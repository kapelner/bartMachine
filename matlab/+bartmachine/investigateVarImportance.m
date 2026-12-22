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
%   See also bartmachine.plot, bartmachine.varSelectionByPermute, bartmachine.interactionInvestigator.
[columns, numbers, engine, call] = bartmachine.internal.problem(X, y, [{'NumTrees', 20}, varargin], struct('NumReplicates', 5, 'Type', 'splits'));
if call.NumReplicates < 2, bartmachine.internal.fail('NumReplicates must be at least 2'); end
r = bartmachine.internal.bartmex('inclusion', columns, numbers, engine, call.NumReplicates, bartmachine.internal.choice(call.Type, {'splits', 'trees'}, 'Type') == 1);
features = bartmachine.internal.utf8text(r.features);
result = struct('Features', {features}, 'Proportions', r.shares, 'Mean', bartmachine.internal.reduce(r.shares, 1, true), 'Sd', std(r.shares, 0, 1), ...
                'Plot', struct('Kind', 'var_importance', 'num_replicates', call.NumReplicates));
end
