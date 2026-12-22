function result = interactionInvestigator(X, y, varargin)
%bartmachine.interactionInvestigator How often pairs of features interact (R: interaction_investigator).
%   result = bartmachine.interactionInvestigator(X, y) builds several models of the data and counts how often two features are split on in the same tree,
%   one below the other. result.Mean and result.Sd are features x features: the average count over the models and its standard deviation in the
%   upper triangle, NaN elsewhere. bartmachine.plot(result) draws the pairs that interact most.
%
%   Options, besides those of bartmachine.bartMachine:
%     'NumReplicates'  the number of models (5)
%   'NumTrees' is 20 by default here.
%
%   See also bartmachine.plot, bartmachine.investigateVarImportance.
[columns, numbers, engine, call] = bartmachine.internal.problem(X, y, [{'NumTrees', 20}, varargin], struct('NumReplicates', 5));
if call.NumReplicates < 2, bartmachine.internal.fail('NumReplicates must be at least 2'); end
r = bartmachine.internal.bartmex('interactions', columns, numbers, engine, call.NumReplicates);
result = struct('Features', {bartmachine.internal.utf8text(r.features)}, 'Mean', r.mean, 'Sd', r.sd, ...
                'Plot', struct('Kind', 'interactions', 'num_replicates', call.NumReplicates));
end
