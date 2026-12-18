function result = selectVariables(X, y, varargin)
%bartmachine.selectVariables Chooses the features that matter, by permuting the response (Bleich et al. 2014).
%   result = bartmachine.selectVariables(X, y) compares how often each feature is split on with how often it is when the response is permuted.
%   result.Features are the features, result.InclusionProportions their average shares of the splits, and result.Local, result.GlobalMax and
%   result.GlobalSe the names of those chosen by the three rules, of which the first is the least strict and the second the strictest.
%   result.LocalCutoffs, result.GlobalMaxCutoff and result.GlobalSeCutoffs are what the share of a feature must exceed to be chosen by each rule.
%   bartmachine.plot(result) draws the shares with these cutoffs.
%
%   Options:
%     'NumReplicates'    models whose shares are averaged (10)
%     'NumPermutations'  100; the level Alpha needs at least 1 / Alpha - 1
%     'NumTrees'         few trees make the features compete (20)
%     'Alpha'            the level (0.05)
%     'Model'            a cell of names and values with the options of the models, e.g. {'NumBurnIn', 500, 'Seed', 1}
%     'Classification', 'PositiveClass', 'NumThreads', 'Progress'  as in bartmachine.fit
%
%   See also bartmachine.fit, bartmachine.permutationTest.
own = struct('NumReplicates', 10, 'NumPermutations', 100, 'NumTrees', 20, 'Alpha', 0.05, 'Model', {{}}, 'Classification', [], 'PositiveClass', [], ...
             'NumThreads', [], 'Progress', []);
[engine, call] = bartmachine.internal.parseOptions(varargin, own, {});
if ~isempty(fieldnames(engine)), bartmachine.internal.fail('the options of the models are given in ''Model'''); end
if ~iscell(call.Model), error('bartmachine:type', 'Model must be a cell of names and values'); end
shared = {'Classification', call.Classification, 'PositiveClass', call.PositiveClass, 'NumThreads', call.NumThreads, 'Progress', call.Progress};
[columns, numbers, engine] = bartmachine.internal.problem(X, y, [call.Model(:)', shared], struct());
r = bartmachine.internal.bartmex('select', columns, numbers, engine, call.NumReplicates, call.NumPermutations, call.NumTrees, call.Alpha);
features = bartmachine.internal.utf8text(r.features);
r.features = features;
r.Kind = 'variable_selection';
result = struct('Features', {features}, 'InclusionProportions', r.inclusion', 'Local', {features(r.local)}, 'GlobalMax', {features(r.global_max)}, ...
                'GlobalSe', {features(r.global_se)}, 'LocalCutoffs', r.local_cutoff, 'GlobalMaxCutoff', r.global_max_cutoff, ...
                'GlobalSeCutoffs', r.global_se_cutoff, 'Plot', r);
end
