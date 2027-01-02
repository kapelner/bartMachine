function result = varSelectionByPermute(X, y, varargin)
%bartmachine.varSelectionByPermute Chooses the features that matter, by permuting the response (Bleich et al. 2014).
%   result = bartmachine.varSelectionByPermute(X, y) compares how often each feature is split on with how often it is when the response is permuted.
%   result.Features are the features, result.InclusionProportions their average shares of the splits, and result.Local, result.GlobalMax and
%   result.GlobalSe the names of those chosen by the three rules, of which the first is the least strict and the second the strictest.
%   result.LocalCutoffs, result.GlobalMaxCutoff and result.GlobalSeCutoffs are what the share of a feature must exceed to be chosen by each rule.
%   bartmachine.plot(result) draws the shares with these cutoffs.
%
%   As in R, the models have one chain for a regression and one per thread for a classification, whatever 'NumChains' says, at most 250
%   iterations of burn-in and at least 100 samples; so the result for a classification depends on 'NumThreads', also with a seed.
%   The models always have uniform split probabilities, so 'Sparse' in 'Model' is ignored: the sparse prior piles the splits of every model,
%   null ones included, onto a few features, which raises the cutoffs until hardly anything is selected.
%
%   How much the rules find depends on the data, and not always in the expected direction. In the package's calibration study
%   (calibration/inference/var_selection_study.R, 50 data sets per setting) the local rule found all five useful features of Friedman's
%   function with 250 and with 500 records, but the global max rule found 95% of them with 250 records and 89% with 500: with more records the
%   weakest useful feature fell below the global cutoff more often. With small linear effects the global rules found 30-40% of the useful
%   features and in classification 40-65%, where the local rule found 60-90%. The error rates kept to Alpha in every setting. This is a
%   property of the procedures, not of their implementation (run with the models of the R package dbarts they found the same): the global
%   rules guard against any false selection, which costs power for weak effects, so the local rule is the one to use when weak effects matter.
%
%   Options:
%     'NumReplicates'    models whose shares are averaged (10)
%     'NumPermutations'  100; the level Alpha needs at least 1 / Alpha - 1
%     'NumTrees'         few trees make the features compete (20)
%     'Alpha'            the level (0.05)
%     'Model'            a cell of names and values with the options of the models, e.g. {'NumBurnIn', 500, 'Seed', 1}
%     'Classification', 'PositiveClass', 'NumThreads', 'Progress'  as in bartmachine.bartMachine
%     'Verbose'          true warns, as R does, when so few permutations cannot select anything at the level Alpha
%
%   An ordinal response is an ordinal categorical, or any y with its values from the lowest to the highest as 'Levels' in 'Model', where the options of
%   bartmachine.bartMachineOrdinal may be too. The selection is among the features of the trees (linear covariates and random intercepts are in every model), and as in R
%   the models then have a chain per thread, so the result depends on 'NumThreads'.
%
%   Not selected does not mean unimportant. The proportions sum to 1, so a few strong
%   features, which take most of the splits, push the others below their own proportions
%   under permuted responses, however much they matter; and every level of a factor is
%   judged by itself. To ask whether a column matters, use covImportanceTest.
%
%   See also bartmachine.varSelectionByPermuteCv, bartmachine.bartMachine, bartmachine.covImportanceTest.
own = struct('NumReplicates', 10, 'NumPermutations', 100, 'NumTrees', 20, 'Alpha', 0.05, 'Model', {{}}, 'Classification', [], 'PositiveClass', [], ...
             'NumThreads', [], 'Progress', [], 'Verbose', false);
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
if ordinal
    [r, features] = bartmachine.internal.ordinalCall('select_variables', columns, codes, engine, o, struct('num_replicates', call.NumReplicates, ...
                                                     'num_permutations', call.NumPermutations, 'num_trees', call.NumTrees, 'alpha', call.Alpha));
    % the engine counts the features from 0
    r.local = reshape(r.local, 1, []) + 1;
    r.global_max = reshape(r.global_max, 1, []) + 1;
    r.global_se = reshape(r.global_se, 1, []) + 1;
    r.local_cutoff = r.local_cutoff';
    r.global_se_cutoff = r.global_se_cutoff';
else
    r = bartmachine.internal.bartmex('select', columns, numbers, engine, call.NumReplicates, call.NumPermutations, call.NumTrees, call.Alpha);
    features = bartmachine.internal.utf8text(r.features);
end
r.features = features;
r.Kind = 'variable_selection';
result = struct('Features', {features}, 'InclusionProportions', r.inclusion', 'Local', {features(r.local)}, 'GlobalMax', {features(r.global_max)}, ...
                'GlobalSe', {features(r.global_se)}, 'LocalCutoffs', r.local_cutoff, 'GlobalMaxCutoff', r.global_max_cutoff, ...
                'GlobalSeCutoffs', r.global_se_cutoff, 'Plot', r);
end
