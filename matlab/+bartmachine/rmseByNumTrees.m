function result = rmseByNumTrees(X, y, treeCounts, varargin)
%bartmachine.rmseByNumTrees The error of regressions with several numbers of trees (R: rmse_by_num_trees).
%   result = bartmachine.rmseByNumTrees(X, y, treeCounts) builds models with each of the numbers of trees (by default [5 10 20 30 40 50 100 150 200])
%   and gives result.TreeCounts and result.Rmses, replicates x numbers of trees: the error on rows that were held out at random.
%   bartmachine.plot(result) draws the average error with its spread.
%
%   Options, besides those of bartmachine.bartMachine:
%     'NumReplicates'  4 by default
%     'InSample'       the error on the training data (false)
%     'HoldoutShare'   the share of the rows that is held out (0.3)
%
%   See also bartmachine.plot, bartmachine.kFoldCv.
if nargin < 3 || isempty(treeCounts), treeCounts = [5 10 20 30 40 50 100 150 200]; end
own = struct('NumReplicates', 4, 'InSample', false, 'HoldoutShare', 0.3);
[columns, numbers, engine, call] = bartmachine.internal.problem(X, y, [varargin, {'Classification', false}], own);
if isfield(engine, 'num_trees'), bartmachine.internal.fail('the numbers of trees are the third argument, not the option NumTrees'); end
rmses = bartmachine.internal.bartmex('rmse', columns, numbers, engine, double(treeCounts(:)'), call.NumReplicates, logical(call.InSample), call.HoldoutShare);
result = struct('TreeCounts', double(treeCounts(:)'), 'Rmses', rmses, 'InSample', logical(call.InSample), ...
                'Plot', struct('Kind', 'rmse_by_num_trees', 'num_replicates', call.NumReplicates));
end
