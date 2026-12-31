function [model, best, stats] = cvModel(X, y, alphaCvs)
%CVMODEL R's bartMachineCV for regression: the out-of-fold RMSE (5 folds from the seed 1, fold models with one chain) of every point of R's
%   grid, in R's order (the number of trees varying fastest, then the pairs of nu and q, k, alpha), and the model of the best point, with 4 chains.
if nargin < 3, alphaCvs = 0.95; end
nuQ = [3 0.9; 3 0.99; 10 0.75];
points = struct('NumTrees', {}, 'Nu', {}, 'Q', {}, 'K', {}, 'Alpha', {});
for alpha = alphaCvs
    for k = [2 3 5]
        for i = 1:size(nuQ, 1)
            for m = [50 200]
                points(end + 1) = struct('NumTrees', m, 'Nu', nuQ(i, 1), 'Q', nuQ(i, 2), 'K', k, 'Alpha', alpha); %#ok<AGROW>
            end
        end
    end
end
cv = bartmachine.kFoldCv(X, y, points, 'KFolds', 5, 'Seed', 1, 'NumChains', 1);
rmse = zeros(1, numel(points));
for j = 1:numel(points)
    e = bartmachine.regressionErrors(y, cv.Predictions(:, j));   % by the engine, as R's
    rmse(j) = e.rmse;
end
[~, b] = min(rmse);
best = points(b);
stats = [[points.K]', [points.Nu]', [points.Q]', [points.NumTrees]', [points.Alpha]', rmse(:)];
[~, order] = sort(rmse);
stats = stats(order, :);
model = bartmachine.bartMachine(X, y, 'K', best.K, 'Nu', best.Nu, 'Q', best.Q, 'NumTrees', best.NumTrees, 'Alpha', best.Alpha, 'Seed', 1, 'NumThreads', 4);
end
