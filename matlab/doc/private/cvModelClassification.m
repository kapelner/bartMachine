function [model, best, stats] = cvModelClassification(X, y, target)
%CVMODELCLASSIFICATION R's bartMachineCV for classification: the out-of-fold Brier score (5 folds from the seed 1, fold models with 4 chains, one
%   per core of R) of m in {50, 200} with k = 2, the start of k, which a classification draws along with the trees by default since 2.3.0 (so
%   R's bartMachineCV no longer varies it), in R's order, and the model of the best point, with 4 chains.
points = struct('NumTrees', {}, 'K', {});
for k = 2
    for m = [50 200]
        points(end + 1) = struct('NumTrees', m, 'K', k); %#ok<AGROW>
    end
end
cv = bartmachine.crossValidate(X, y, points, 'NumFolds', 5, 'Seed', 1, 'NumChains', 4, 'PositiveClass', target);
brier = zeros(1, numel(points));
for j = 1:numel(points)
    e = bartmachine.classificationErrors(strcmp(y(:), target), cv.Predictions(:, j));   % by the engine, as R's
    brier(j) = e.brier_score;
end
[~, b] = min(brier);
best = points(b);
[~, order] = sort(brier);
stats = [[points.K]', [points.NumTrees]', brier(:)];
stats = stats(order, :);
model = bartmachine.fit(X, y, 'K', best.K, 'NumTrees', best.NumTrees, 'Seed', 1, 'PositiveClass', target, 'NumThreads', 4);
end
