function result = crossValidate(X, y, grid, varargin)
%bartmachine.crossValidate Out-of-fold predictions over a grid of hyperparameters.
%   result = bartmachine.crossValidate(X, y, grid) builds models for every combination of the values in grid, a struct with any of the fields K, Q,
%   Nu, Alpha and NumTrees, on all folds but one, and predicts the rows of that fold. result.Points is a struct array with the combinations, and
%   result.Predictions is rows x points, for a comparison by any loss:
%       cv = bartmachine.crossValidate(X, y, struct('K', [1 2 3 5]), 'Seed', 1);
%       for j = 1:numel(cv.Points), e(j) = bartmachine.regressionErrors(y, cv.Predictions(:, j)); end
%       rmse = [e.rmse];   % R's errors, by the engine
%
%   A struct array of more than one element is a list of points instead, each with the same fields, e.g. to pair Nu and Q as R's nu_q_cvs:
%       grid = struct('Nu', {3, 3, 10}, 'Q', {0.9, 0.99, 0.75});
%
%   Options, besides those of bartmachine.fit:
%     'NumFolds'  5 by default
%     'Folds'     the fold, 1, ..., NumFolds, of every row; by default at random
%
%   See also bartmachine.fit.
if nargin < 3 || isempty(grid), grid = struct(); end
if ~isstruct(grid) || isempty(grid), error('bartmachine:type', 'the grid must be a struct'); end
[columns, numbers, engine, call] = bartmachine.internal.problem(X, y, varargin, struct('NumFolds', 5, 'Folds', []));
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
predictions = bartmachine.internal.bartmex('cv', columns, numbers, engine, given, double(call.Folds(:)'), call.NumFolds);
result = struct('Points', {points}, 'Predictions', predictions);
end
