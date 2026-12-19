function models = fitArray(X, y, numModels, varargin)
%bartmachine.fitArray R's bartMachineArr(bartMachine(X, y, ...), R = numModels): several models of the same data and options.
%   models = bartmachine.fitArray(X, y, numModels, ...) is a cell array of numModels models: that of bartmachine.fit(X, y, ...) and numModels - 1
%   more of the same data and options with other trees (the engine's replicates, whose seeds follow from 'Seed'), bit for bit as R's.
%   bartmachine.averagePrediction averages their predictions as R's predict() of a bartMachineArr. The options are those of bartmachine.fit, for
%   regressions and classifications of two classes; 'Progress' is called for the first model, then for the others.
%
%   See also bartmachine.averagePrediction, bartmachine.fit.
if nargin < 3 || isempty(numModels), numModels = 10; end
if ~isscalar(numModels) || numModels < 1 || numModels ~= fix(numModels)
    error('bartmachine:value', 'numModels must be an integer of at least 1');
end
first = bartmachine.fit(X, y, varargin{:});
if ~isa(first, 'bartmachine.BartMachine')
    error('bartmachine:value', 'an array of models is for regressions and classifications of two classes');
end
models = {first};
if numModels > 1
    [columns, numbers, engine, ~, classes] = bartmachine.internal.problem(X, y, varargin, struct());
    ids = bartmachine.internal.bartmex('replicates', columns, numbers, engine, numModels - 1);
    for i = 1:numel(ids)
        models{end + 1} = bartmachine.BartMachine(ids(i), classes); %#ok<AGROW>
    end
end
end
