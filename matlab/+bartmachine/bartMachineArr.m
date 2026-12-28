function models = bartMachineArr(X, y, numModels, varargin)
%bartmachine.bartMachineArr R's bartMachineArr(bartMachine(X, y, ...), R = numModels): several models of the same data and options.
%   models = bartmachine.bartMachineArr(X, y, numModels, ...) is a cell array of numModels models: that of bartmachine.bartMachine(X, y, ...) and numModels - 1
%   more of the same data and options with other trees (the engine's replicates, whose seeds follow from 'Seed'), bit for bit as R's.
%   bartmachine.predictBartMachineArr averages their predictions as R's predict() of a bartMachineArr. The options are those of bartmachine.bartMachine, for
%   regressions and classifications of two classes; 'Progress' is called for the first model, then for the others.
%
%   See also bartmachine.predictBartMachineArr, bartmachine.bartMachine.
if nargin < 3 || isempty(numModels), numModels = 10; end
if ~isscalar(numModels) || numModels < 1 || numModels ~= fix(numModels)
    error('bartmachine:value', 'numModels must be an integer of at least 1');
end
if (isa(y, 'categorical') && isordinal(y) && numel(categories(y)) > 2) || bartmachine.internal.isMulticlass(y, varargin)
    error('bartmachine:value', 'an array of models is for regressions and classifications of two classes');
end
[columns, numbers, engine, ~, classes] = bartmachine.internal.problem(X, y, varargin, struct());
if isfield(engine, 'response_transform') && strcmp(engine.response_transform, 'log')
    error('bartmachine:value', 'an array of models is not for ResponseTransform: give the logarithm of y');
elseif isfield(engine, 'quantile')
    error('bartmachine:value', 'bartMachineArr() does not support quantile models');
end
if isfield(engine, 'nonparametric_errors') && engine.nonparametric_errors
    error('bartmachine:value', 'an array of models is not for NonparametricErrors');
end
models = {bartmachine.bartMachine(X, y, varargin{:})};
if numModels > 1
    ids = bartmachine.internal.bartmex('replicates', columns, numbers, engine, numModels - 1);
    for i = 1:numel(ids)
        models{end + 1} = bartmachine.BartModel(ids(i), classes); %#ok<AGROW>
    end
end
end
