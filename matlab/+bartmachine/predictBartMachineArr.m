function mean = predictBartMachineArr(models, X, varargin)
%bartmachine.predictBartMachineArr The average of the predictions of several models, by the engine (R's predict() of a bartMachineArr).
%   mean = bartmachine.predictBartMachineArr(models, X) for a cell array (or an array) of bartmachine.BartModel models gives, at each row of X, the
%   average of their posterior means: of the response or, for classification, of the probability of Classes(2). The models must have the same
%   columns (as models of the same data do) and be all regressions or all classifications. predictBartMachineArr(..., 'NumThreads', n) uses n threads,
%   and 'Verbose', true warns of unknown features of X as predict does.
%
%   See also bartmachine.BartModel.
if ~iscell(models), models = num2cell(models); end
if isempty(models) || ~all(cellfun(@(m) isa(m, 'bartmachine.BartModel'), models))
    error('bartmachine:type', 'give one or more models (bartmachine.BartModel)');
end
call = bartmachine.internal.ownOptions(varargin, struct('NumThreads', [], 'Verbose', false));
ids = cellfun(@(m) m.Id, models);
first = models{1};
mean = bartmachine.internal.bartmex('average', ids, bartmachine.internal.newData(first.Id, X, first.Info, call.Verbose), call.NumThreads);
end
