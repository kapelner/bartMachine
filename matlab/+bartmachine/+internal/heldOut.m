function e = heldOut(model, call, command, id, info, varargin)
% The held-out errors of R's summary() with new_data and new_y (call.NewData, call.NewY) as a struct, or [] without test data
e = [];
if isempty(call.NewData) && isempty(call.NewY), return, end
if isempty(call.NewData) || isempty(call.NewY), bartmachine.internal.fail('The held-out error needs both NewData and NewY.'); end
two = ~isa(model, 'bartmachine.MulticlassModel') && model.Classification;
if two && isempty(model.Classes)
    bartmachine.internal.fail('the file of the model has no labels of its classes: give them as ''Classes'' to bartMachineLoad or fromBytes');
end
if isempty(model.Classes)
    y = double(call.NewY(:));
else  % codes from 0; Classes(2) is the class whose probability is predicted
    y = bartmachine.internal.codesOf(call.NewY, model.Classes) - 1;
end
e = bartmachine.internal.bartmex(command, id, bartmachine.internal.newData(id, call.NewData, info, false), y, call.NumThreads, varargin{:});
bartmachine.internal.warnOfUnreliableMeans(e, numel(y));   % the RMSE is that of these means
end
