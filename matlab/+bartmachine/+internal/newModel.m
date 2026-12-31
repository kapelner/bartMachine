function model = newModel(command, make, call, varargin)
% The model that the command of the MEX file fits to the data and options varargin, or with 'Wait', false the bartmachine.BartMachineBuild of it.
% make: makes the model of the number that the MEX file gives
if bartmachine.internal.waitOption(call)
    model = make(bartmachine.internal.bartmex(command, varargin{:}));
else
    model = bartmachine.BartMachineBuild(bartmachine.internal.bartmex(['k' command], varargin{:}), @(id, extended) make(id));
end
end
