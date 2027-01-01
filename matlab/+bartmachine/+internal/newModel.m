function model = newModel(command, make, call, varargin)
% The model that the command of the MEX file fits to the data and options varargin, or with 'Wait', false the bartmachine.BartMachineBuild of it.
% make: makes the model of the number that the MEX file gives. With the engine's warning if a covariate has the name of a column that the model adds, and so another one in the trees
if bartmachine.internal.waitOption(call)
    model = warned(make, bartmachine.internal.bartmex(command, varargin{:}));
else
    model = bartmachine.BartMachineBuild(bartmachine.internal.bartmex(['k' command], varargin{:}), @(id, extended) warned(make, id));
end
end

function model = warned(make, id)
model = make(id);
bartmachine.internal.warnText('bartmachine:renamed', bartmachine.internal.bartmex('fit_warning', id));
end
