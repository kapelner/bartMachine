function call = ownOptions(arguments, defaults)
% The options of a method that takes none of the model's
[engine, call] = bartmachine.internal.parseOptions(arguments, defaults, {});
if ~isempty(fieldnames(engine)), bartmachine.internal.fail('the options of a model cannot be given here'); end
if isfield(call, 'NumThreads') && isempty(call.NumThreads), call.NumThreads = bartmachine.internal.defaultThreads(); end
end
