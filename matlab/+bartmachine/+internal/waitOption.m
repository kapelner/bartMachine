function wait = waitOption(call)
% The option 'Wait' of the functions that build a model (false: in the background), checked; call: their options as parseOptions gives them
wait = call.Wait;
if ~((islogical(wait) || isnumeric(wait)) && isscalar(wait) && (wait == 0 || wait == 1)), error('bartmachine:type', 'Wait must be true or false'); end
wait = logical(wait);
if ~wait && ~isempty(call.Progress)
    bartmachine.internal.fail('Progress is not called with ''Wait'', false: ask bartMachineProgress of the build instead');
end
end
