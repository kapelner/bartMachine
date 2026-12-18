function goOn = callProgress(f, share)
% Calls the progress function of the user for the MEX file. goOn is false only if the function returned false: one that returns nothing goes on.
% If the function fails, goOn is the message of its error, a text, which the MEX file raises when the engine has wound down.
try
    goOn = call(f, share);
catch problem
    goOn = problem.message;
    if isempty(goOn), goOn = 'an error without a message'; end
end
end

function goOn = call(f, share)
goOn = true;
outputs = 1;
try
    outputs = nargout(f);  % negative for anonymous functions and for varargout
catch
end
if outputs == 0
    f(share);
    return
end
try
    answer = f(share);
catch problem
    % an anonymous function around a call that gives no value, such as @(s) fprintf('%g\n', s)
    noValue = any(strcmp(problem.identifier, {'MATLAB:maxlhs', 'MATLAB:TooManyOutputs', 'Octave:undefined-function'})) || ...
              ~isempty(regexp(problem.message, 'too many outputs|Too many output arguments|value on the right hand side', 'once'));
    if ~noValue, rethrow(problem); end
    f(share);
    return
end
if islogical(answer) && isscalar(answer) && ~answer
    goOn = false;
end
end
