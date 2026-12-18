function expectError(call, pattern, id)
%EXPECTERROR Fails unless the call fails with a message that matches the pattern and, if given, with the identifier.
try
    call();
catch problem
    assert(~isempty(regexp(problem.message, pattern, 'once')), 'the error "%s" does not match "%s"', problem.message, pattern);
    if nargin > 2
        assert(strcmp(problem.identifier, id), 'the error "%s" has the identifier %s and not %s', problem.message, problem.identifier, id);
    end
    return
end
error('bartmachine:tests', 'no error, but one that matches "%s" was expected', pattern);
end
