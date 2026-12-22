function code = choice(given, names, what)
% The code (from 0) of one of several names, as the engine numbers them
if exist('isstring', 'builtin') && isstring(given), given = char(given); end
code = [];
if ischar(given), code = find(strcmpi(given, names), 1) - 1; end
if isempty(code), bartmachine.internal.fail('%s must be one of %s', what, strjoin(names, ', ')); end
end
