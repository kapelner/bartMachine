function [columns, count, rows, call] = diagnosticsCall(arguments, info)
% The arguments of convergenceDiagnostics as the MEX file takes them: the training data ([]: none), how many rows, the rows given, the options
X = [];
if ~isempty(arguments) && ~(ischar(arguments{1}) || (exist('isstring', 'builtin') && isstring(arguments{1})))
    X = arguments{1};
    arguments = arguments(2:end);
end
call = bartmachine.internal.ownOptions(arguments, struct('NumRows', [], 'Rows', [], 'RhatThreshold', 1.01, 'GewekeFrac1', 0.1, ...
                                                        'GewekeFrac2', 0.5, 'GewekeZThreshold', 1.96, 'NumThreads', []));
rows = zeros(1, 0);
if ~isempty(call.Rows)
    if ~(isnumeric(call.Rows) && isreal(call.Rows)), error('bartmachine:type', 'Rows must be row numbers'); end
    rows = double(call.Rows(:))';
    count = numel(rows);
elseif isempty(call.NumRows)
    count = 50 * ~isempty(X);
else
    count = double(call.NumRows);
end
columns = [];
if ~isempty(X)
    columns = bartmachine.internal.toColumns(X, info);
elseif count > 0
    error('bartmachine:invalid', 'checking f(x) needs the training data X (or ''NumRows'', 0)');
end
end
