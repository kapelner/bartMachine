function numbers = columnNumbers(which, names, what)
% The numbers (from 1) of columns given by number or by name
if nargin < 3, what = 'column'; end
if exist('isstring', 'builtin') && isstring(which), which = cellstr(which); end
if ischar(which), which = {which}; end
if iscellstr(which)
    [found, numbers] = ismember(which, names);
    if ~all(found), bartmachine.internal.fail('there is no %s "%s"', what, which{find(~found, 1)}); end
elseif isnumeric(which) && isreal(which) && all(which == floor(which) & which >= 1 & which <= numel(names))
    numbers = double(which);
else
    bartmachine.internal.fail('there is no such %s: give names, or numbers from 1 to %d', what, numel(names));
end
numbers = numbers(:)';
end
