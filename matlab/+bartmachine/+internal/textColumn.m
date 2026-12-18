function [values, more] = textColumn(v)
% A column of texts as a cellstr, with '' where the value is missing, and the further levels that a categorical declares. []: v is not texts.
more = {};
if iscellstr(v)
    values = v(:);
elseif ischar(v)
    values = cellstr(v);
elseif exist('isstring', 'builtin') && isstring(v)
    values = cellstr(v(:));
    values(ismissing(v(:))) = {''};
elseif exist('iscategorical', 'file') && iscategorical(v)
    values = cellstr(v(:));
    values(isundefined(v(:))) = {''};
    more = categories(v);
    more = more(:);
else
    values = [];
end
end
