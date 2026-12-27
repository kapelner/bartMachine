function [values, more] = textColumn(v)
% A column of texts as a cellstr, with '' where the value is missing, and the further levels that a categorical declares. []: v is not texts.
more = {};
% isa and not exist('iscategorical', 'file'): that is false in R2023b, where the function is built in, and Octave has no such classes
if iscellstr(v)
    values = v(:);
elseif ischar(v)
    values = cellstr(v);
elseif isa(v, 'string')
    values = cellstr(v(:));
    values(ismissing(v(:))) = {''};
elseif isa(v, 'categorical')
    values = cellstr(v(:));
    values(isundefined(v(:))) = {''};
    more = categories(v);
    more = more(:);
else
    values = [];
end
end
