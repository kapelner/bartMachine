function [columns, codes, levels, engine, o, call] = ordinalProblem(X, y, arguments, own)
% What the functions for an ordinal response share: the data, the level of every row (from 0), the levels from the lowest, the options of the engine and those of the other
% parts of the model (o), as the MEX file takes them. own: the calling function's options, a struct with their names and defaults.
names = {'Levels', 'OrdinalLink', 'LinearCovariates', 'RandomIntercepts'};
for i = 1:numel(names), own.(names{i}) = []; end
[columns, engine, call] = bartmachine.internal.wrapperProblem(X, arguments, own);
levels = call.Levels;
if isempty(levels) && isa(y, 'categorical') && isordinal(y), levels = categories(y); end
if isempty(levels), bartmachine.internal.fail('give the values of the response from the lowest to the highest as ''Levels'''); end
if ischar(levels) || isa(levels, 'string') || isa(levels, 'categorical'), levels = cellstr(levels); end
[texts, ~] = bartmachine.internal.textColumn(y);
if iscell(texts) ~= iscell(levels), error('bartmachine:type', 'the response and Levels must be both texts or both numbers'); end
if ~iscell(texts), texts = double(y(:)); levels = double(levels); end
levels = reshape(levels, 1, []);
if numel(unique(levels)) ~= numel(levels), bartmachine.internal.fail('the levels must be different'); end
[found, codes] = ismember(texts, levels);
if ~all(found), bartmachine.internal.fail('a value of the response is not one of the levels, or is missing'); end
o = bartmachine.internal.extendedOptions(call);
if ~isempty(call.OrdinalLink), o.ordinal_link = bartmachine.internal.choice(call.OrdinalLink, {'probit', 'cloglog'}, 'OrdinalLink'); end
o.labels = levels;
if ~iscell(levels), o.labels = arrayfun(@bartmachine.internal.labelText, levels, 'UniformOutput', false); end
codes = double(codes(:)) - 1;
end
