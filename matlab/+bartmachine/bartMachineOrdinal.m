function model = bartMachineOrdinal(X, y, varargin)
%bartmachine.bartMachineOrdinal A model of an ordinal response (R: bartMachine with an ordered factor).
%   model = bartmachine.bartMachineOrdinal(X, y, 'Levels', levels) models y, a cellstr, string, categorical or numbers, whose values from the lowest to the highest are
%   levels (at least three, each of which occurs), by a latent variable that is cut at points drawn with the trees. An ordinal categorical has its levels
%   itself. It returns a bartmachine.ExtendedModel, whose predict gives the probability of every level.
%
%   Options: those of bartmachine.bartMachine, and
%     'OrdinalLink'  'probit' (the default), or 'cloglog' (cumulative complementary log-log), which takes neither of the next two
%     'LinearCovariates', 'RandomIntercepts', 'PrintTreeIllustrations'  as in bartmachine.bartMachineExtended
%
%   See also bartmachine.ExtendedModel, bartmachine.bartMachineExtended, bartmachine.bartMachineMulticlass.
own = struct('Levels', [], 'OrdinalLink', [], 'LinearCovariates', [], 'RandomIntercepts', [], 'PrintTreeIllustrations', false);
[columns, engine, call] = bartmachine.internal.wrapperProblem(X, varargin, own);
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
if call.Verbose, bartmachine.internal.printText(bartmachine.internal.bartmex('xfit_messages', columns, engine, o, true, '1', false)); end
model = bartmachine.ExtendedModel(bartmachine.internal.bartmex('xfit_ordinal', columns, double(codes(:)) - 1, engine, o), levels);
if call.PrintTreeIllustrations, bartmachine.internal.illustrate(treeModel(model), call.Verbose); end
end
