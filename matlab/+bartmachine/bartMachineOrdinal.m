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
[columns, codes, levels, engine, o, call] = bartmachine.internal.ordinalProblem(X, y, varargin, struct('PrintTreeIllustrations', false));
if call.Verbose, bartmachine.internal.printText(bartmachine.internal.bartmex('xfit_messages', columns, engine, o, true, '1', false)); end
model = bartmachine.ExtendedModel(bartmachine.internal.bartmex('xfit_ordinal', columns, codes, engine, o), levels);
if call.PrintTreeIllustrations, bartmachine.internal.illustrate(treeModel(model), call.Verbose); end
end
