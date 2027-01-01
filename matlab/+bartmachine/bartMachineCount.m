function model = bartMachineCount(X, y, varargin)
%bartmachine.bartMachineCount Poisson and negative binomial regression of counts (R: bart_machine_count).
%   model = bartmachine.bartMachineCount(X, y) fits counts with log-linear BART (Murray 2021): the logarithm of the rate is a sum of trees, and the mean of a row is
%   its exposure times its rate. y has whole numbers, not negative and not all 0. It returns a bartmachine.WrapperModel of kind 'count'.
%
%   Options: those of bartmachine.bartMachine, but SampleK (true), NumWarmStart, DispersedStarts and those of the error variance (Q, Nu, SSqY, SigSqEst), which a
%     count model does not have; 'NumThreads', 'Progress', 'Wait', 'ConfLevel', and
%     'Family'           'poisson' (the default), or 'negative_binomial' for counts that vary more: the variance is mean + mean^2 / kappa
%     'Exposure'         a positive number per row, the time or the population that the counts are of; by default 1 each
%     'PriorSd'          the prior standard deviation of the logarithm of the rate; by default from the counts and K
%     'DispersionPrior'  negative binomial: [a b], kappa / (1 + kappa) ~ Beta(a, b); [5 3] by default
%
%   See also bartmachine.WrapperModel.
own = struct('Family', 'poisson', 'Exposure', [], 'PriorSd', [], 'DispersionPrior', [], 'ConfLevel', [], 'Wait', true);
[columns, engine, call] = bartmachine.internal.wrapperProblem(X, varargin, own);
family = char(call.Family);
if ~any(strcmp(family, {'poisson', 'negative_binomial'})), bartmachine.internal.fail('Family must be ''poisson'' or ''negative_binomial'''); end
if ~isempty(call.Exposure) && numel(call.Exposure) ~= numel(y), bartmachine.internal.fail('Exposure must have an element per row of the data'); end
if ~isempty(call.PriorSd) && ~all(call.PriorSd > 0), bartmachine.internal.fail('PriorSd must be a positive number'); end
w = bartmachine.internal.wrapperOptions(call, struct('Exposure', 'exposure', 'PriorSd', 'prior_sd', 'DispersionPrior', 'dispersion_prior', 'ConfLevel', 'conf_level'));
w.negative_binomial = double(strcmp(family, 'negative_binomial'));
model = bartmachine.internal.newModel('wfit_count', @(id) bartmachine.WrapperModel(id), call, columns, double(y(:)), engine, w);
end
