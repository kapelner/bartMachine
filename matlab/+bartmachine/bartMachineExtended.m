function model = bartMachineExtended(X, y, varargin)
%bartmachine.bartMachineExtended A model whose sampler does more than the trees (R: bartMachine with linear_covariates, random_intercepts, censored, ...).
%   model = bartmachine.bartMachineExtended(X, y, ...) is a regression or, for y of two classes, a classification, as bartmachine.bartMachine makes, with at least one of the
%   parts below, which can be combined; censoring and heteroskedastic noise need a regression. It returns a bartmachine.ExtendedModel.
%     'LinearCovariates'  names of columns of numbers that enter linearly; the trees do not split on them
%     'RandomIntercepts'  the name of a factor whose levels are groups, each with an intercept of its own; the trees do not split on it either
%     'Censored'          true for each row whose response is known only to be more than y (right censored), or
%     'YUpper'            the response of a row lies between y and YUpper (equal: observed exactly; Inf: right censored)
%     'Heteroskedastic'   true: the standard deviation of the noise depends on the predictors, by a forest of 'NumVarianceTrees' (50) trees
%     'VariancePriorSd'   how much that standard deviation, s(x), may vary a priori: the prior standard deviation of log s(x)^2, from 0.01 to 10 (1.5).
%                         With a probability of about 95% s(x) is a priori within a factor of exp(VariancePriorSd) of the prior estimate of
%                         sigma: 4.5 for 1.5, 2.1 for 0.75. Heteroskedastic models only
%     'ProbRuleClass'     classification: the cut-off of the confusion matrix of the summary (0.5)
%   or 'ResponseTransform', 'log', a model of log(y), which combines with all but censoring, or 'Quantile', a model of that quantile
%   of y, which combines with linear covariates and random intercepts,
%   or 'NonparametricErrors', true (with 'ErrorPrior'), which combines with 'LinearCovariates' only,
%   and the options of bartmachine.bartMachine; 'Verbose', true prints what R prints before the sampler starts, and
%   'PrintTreeIllustrations', true draws the trees of f(x), without the other parts of the model, as there. 'Wait', false returns a bartmachine.BartMachineBuild at once.
%
%   Example: an accelerated failure time model, of the logarithm of times that are right censored where event is 0:
%       model = bartmachine.bartMachineExtended(X, log(time), 'Censored', event == 0, 'Seed', 1);
%       curves = bartMachineAftSurvival(model, Xnew, [1 2 5]);
%
%   See also bartmachine.ExtendedModel, bartmachine.bartMachineOrdinal, bartmachine.bartMachine.
own = struct('LinearCovariates', [], 'RandomIntercepts', [], 'Censored', [], 'YUpper', [], 'Heteroskedastic', [], 'NumVarianceTrees', [], 'VariancePriorSd', [], 'ProbRuleClass', [], ...
             'PrintTreeIllustrations', false, 'Wait', true);
[columns, numbers, engine, call, classes] = bartmachine.internal.problem(X, y, varargin, own);
wait = bartmachine.internal.waitOption(call);
o = bartmachine.internal.extendedOptions(call);
if ~isempty(call.Censored)
    if ~isempty(call.YUpper), bartmachine.internal.fail('give Censored or YUpper, not both'); end
    censored = call.Censored(:);
    if numel(censored) ~= numel(numbers), bartmachine.internal.fail('Censored must have an element per row of the data'); end
    if ~all(censored == 0 | censored == 1), error('bartmachine:type', 'Censored must be true or false per row'); end
    o.y_upper = numbers;
    o.y_upper(censored == 1) = Inf;
elseif ~isempty(call.YUpper)
    o.y_upper = double(call.YUpper(:));
end
names = struct('Heteroskedastic', 'heteroskedastic', 'NumVarianceTrees', 'num_variance_trees', 'VariancePriorSd', 'variance_prior_sd', ...
               'ProbRuleClass', 'prob_rule');
keys = fieldnames(names);
for i = 1:numel(keys)
    if ~isempty(call.(keys{i})), o.(names.(keys{i})) = double(call.(keys{i})); end
end
if ~isempty(classes), o.labels = {bartmachine.internal.labelText(classes(2)), bartmachine.internal.labelText(classes(1))}; end  % that coded 1 first
if call.Verbose
    target = '1';
    if ~isempty(classes), target = o.labels{1}; end
    whole = isempty(classes) && isinteger(y) && ~(isfield(engine, 'response_transform') && strcmp(engine.response_transform, 'log'));
    bartmachine.internal.printText(bartmachine.internal.bartmex('xfit_messages', columns, engine, o, false, target, whole));
end
if wait
    model = bartmachine.internal.completeModel(true, bartmachine.internal.bartmex('xfit', columns, numbers, engine, o), classes, call);
else
    model = bartmachine.BartMachineBuild(bartmachine.internal.bartmex('kxfit', columns, numbers, engine, o), true, classes, call);
end
end
