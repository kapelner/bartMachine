function model = bartMachineCausal(X, treatment, y, varargin)
%bartmachine.bartMachineCausal Causal effects of a binary treatment (Hill 2011; R: bart_machine_causal).
%   model = bartmachine.bartMachineCausal(X, treatment, y) fits a BART model of y given the covariates X and the treatment (0 or 1 per row, both present) and,
%   by default, a probit model of the propensity score. X is as for bartmachine.bartMachine. It returns a bartmachine.WrapperModel of kind 'causal'.
%
%   bartmachine.bartMachineCausal(..., Name, Value) takes every option of bartmachine.bartMachine (for every forest; not FactorOrders; Sparse is off here unless it is given), 'NumThreads', 'Progress', 'Wait', and:
%     'Binary'          y is 0/1 and the effects are differences of P(y = 1)
%     'Propensity'      true (the default): estimate it; false: none; or the propensity scores of the rows
%     'OverlapRule'     'sd' (the default) or 'chisq' (Hill and Su 2013)
%     'OverlapCut'      the cut of that rule; by default 1 for sd and 0.05 for chisq
%     'ExcludeFlagged'  leave the units without overlap out of the averages
%     'EventLevel'      for display: the level of a binary response coded 1
%     'ConfLevel'       of the intervals at fitting time (R's conf_level; 0.95)
%     'AddedWeights'    with CovPriorVec, the weights of the columns the model adds: treatment (and propensity_score)
%     'SparseCovariatesOnly'  the sparse prior for the covariates, in both models, but not for the treatment and the propensity score, which have the fixed share 1 / (number of covariates + 2) of the splits each.
%                       For observational studies with a numeric response and many covariates of which few are expected to matter; false by default. It cannot be combined with 'Sparse', false or 'AddedWeights'
%   The groups of 'InteractionConstraints' may name the columns the model adds ('treatment', 'propensity_score'), or number them after the
%   covariates; an added column that no group names interacts with every column.
%   A covariate of numbers with the name of a column that the model adds ('treatment', 'propensity_score'; 'time', 'num_previous' and 'time_since' of the models of survival,
%   competing risks and recurrent events) is called x_<name> in the trees, with a warning. New data keep the name; the groups name the covariate by it, and the added column by its number.
%   Empty values keep the engine's defaults.
%
%   See also bartmachine.WrapperModel, bartmachine.bartMachine.
own = struct('Binary', [], 'Propensity', [], 'OverlapRule', [], 'OverlapCut', [], 'ExcludeFlagged', [], 'EventLevel', [], 'ConfLevel', [], 'AddedWeights', [], ...
             'SparseCovariatesOnly', [], 'Wait', true);
% the columns the model adds, which InteractionConstraints may name: no propensity_score with 'Propensity', false
added = {'treatment', 'propensity_score'};
for i = 1:2:numel(varargin) - 1
    if ischar(varargin{i}) && strcmpi(varargin{i}, 'Propensity') && isequal(varargin{i + 1}, false), added = {'treatment'}; end
end
[columns, engine, call] = bartmachine.internal.wrapperProblem(X, varargin, own, added);
w = bartmachine.internal.wrapperOptions(call, struct('Binary', 'binary', 'OverlapCut', 'overlap_cut', 'ExcludeFlagged', 'exclude_flagged', ...
                                                    'EventLevel', 'event_level', 'ConfLevel', 'conf_level', 'AddedWeights', 'added_weights', ...
                                                    'SparseCovariatesOnly', 'sparse_covariates_only'));
if ~isempty(call.OverlapRule)
    rule = char(call.OverlapRule);
    if ~any(strcmp(rule, {'sd', 'chisq'})), bartmachine.internal.fail('OverlapRule must be ''sd'' or ''chisq'''); end
    w.overlap_chisq = strcmp(rule, 'chisq');
end
p = call.Propensity;
if islogical(p) && isscalar(p)
    w.propensity = double(p);
elseif ~isempty(p)
    w.propensity = 2;
    w.propensity_scores = double(p(:))';
end
model = bartmachine.internal.newModel('wfit_causal', @(id) bartmachine.WrapperModel(id), call, columns, double(treatment(:)), double(y(:)), engine, w);
end
