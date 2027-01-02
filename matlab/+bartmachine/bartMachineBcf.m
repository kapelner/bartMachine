function model = bartMachineBcf(X, treatment, y, varargin)
%bartmachine.bartMachineBcf A Bayesian causal forest (Hahn, Murray and Carvalho 2020; R: bart_machine_bcf).
%   model = bartmachine.bartMachineBcf(X, treatment, y) models y = mu(x, propensity) + b(x) treatment + noise with a forest for mu and one, of fewer and shallower trees,
%   for the effect b. treatment is 0 or 1 per row, both present, and y numeric. It returns a
%   bartmachine.BcfModel. A covariate of numbers named propensity, as the column that the model adds, is called x_propensity in the trees, with a warning; new data keep the name.
%
%   Options: those of bartmachine.bartMachine for the forest of mu, with 200 trees, 500 iterations of burn-in and 1000 samples by default ('NumTrees', 'NumBurnIn',
%   'NumSamples'), 'NumThreads', 'Progress', 'Wait', and
%     'Propensity'      the propensity scores, one per row; by default a probit model of the treatment estimates them
%     'NumEffectTrees'  the trees of b (50)
%     'EffectAlpha', 'EffectBeta', 'EffectK'  their prior, as 'Alpha', 'Beta' and 'K' of the others (0.25, 3, 2)
%     'OverlapRule', 'OverlapCut', 'ExcludeFlagged', 'ConfLevel'  of the average effects, as in bartmachine.bartMachineCausal
%     'Impute'          true (the default): missing values of a covariate are imputed: each covariate that has some is predicted from the other covariates by a model of
%                       bartmachine.bartMachine of the rows that have it, a number by its posterior mean and a factor by its most probable level. Never from the treatment or
%                       the response, which would bias the effects. These models also impute new data. The uncertainty of the imputed values is not part of that of the
%                       effects. false: missing values are an error. The models are not in the file of bartMachineSave: a model read from it needs new data without missing
%                       values. (bartmachine.bartMachineCausal can also let the trees use the missing values: 'UseMissingData', true.)
%   'Verbose', true says that the propensity scores are estimated, if they are, as R.
%
%   Example:
%       model = bartmachine.bartMachineBcf(X, treatment, y, 'Seed', 1, 'NumChains', 4);
%       estimates(model), effects = bcfEffects(model, Xnew);
%
%   See also bartmachine.BcfModel, bartmachine.bartMachineCausal.
own = struct('Propensity', [], 'NumEffectTrees', [], 'EffectAlpha', [], 'EffectBeta', [], 'EffectK', [], 'OverlapRule', [], 'OverlapCut', [], ...
             'ExcludeFlagged', [], 'ConfLevel', [], 'Impute', [], 'Wait', true);
[columns, engine, call] = bartmachine.internal.wrapperProblem(X, varargin, own);
o = bartmachine.internal.wrapperOptions(call, struct('Propensity', 'propensity_scores', 'NumEffectTrees', 'num_effect_trees', 'EffectAlpha', 'effect_alpha', ...
                                                    'EffectBeta', 'effect_beta', 'EffectK', 'effect_k', 'OverlapCut', 'overlap_cut', ...
                                                    'ExcludeFlagged', 'exclude_flagged', 'ConfLevel', 'conf_level', 'Impute', 'impute'));
if ~isempty(call.OverlapRule), o.overlap_chisq = bartmachine.internal.choice(call.OverlapRule, {'sd', 'chisq'}, 'OverlapRule'); end
bartmachine.internal.waitOption(call);
if call.Verbose, bartmachine.internal.printText(bartmachine.internal.bartmex('bfit_messages', engine, o)); end
level = call.ConfLevel;
model = bartmachine.internal.newModel('bfit', @(id) bartmachine.BcfModel(id, level), call, columns, double(treatment(:)), double(y(:)), engine, o);
end
