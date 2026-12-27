function g = glanceOf(s)
% R's glance() of the values that summaryValues gives; NaN where they are not known
g = struct('pred_type', s.pred_type, 'nobs', s.n, 'num_predictors', s.p, 'num_trees', s.num_trees, 'num_samples', s.num_samples, 'num_chains', s.num_chains);
g.rhat = valueOf(s, 'rhat');
if strcmp(s.pred_type, 'regression')
    g.sigma = sqrt(valueOf(s, 'sigsq_mean'));
    g.rmse = valueOf(s, 'rmse');
    g.r_squared = valueOf(s, 'PseudoRsq');
else
    g.misclassification_error = valueOf(s, 'misclassification_error');
end
end

function v = valueOf(s, name)
v = NaN;
if isfield(s, name), v = s.(name); end
end
