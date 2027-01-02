function g = glanceOf(s)
% R's glance() of the values that summaryValues gives; NaN where they are not known
g = struct('pred_type', s.pred_type, 'nobs', s.n, 'num_predictors', s.p, 'num_trees', s.num_trees, 'num_samples', s.num_samples, 'num_chains', s.num_chains);
g.rhat = valueOf(s, 'rhat');
if strcmp(s.pred_type, 'regression')
    g.sigma = sqrt(valueOf(s, 'sigsq_mean'));
    g.rmse = valueOf(s, 'rmse');
    g.r_squared = valueOf(s, 'PseudoRsq');
    if isfield(s, 'quantile')   % sigma would be that of the working errors
        g.sigma = NaN;
        g.quantile = s.quantile;
        g.check_loss = valueOf(s, 'check_loss');
        g.pseudo_r1 = valueOf(s, 'PseudoR1');
    end
    if isfield(s, 'noise_sd_min')   % of a heteroskedastic model, whose sigma is NaN
        g.noise_sd_min = s.noise_sd_min;
        g.noise_sd_median = s.noise_sd_median;
        g.noise_sd_max = s.noise_sd_max;
    end
else
    g.misclassification_error = valueOf(s, 'misclassification_error');
end
end

function v = valueOf(s, name)
v = NaN;
if isfield(s, name), v = s.(name); end
end
