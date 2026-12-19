function summarizeRegression(model, X, y, line)
%SUMMARIZEREGRESSION What R's print of a model shows: the estimate of sigma^2 by least squares that sets its prior, the average of the draws of
%   sigma^2, their split R-hat, the errors in sample, and two tests of the residuals.
e = y - model.predict(X);
c = model.convergence();
record = model.samplerRecord();
errors = bartmachine.regressionErrors(y, model.predict(X));   % L1, L2, RMSE and pseudo R^2, by the engine as R's
sigSqEst = var(olsResiduals(model, X, y));
sigsqMean = bartmachine.internal.reduce(model.sigsqs(), 1, true);   % by the engine, which adds in R's order: the same bits as R's
% The Shapiro-Wilk test: the toolbox has no function for it, but the QQ plot of the residuals has its p value in its title (to 3 decimals)
[fig, ax] = model.plotErrorAssumptions(X, y);
heading = get(get(ax(1), 'Title'), 'String');
if iscell(heading), heading = strjoin(heading(:)', ' '); end
close(fig);
shapiro = str2double(regexp(heading, 'residuals: ([0-9.eE-]+)', 'tokens', 'once'));
fprintf('bartmachine for regression: n = %d, p = %d, %d trees, %d chains, %d burn-in and %d posterior samples\n', numel(y), ...
        numel(model.Features), model.NumTrees, record.NumChains, record.NumBurnIn, model.NumSamples);
fprintf('sigsq est for y beforehand: %.3f\n', sigSqEst);
fprintf('avg sigsq estimate after burn-in: %.5f\n', sigsqMean);
fprintf('split R-hat for sigsq: %.3f\n', c.Rhat);
fprintf('in-sample statistics: L1 = %.2f, L2 = %.2f, rmse = %.2f, Pseudo-Rsq = %.4f\n', errors.L1_err, errors.L2_err, errors.rmse, ...
        errors.PseudoRsq);
fprintf('p-val for shapiro-wilk test of normality of residuals: %.3f (from the title of the QQ plot)\n', shapiro);
fprintf('p-val for zero-mean noise: %.5f\n', tTestP(e));
check(line, 'sig_sq_est', sigSqEst); check(line, 'sigsq', sigsqMean); check(line, 'rhat', c.Rhat);
check(line, 'L1', errors.L1_err); check(line, 'L2', errors.L2_err); check(line, 'rmse', errors.rmse);
check(line, 'rsq', errors.PseudoRsq); check(line, 'shapiro3', shapiro); check(line, 'ttest', tTestP(e));
end
