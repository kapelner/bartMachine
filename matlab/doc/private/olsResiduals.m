function r = olsResiduals(model, X, y)
%OLSRESIDUALS The residuals of least squares of y on an intercept and the model's features, with a missing value replaced by the mean of its
%   column, as the engine computes them for the prior of sigma^2.
F = [ones(numel(y), 1), design(model, X)];
for j = 1:size(F, 2)
    missing = isnan(F(:, j));
    F(missing, j) = mean(F(~missing, j));
end
r = y(:) - F * (pinv(F) * y(:));
end
