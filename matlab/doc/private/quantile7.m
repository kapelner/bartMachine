function q = quantile7(x, p)
%QUANTILE7 Quantiles as R's quantile() and NumPy's computes them by default (type 7), without missing values.
x = sort(x(~isnan(x(:))));
x = x(:);
h = (numel(x) - 1) * p(:)' + 1;
low = floor(h);
high = min(low + 1, numel(x));
q = x(low)' + (h - low) .* (x(high)' - x(low)');
end
