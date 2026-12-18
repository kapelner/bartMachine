function p = tTestP(e)
%TTESTP The two-sided p value of the one-sample t test of mean 0 (R's t.test), by the incomplete beta function.
n = numel(e);
t = mean(e) / (std(e) / sqrt(n));
df = n - 1;
p = betainc(df / (df + t ^ 2), df / 2, 0.5);
end
