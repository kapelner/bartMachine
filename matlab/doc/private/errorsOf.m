function s = errorsOf(y, yHat)
%ERRORSOF The errors of predictions as R's k_fold_cv reports them.
e = y(:) - yHat(:);
L2 = sum(e .^ 2);
s = struct('L1_err', sum(abs(e)), 'L2_err', L2, 'rmse', sqrt(L2 / numel(e)), 'PseudoRsq', 1 - L2 / sum((y - mean(y)) .^ 2));
end
