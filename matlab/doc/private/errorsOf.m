function s = errorsOf(y, yHat)
%ERRORSOF The errors of predictions as R's k_fold_cv reports them: L1, L2, RMSE and pseudo R^2, by the engine (R's bits).
s = bartmachine.regressionErrors(y, yHat);
end
