function errors = regressionErrors(y, prediction)
%bartmachine.regressionErrors The errors of predictions, by the engine, with the bits of R's.
%   errors = bartmachine.regressionErrors(y, prediction) gives errors.L1_err (the sum of the absolute errors), errors.L2_err (the sum of their
%   squares), errors.rmse and errors.PseudoRsq (1 - L2 / the sum of squares of y around its mean), as R computes them for the fit of a model to its
%   training data and in k_fold_cv. For the out-of-fold predictions of bartmachine.crossValidate, e.g.:
%       cv = bartmachine.crossValidate(X, y, struct('K', [1 2 3 5]), 'Seed', 1);
%       for j = 1:numel(cv.Points), e(j) = bartmachine.regressionErrors(y, cv.Predictions(:, j)); end
%       rmse = [e.rmse];
%
%   See also bartmachine.classificationErrors, bartmachine.crossValidate.
v = bartmachine.internal.bartmex('regression_errors', double(y(:)), double(prediction(:)));
errors = struct('L1_err', v(1), 'L2_err', v(2), 'rmse', v(3), 'PseudoRsq', v(4));
end
