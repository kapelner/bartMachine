function errors = classificationErrors(y, prob, probRule)
%bartmachine.classificationErrors The errors of the probabilities of a class, by the engine, with the bits of R's.
%   errors = bartmachine.classificationErrors(y, prob) for y true (or 1) where the row is of the class whose probability prob is and false (0)
%   otherwise gives errors.counts (2 x 2, actual by predicted, that class first), errors.misclassification_error (the share), errors.brier_score and
%   errors.log_loss, as R computes them for the confusion matrix of a model and in k_fold_cv. The class is predicted where its probability is above
%   probRule (R's prob_rule_class; 0.5 if not given).
%
%   See also bartmachine.regressionErrors, bartmachine.crossValidate.
if nargin < 3, probRule = 0.5; end
actual = double(y(:));
if ~all(actual == 0 | actual == 1)
    error('bartmachine:value', 'y must be true (or 1) for the class of the probabilities and false (or 0) otherwise');
end
[v, counts] = bartmachine.internal.bartmex('classification_errors', actual, double(prob(:)), double(probRule));
errors = struct('counts', counts, 'misclassification_error', v(1), 'brier_score', v(2), 'log_loss', v(3));
end
