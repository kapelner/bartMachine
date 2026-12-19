function summarizeClassification(model, X, y, line, threshold)
%SUMMARIZECLASSIFICATION What R's print of a classification model shows: the split R-hat of the number of leaves and the confusion matrix in
%   sample, with the class Classes(2) predicted where its probability is above the threshold.
if nargin < 5, threshold = 0.5; end
c = model.convergence();
fprintf('bartmachine for classification: n = %d, p = %d, %d trees\n', numel(y), numel(model.Features), model.NumTrees);
fprintf('split R-hat for num leaves: %.3f\n\n', c.Rhat);
errors = bartmachine.classificationErrors(strcmp(y, model.Classes{2}), model.predict(X), threshold);   % by the engine, as R's
confusion = confusionTable(errors.counts, {model.Classes{2}, model.Classes{1}});
check(line, 'rhat', c.Rhat);
check(line, 'table', reshape(confusion', 1, []));
end
