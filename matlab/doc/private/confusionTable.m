function out = confusionTable(counts, classes)
%CONFUSIONTABLE R's confusion matrix, from the counts of the engine (actual (rows) by predicted (columns), classes{1}, whose probabilities they
%   were, first): the counts, the error of each actual class ("model errors"), of each predicted class ("use errors") and of all, computed as R does.
out = zeros(3, 3);
out(1:2, 1:2) = counts;
out(1:2, 3) = [counts(1, 2); counts(2, 1)] ./ sum(counts, 2);
out(3, 1:2) = [counts(2, 1), counts(1, 2)] ./ sum(counts, 1);
out(3, 3) = (counts(1, 2) + counts(2, 1)) / sum(counts(:));
fprintf('%-12s %14s %14s %14s\n', '', ['predicted ' classes{1}], ['predicted ' classes{2}], 'model errors');
rowNames = {['actual ' classes{1}], ['actual ' classes{2}], 'use errors'};
for i = 1:3
    fprintf('%-12s %14.3f %14.3f %14.3f\n', rowNames{i}, out(i, :));
end
end
