function out = confusionTable(y, labels, classes)
%CONFUSIONTABLE R's confusion matrix: counts of actual (rows) by predicted (columns) classes, the error of each actual class ("model errors"),
%   of each predicted class ("use errors") and of all.
counts = zeros(2, 2);
for a = 1:2
    for b = 1:2
        counts(a, b) = sum(strcmp(y, classes{a}) & strcmp(labels, classes{b}));
    end
end
out = zeros(3, 3);
out(1:2, 1:2) = counts;
out(1:2, 3) = 1 - diag(counts) ./ sum(counts, 2);
out(3, 1:2) = 1 - diag(counts)' ./ sum(counts, 1);
out(3, 3) = 1 - trace(counts) / sum(counts(:));
fprintf('%-12s %14s %14s %14s\n', '', ['predicted ' classes{1}], ['predicted ' classes{2}], 'model errors');
rowNames = {['actual ' classes{1}], ['actual ' classes{2}], 'use errors'};
for i = 1:3
    fprintf('%-12s %14.3f %14.3f %14.3f\n', rowNames{i}, out(i, :));
end
end
