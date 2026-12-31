function code = lossCode(given, ordinal)
% The engine's number of a loss; the engine refuses rmse and log_density for classes
all = {'brier', 'log', 'misclassification', 'rps', 'rmse', 'log_density'};
names = all([1 2 3 5 6]);
if ordinal, names = all(1:4); end
code = find(strcmp(names{bartmachine.internal.choice(given, names, 'LossFunction') + 1}, all)) - 1;
end
