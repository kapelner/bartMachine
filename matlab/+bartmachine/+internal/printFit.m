function printFit(columns, numbers, engine, classes, isInteger)
% Prints what R prints before it builds a regression or a classification of two classes, of the data, the response and the options as the MEX file
% takes them. The target level is the class whose probability is predicted.
target = '1';
if ~isempty(classes), target = bartmachine.internal.labelText(classes(2)); end
bartmachine.internal.printText(bartmachine.internal.bartmex('fit_messages', columns, numbers, engine, target, isInteger));
end
