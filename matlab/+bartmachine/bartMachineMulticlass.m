function model = bartMachineMulticlass(X, y, varargin)
%bartmachine.bartMachineMulticlass A model of three or more classes (R: bartMachine with a factor of more than two levels).
%   model = bartmachine.bartMachineMulticlass(X, y) takes the class of every row in y (a cellstr, string, categorical or numbers, three or more different
%   ones, sorted: texts by their bytes, numbers by value) and returns a bartmachine.MulticlassModel. bartmachine.bartMachine calls it when y has more than
%   two classes.
%
%   Options: those of bartmachine.bartMachine (for every forest), 'NumThreads', 'Progress', 'Wait', 'Verbose' (prints what R prints when it starts), and
%     'MulticlassMethod'  'probit_independent' (the default, as R's): a probit BART model per class, normalized; 'sequential': binary models of one
%                       class against the rest, one after the other; 'probit': the multinomial probit with correlated utilities;
%                       'logit': multinomial logistic regression (Murray 2021), without SampleK, NumWarmStart and DispersedStarts
%     'ClassOrder'      sequential: the classes in the order of the binary models (all, or all but the last)
%     'ReferenceClass'  probit: the class whose utility is 0 (by default the last)
%     'GammaVariance', 'PhiDf', 'PhiScale'  probit: the prior of the covariance of the utilities
%     'NumMc'           probit: the normal vectors that simulate the probabilities of a prediction
%
%   See also bartmachine.MulticlassModel, bartmachine.bartMachine.
[columns, codes, texts, labels, engine, m, call] = bartmachine.internal.multiclassProblem(X, y, varargin, struct('PrintTreeIllustrations', false, 'Wait', true));
if call.PrintTreeIllustrations, bartmachine.internal.fail('PrintTreeIllustrations is not available for models of three or more classes'); end
bartmachine.internal.waitOption(call);
if call.Verbose, bartmachine.internal.printText(bartmachine.internal.bartmex('mfit_messages', numel(labels), m)); end
model = bartmachine.internal.newModel('mfit', @(id) bartmachine.MulticlassModel(id, labels), call, columns, codes, texts, engine, m);
end
