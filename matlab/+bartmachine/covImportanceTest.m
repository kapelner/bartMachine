function result = covImportanceTest(X, y, varargin)
%bartmachine.covImportanceTest Tests whether columns of the data matter for the response.
%   result = bartmachine.covImportanceTest(X, y, 'Covariates', columns) permutes the rows of the columns (names or numbers) together, which tests whether
%   they matter given the others. Without 'Covariates' the response is permuted, which tests all of them.
%
%   result.Fit is the fit of the model to its training data (the pseudo R^2 or, for classification, the share misclassified), result.PermutedFits
%   that of the models of permuted data, and result.PValue is (b + 1) / (NumPermutations + 1), where b of them fit at least as well (after an
%   early stop of StopAlpha, the sequential p-value of Besag and Clifford).
%
%   With more than two classes in y (texts, or 'Classification', true) the fits are the multiclass Brier scores of the training data, small is good, and
%   the options are those of bartmachine.bartMachineMulticlass; as in R there is no StopAlpha then.
%
%   An ordinal response is an ordinal categorical, or any y with its values from the lowest to the highest as 'Levels'; the options of
%   bartmachine.bartMachineOrdinal ('OrdinalLink', 'LinearCovariates', 'RandomIntercepts') may then be given too. The fits are then the
%   in-sample ranked probability scores, small is good, and 'Covariates' can also be linear ones and the column of the random intercepts.
%
%   Options, besides those of bartmachine.bartMachine:
%     'NumPermutations'  100 by default
%     'StopAlpha'        R's stop_alpha: stop early once so many permutations fit at least as well that the p-value cannot fall below it (the
%                        sequential p-value of Besag and Clifford 1991); PermutedFits is shorter then. [] (the default): all permutations.
%
%   bartmachine.plot(result) draws the fits of the permuted models and that of the model.
%
%   This is the test for whether a column matters given the others; a factor is permuted
%   as a whole. The p-value does not say how much it matters: for that, compare the error
%   out of sample (kFoldCv) with and without the column.
%
%   See also bartmachine.bartMachine, bartmachine.varSelectionByPermute, bartmachine.linearityTest.
own = struct('Covariates', [], 'NumPermutations', 100, 'StopAlpha', []);
ordinal = bartmachine.internal.isOrdinal(y, varargin);
if ~ordinal && bartmachine.internal.isMulticlass(y, varargin)
    result = ofClasses(X, y, varargin, own);
    return
end
if ordinal
    [columns, codes, ~, engine, o, call] = bartmachine.internal.ordinalProblem(X, y, varargin, own);
    [~, call.ColumnNames] = bartmachine.internal.toColumns(X, []);
else
    [columns, numbers, engine, call] = bartmachine.internal.problem(X, y, varargin, own);
end
which = zeros(1, 0);
if ~isempty(call.Covariates), which = bartmachine.internal.columnNumbers(call.Covariates, call.ColumnNames); end
stopAfter = 0;
if ~isempty(call.StopAlpha)
    if ~(isnumeric(call.StopAlpha) && isreal(call.StopAlpha) && isscalar(call.StopAlpha)), error('bartmachine:type', 'StopAlpha must be one number'); end
    stopAfter = bartmachine.internal.bartmex('stop_after', double(call.StopAlpha), call.NumPermutations);
end
if ordinal
    % the engine counts the columns from 0
    r = bartmachine.internal.ordinalCall('permutation_test', columns, codes, engine, o, ...
                                         struct('columns', which - 1, 'num_permutations', call.NumPermutations, 'stop_after', stopAfter));
    title = 'bartMachine omnibus test for covariate importance';
    if ~isempty(which), title = sprintf('bartMachine test for importance of covariate(s): %s', strjoin(reshape(call.ColumnNames(which), 1, []), ', ')); end
    result = struct('Fit', r.fit, 'PermutedFits', r.permuted_fits, 'PValue', r.p_value, 'Plot', struct('Kind', 'ordinal_permutation_test', 'title', title));
    return
end
result = bartmachine.internal.bartmex('permutation', columns, numbers, engine, which, call.NumPermutations, stopAfter);
title = 'bartMachine omnibus test for covariate importance';
if ~isempty(which), title = 'bartMachine test for importance of covariate(s)'; end
result.Plot = struct('Kind', 'permutation_test', 'classification', engine.classification, 'num_rows', numel(numbers), 'title', title);
end

function result = ofClasses(X, y, arguments, own)
% The test of a response of more than two classes
[columns, codes, texts, ~, engine, m, call] = bartmachine.internal.multiclassProblem(X, y, arguments, own);
if ~isempty(call.StopAlpha), bartmachine.internal.fail('StopAlpha is not for a response of more than two classes'); end
which = zeros(1, 0);
if ~isempty(call.Covariates)
    [~, names] = bartmachine.internal.toColumns(X, []);
    which = bartmachine.internal.columnNumbers(call.Covariates, names);
end
result = bartmachine.internal.bartmex('mpermutation', columns, codes, texts, engine, m, which, call.NumPermutations);
title = 'bartMachine omnibus test for covariate importance (multiclass)';
if ~isempty(which), title = sprintf('bartMachine test for importance of covariate(s): %s (multiclass)', strjoin(reshape(names(which), 1, []), ', ')); end
result.Plot = struct('Kind', 'multiclass_permutation_test', 'title', title);
end
