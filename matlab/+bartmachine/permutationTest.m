function result = permutationTest(X, y, varargin)
%bartmachine.permutationTest Tests whether columns of the data matter for the response.
%   result = bartmachine.permutationTest(X, y, 'Columns', columns) permutes the rows of the columns (names or numbers) together, which tests whether
%   they matter given the others. Without 'Columns' the response is permuted, which tests all of them.
%
%   result.Fit is the fit of the model to its training data (the pseudo R^2 or, for classification, the share misclassified), result.PermutedFits
%   that of the models of permuted data, and result.PValue is (b + 1) / (NumPermutations + 1), where b of them fit at least as well (after an
%   early stop of StopAlpha, the sequential p-value of Besag and Clifford).
%
%   With more than two classes in y (texts, or 'Classification', true) the fits are the multiclass Brier scores of the training data, small is good, and
%   the options are those of bartmachine.fitMulticlass; as in R there is no StopAlpha then.
%
%   Options, besides those of bartmachine.fit:
%     'NumPermutations'  100 by default
%     'StopAlpha'        R's stop_alpha: stop early once so many permutations fit at least as well that the p-value cannot fall below it (the
%                        sequential p-value of Besag and Clifford 1991); PermutedFits is shorter then. [] (the default): all permutations.
%
%   bartmachine.plot(result) draws the fits of the permuted models and that of the model.
%
%   See also bartmachine.fit, bartmachine.selectVariables, bartmachine.linearityTest.
own = struct('Columns', [], 'NumPermutations', 100, 'StopAlpha', []);
if bartmachine.internal.isMulticlass(y, varargin)
    result = ofClasses(X, y, varargin, own);
    return
end
[columns, numbers, engine, call] = bartmachine.internal.problem(X, y, varargin, own);
which = zeros(1, 0);
if ~isempty(call.Columns), which = bartmachine.internal.columnNumbers(call.Columns, call.ColumnNames); end
stopAfter = 0;
if ~isempty(call.StopAlpha)
    if ~(isnumeric(call.StopAlpha) && isreal(call.StopAlpha) && isscalar(call.StopAlpha)), error('bartmachine:type', 'StopAlpha must be one number'); end
    stopAfter = bartmachine.internal.bartmex('stop_after', double(call.StopAlpha), call.NumPermutations);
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
if ~isempty(call.Columns)
    [~, names] = bartmachine.internal.toColumns(X, []);
    which = bartmachine.internal.columnNumbers(call.Columns, names);
end
result = bartmachine.internal.bartmex('mpermutation', columns, codes, texts, engine, m, which, call.NumPermutations);
title = 'bartMachine omnibus test for covariate importance (multiclass)';
if ~isempty(which), title = sprintf('bartMachine test for importance of covariate(s): %s (multiclass)', strjoin(reshape(names(which), 1, []), ', ')); end
result.Plot = struct('Kind', 'multiclass_permutation_test', 'title', title);
end
