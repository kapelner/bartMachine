function model = fitMulticlass(X, y, varargin)
%bartmachine.fitMulticlass A model of three or more classes (R: bartMachine with a factor of more than two levels).
%   model = bartmachine.fitMulticlass(X, y) takes the class of every row in y (a cellstr, string, categorical or numbers, three or more different
%   ones, sorted: texts by their bytes, numbers by value) and returns a bartmachine.MulticlassModel. bartmachine.fit calls it when y has more than
%   two classes.
%
%   Options: those of bartmachine.fit (for every forest), 'NumThreads', 'Progress', and
%     'Method'          'probit_independent' (the default, as R's): a probit BART model per class, normalized; 'sequential': binary models of one
%                       class against the rest, one after the other; 'probit': the multinomial probit with correlated utilities
%     'ClassOrder'      sequential: the classes in the order of the binary models (all, or all but the last)
%     'ReferenceClass'  probit: the class whose utility is 0 (by default the last)
%     'GammaVariance', 'PhiDf', 'PhiScale'  probit: the prior of the covariance of the utilities
%     'NumMc'           probit: the normal vectors that simulate the probabilities of a prediction
%
%   See also bartmachine.MulticlassModel, bartmachine.fit.
own = struct('Method', [], 'ClassOrder', [], 'ReferenceClass', [], 'GammaVariance', [], 'PhiDf', [], 'PhiScale', [], 'NumMc', [], 'Classification', []);
[columns, engine, call] = bartmachine.internal.wrapperProblem(X, varargin, own);
[codes, labels] = bartmachine.internal.classCodes(y);
if numel(labels) < 3
    bartmachine.internal.fail('a multiclass model needs at least 3 classes, and y has %d: use bartmachine.fit for 2', numel(labels));
end
methods = {'sequential', 'probit_independent', 'probit'};
m = struct();
if ~isempty(call.Method)
    which = find(strcmp(char(call.Method), methods), 1);
    if isempty(which), bartmachine.internal.fail('Method must be ''sequential'', ''probit_independent'' or ''probit'''); end
    m.method = which - 1;
end
if ~isempty(call.ClassOrder), m.class_order = classCode(call.ClassOrder, labels) - 1; end
if ~isempty(call.ReferenceClass), m.reference_class = classCode(call.ReferenceClass, labels) - 1; end
names = struct('GammaVariance', 'gamma_variance', 'PhiDf', 'phi_df', 'PhiScale', 'phi_scale', 'NumMc', 'num_mc');
keys = fieldnames(names);
for i = 1:numel(keys)
    if ~isempty(call.(keys{i})), m.(names.(keys{i})) = double(call.(keys{i})); end
end
texts = labels;
if ~iscell(texts), texts = arrayfun(@(v) sprintf('%.17g', v), labels, 'UniformOutput', false); end
model = bartmachine.MulticlassModel(bartmachine.internal.bartmex('mfit', columns, codes - 1, texts, engine, m), labels);
end

function codes = classCode(given, labels)
% The numbers (from 1) of classes given as labels
if iscell(labels)
    if ischar(given), given = {given}; end
    given = cellstr(given);
    [found, codes] = ismember(given, labels);
else
    [found, codes] = ismember(double(given), labels);
end
if ~all(found), bartmachine.internal.fail('a class that was given is not a class of y'); end
codes = double(codes(:))';
end
