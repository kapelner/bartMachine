function [columns, codes, texts, labels, engine, m, call] = multiclassProblem(X, y, arguments, own)
% What the functions that build multiclass models share: the data, the classes of the rows (from 0) with their texts and labels, the options of the
% engine and those of the method (m), as the MEX file takes them. own: the calling function's options, a struct with their names and defaults.
names = {'MulticlassMethod', 'ClassOrder', 'ReferenceClass', 'GammaVariance', 'PhiDf', 'PhiScale', 'NumMc', 'Classification'};
for i = 1:numel(names), own.(names{i}) = []; end
[columns, engine, call] = bartmachine.internal.wrapperProblem(X, arguments, own);
[codes, labels] = bartmachine.internal.classCodes(y);
if numel(labels) < 3
    bartmachine.internal.fail('a multiclass model needs at least 3 classes, and y has %d: use bartmachine.bartMachine for 2', numel(labels));
end
methods = {'sequential', 'probit_independent', 'probit', 'logit'};
m = struct();
if ~isempty(call.MulticlassMethod)
    which = find(strcmp(char(call.MulticlassMethod), methods), 1);
    if isempty(which), bartmachine.internal.fail('MulticlassMethod must be ''sequential'', ''probit_independent'', ''probit'' or ''logit'''); end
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
codes = codes - 1;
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
