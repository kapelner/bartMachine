function yes = isMulticlass(y, arguments)
% Whether y has more than two classes and is taken as classes (texts, or 'Classification', true)
classification = [];
for i = 1:2:numel(arguments) - 1
    if ischar(arguments{i}) && strcmpi(strrep(arguments{i}, '_', ''), 'classification'), classification = arguments{i + 1}; end
    if ischar(arguments{i}) && strcmpi(strrep(arguments{i}, '_', ''), 'positiveclass') && ~isempty(arguments{i + 1}), yes = false; return, end
end
[texts, ~] = bartmachine.internal.textColumn(y);
if isequal(classification, false) || (~iscell(texts) && ~isequal(classification, true))
    yes = false;
    return
end
if iscell(texts)
    given = texts(~cellfun(@isempty, texts));
    yes = numel(unique(given)) > 2;
else
    yes = numel(unique(double(y(~isnan(double(y)))))) > 2;
end
end
