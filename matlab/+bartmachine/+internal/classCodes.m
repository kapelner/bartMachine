function [codes, labels] = classCodes(y)
% The class of every row (numbers from 1) and the sorted classes: a cellstr (texts sorted by their bytes) or a numeric row
[texts, ~] = bartmachine.internal.textColumn(y);
if iscell(texts)
    if any(cellfun(@isempty, texts)), bartmachine.internal.fail('the response has missing values'); end
    labels = bartmachine.internal.utf8text(bartmachine.internal.bartmex('levels', texts));
    if ~iscell(labels), labels = {labels}; end
    [~, codes] = ismember(texts(:), labels);
elseif (isnumeric(y) || islogical(y)) && isreal(y)
    y = double(y(:));
    if any(isnan(y)), bartmachine.internal.fail('the response has missing values'); end
    labels = unique(y)';
    [~, codes] = ismember(y, labels);
else
    error('bartmachine:type', 'the classes must be numbers or texts');
end
codes = double(codes(:));
labels = reshape(labels, 1, []);
end
