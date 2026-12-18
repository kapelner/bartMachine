function [numbers, classes] = toResponse(y, classification, positive)
% The response as numbers and the two classes ([]: regression), the second being the one whose probability is predicted.
% classification: [] lets the type of y decide; positive: [] for the second class in sorted order.
[labels, ~] = bartmachine.internal.textColumn(y);
texts = iscell(labels);
if isempty(classification)
    classification = texts || islogical(y) || ~isempty(positive);
end
if ~classification
    if ~(isnumeric(y) && isreal(y)), error('bartmachine:type', 'the response of a regression must be numeric'); end
    numbers = double(full(y(:)));
    classes = [];
    return
end
if texts
    if any(cellfun(@isempty, labels)), bartmachine.internal.fail('the response has missing values'); end
    sorted = bartmachine.internal.utf8text(bartmachine.internal.bartmex('levels', labels));
elseif (isnumeric(y) || islogical(y)) && isreal(y)
    y = y(:);
    if isnumeric(y) && any(isnan(y)), bartmachine.internal.fail('the response has missing values'); end
    sorted = unique(y)';
else
    error('bartmachine:type', 'the response must be numbers, logicals or texts');
end
if numel(sorted) ~= 2, bartmachine.internal.fail('the response of a classification must have two classes, and has %d', numel(sorted)); end
if ~isempty(positive)
    if texts
        if ~ischar(positive), positive = char(positive); end
        which = find(strcmp(sorted, positive), 1);
    else
        which = [];
        if isscalar(positive), which = find(sorted == positive, 1); end
    end
    if isempty(which), bartmachine.internal.fail('PositiveClass is not one of the two classes of the response'); end
    if which == 1, sorted = sorted([2 1]); end
end
if texts
    numbers = double(strcmp(labels, sorted{2}));
    classes = sorted;
    if exist('iscategorical', 'file') && iscategorical(y)
        classes = categorical(sorted);
    elseif exist('isstring', 'builtin') && isstring(y)
        classes = string(sorted);
    end
else
    numbers = double(y == sorted(2));
    classes = sorted;
end
end
