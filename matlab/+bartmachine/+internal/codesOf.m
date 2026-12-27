function codes = codesOf(y, classes)
% The numbers (from 1) in classes, the labels of a model, of the classes y of the rows
if iscell(classes)
    y = cellstr(y);
    [found, codes] = ismember(y, classes);
else
    y = double(y);
    [found, codes] = ismember(y, double(classes));
end
if ~all(found(:))  % R's text
    unknown = unique(y(~found));
    if ~iscell(unknown), unknown = arrayfun(@bartmachine.internal.labelText, unknown, 'UniformOutput', false); end
    bartmachine.internal.fail('new_y has levels the model was not trained on: %s. Drop those rows.', strjoin(reshape(unknown, 1, []), ', '));
end
codes = double(codes(:));
end
