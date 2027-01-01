function [columns, names] = toColumns(X, info)
% Data as the MEX file takes them: a cell with {name, numbers} or {name, cellstr, further levels} per column.
% info: [] for training data, else the columns of a model (a struct with column_names and is_factor), which are then taken by name or, from a matrix, by position.
training = isempty(info);
if isnumeric(X) || islogical(X)
    if ~ismatrix(X) || ~isreal(X), bartmachine.internal.fail('the data must be a real matrix with a row per observation, a table or a struct of columns'); end
    X = double(full(X));
    if training
        names = arrayfun(@(j) sprintf('x%d', j), 1:size(X, 2), 'UniformOutput', false);
    else
        names = info.column_names;
        if size(X, 1) == 0
            X = zeros(0, numel(names));
        elseif size(X, 2) ~= numel(names)
            bartmachine.internal.fail('the data have %d columns and the model was built with %d', size(X, 2), numel(names));
        end
    end
    values = arrayfun(@(j) X(:, j), 1:size(X, 2), 'UniformOutput', false);
else
    if isa(X, 'table')   % not exist('istable', 'file'), which is false in R2023b
        given = X.Properties.VariableNames;
        values = cellfun(@(name) X.(name), given, 'UniformOutput', false);
    elseif isstruct(X) && isscalar(X)
        given = fieldnames(X)';
        values = cellfun(@(name) X.(name), given, 'UniformOutput', false);
    else
        bartmachine.internal.fail('the data must be a matrix with a row per observation, a table or a struct of columns');
    end
    if training
        names = given;
    else
        names = info.column_names;
        [found, where] = ismember(names, given);
        if ~all(found), bartmachine.internal.fail('the data have no column "%s"', names{find(~found, 1)}); end
        values = values(where);
    end
end
columns = cell(1, numel(names));
for j = 1:numel(names)
    v = values{j};
    [texts, more] = bartmachine.internal.textColumn(v);
    if ~training && ~info.is_factor(j) && iscell(texts) && all(cellfun(@isempty, texts))
        v = nan(numel(texts), 1);   % all values of a column of numbers are missing
        texts = [];
    end
    if iscell(texts)
        columns{j} = {names{j}, texts, more};
    elseif (isnumeric(v) || islogical(v)) && isreal(v) && (isvector(v) || isempty(v))
        v = double(full(v(:)));
        if ~training && info.is_factor(j) && all(isnan(v))
            columns{j} = {names{j}, repmat({''}, numel(v), 1), {}};  % all values of a factor are missing
        else
            columns{j} = {names{j}, v};
        end
    else
        error('bartmachine:type', 'column "%s" must be a vector of numbers or of texts (a cellstr, string or categorical)', names{j});
    end
end
end
