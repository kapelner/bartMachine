function F = design(model, X)
%DESIGN The model's features as numbers: numeric columns as they are, a 0/1 column per level of a factor (NaN where the factor is missing) and,
%   for MissingIndicators, M_<column> for whether a column is missing.
names = fieldnames(X);
features = model.Features;
F = zeros(numel(X.(names{1})), numel(features));
for f = 1:numel(features)
    feature = features{f};
    if isfield(X, feature)
        F(:, f) = X.(feature);
        continue
    end
    if strncmp(feature, 'M_', 2) && isfield(X, feature(3:end))
        v = X.(feature(3:end));
        if iscell(v), F(:, f) = cellfun(@isempty, v); else, F(:, f) = isnan(v); end
        continue
    end
    % a level of a factor: the longest name of a column of texts that the feature starts with
    best = '';
    for j = 1:numel(names)
        if iscell(X.(names{j})) && strncmp(feature, [names{j} '_'], numel(names{j}) + 1) && numel(names{j}) > numel(best)
            best = names{j};
        end
    end
    v = X.(best);
    column = double(strcmp(v, feature(numel(best) + 2:end)));
    column(cellfun(@isempty, v)) = NaN;
    F(:, f) = column;
end
end
