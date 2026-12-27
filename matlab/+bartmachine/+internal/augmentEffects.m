function data = augmentEffects(r, X, treatment)
% R's augment(): the training data with the effects at its rows, from the results r of the fit of a causal model or a causal forest
if ~isfield(r, 'cate_mean'), bartmachine.internal.fail('a loaded model has no results at the training data: use predict'); end
if isnumeric(X) || islogical(X)
    data = struct();
    for j = 1:size(X, 2), data.(sprintf('x%d', j)) = X(:, j); end
elseif isstruct(X)
    data = X;
else
    data = table2struct(X, 'ToScalar', true);
end
z = double(treatment(:));
names = fieldnames(data);
if numel(z) ~= numel(r.cate_mean) || any(cellfun(@(name) numel(data.(name)) ~= numel(z), names))
    bartmachine.internal.fail('X and treatment must have the %d rows that the model was fitted to', numel(r.cate_mean));
end
for j = 1:numel(names), data.(names{j}) = data.(names{j})(:); end
own = r.mu_0(:);
own(z == 1) = r.mu_1(z == 1);
added = struct('treatment', z, 'fitted', own, 'mu_0', r.mu_0(:), 'mu_1', r.mu_1(:), 'cate', r.cate_mean(:), 'cate_sd', r.cate_sd(:), ...
               'cate_lower', r.cate_lower(:), 'cate_upper', r.cate_upper(:), 'flagged', r.flagged(:) ~= 0);
new = fieldnames(added);
for j = 1:numel(new)
    if isfield(data, new{j}), bartmachine.internal.fail('the data have a column %s, which augment adds', new{j}); end
    data.(new{j}) = added.(new{j});
end
data = bartmachine.internal.asTable(data);
end
