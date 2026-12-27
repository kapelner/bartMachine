function data = completeRows(data)
%COMPLETEROWS The rows of a struct of columns without missing values (NaN or ''), as R's na.omit(). The levels of a factor are those of the
%   rows that remain, since the toolbox takes them from the values.
names = fieldnames(data);
keep = true(numel(data.(names{1})), 1);
for j = 1:numel(names)
    v = data.(names{j});
    if iscell(v), keep = keep & ~cellfun(@isempty, v); else, keep = keep & ~isnan(v); end
end
data = rowsOf(data, keep);
end
