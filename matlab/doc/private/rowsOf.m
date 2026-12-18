function data = rowsOf(data, rows)
%ROWSOF Some rows of a struct of columns (rows: indices or logicals).
names = fieldnames(data);
for j = 1:numel(names)
    data.(names{j}) = data.(names{j})(rows);
end
end
