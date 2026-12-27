function columns = readColumns(path)
%READCOLUMNS The columns of a CSV file as cells of texts
lines = regexp(strtrim(fileread(path)), '\r?\n', 'split');
header = regexp(lines{1}, ',', 'split');
cells = cellfun(@(line) regexp(line, ',', 'split'), lines(2:end), 'UniformOutput', false);
cells = vertcat(cells{:});
columns = struct();
for j = 1:numel(header)
    columns.(header{j}) = cells(:, j);
end
end
