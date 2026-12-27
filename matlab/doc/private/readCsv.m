function data = readCsv(path, drop)
%READCSV A CSV file of the vignette's data as a struct with a field per column, in the order of the file.
%   A column whose values are all numbers (or empty) is a column of doubles, with NaN where it is empty; any other column is a cellstr, with ''
%   where it is empty (a missing value). drop: names of columns to leave out.
if nargin < 2, drop = {}; end
text = fileread(path);
newline = find(text == sprintf('\n'), 1);
names = strrep(strrep(strtrim(strsplit(strtrim(text(1:newline - 1)), ',')), '"', ''), '.', '_');  % ph.ecog: ph_ecog
cells = textscan(text(newline + 1:end), repmat('%q', 1, numel(names)), 'Delimiter', ',', 'ReturnOnError', false);
data = struct();
for j = 1:numel(names)
    if any(strcmp(names{j}, drop)), continue; end
    values = cells{j};
    empty = cellfun(@isempty, values);
    numbers = str2double(values);
    if all(~isnan(numbers) | empty)
        numbers(empty) = NaN;
        data.(names{j}) = numbers;
    else
        values(empty) = {''};
        data.(names{j}) = values;
    end
end
end
