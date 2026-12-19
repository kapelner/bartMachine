function ref = reference(kind)
%REFERENCE A reference model of bindings/reference ('regression' or 'classification'), which every language reproduces bit by bit.
folder = getenv('BARTMACHINE_REFERENCE');
if isempty(folder)
    folder = fullfile(fileparts(fileparts(fileparts(mfilename('fullpath')))), 'bindings', 'reference');
end
at = @(name) fullfile(folder, kind, name);
data = readCsv(at('data.csv'));
ref.X = struct('x1', toNumbers(data.x1), 'x2', toNumbers(data.x2), 'group', {data.group});
ref.y = toNumbers(data.y);
settings = regexp(strtrim(fileread(at('options.txt'))), '\n', 'split');
names = struct('num_trees', 'NumTrees', 'num_burn_in', 'NumBurnIn', 'num_samples', 'NumSamples', 'num_chains', 'NumChains', 'seed', 'Seed', ...
               'classification', 'Classification', 'use_missing_data', 'UseMissingData', 'missing_indicators', 'MissingIndicators', ...
               'sparse', 'Sparse', 'sample_k', 'SampleK');
ref.options = {};
ref.classification = false;
for i = 1:numel(settings)
    parts = regexp(strtrim(settings{i}), '=', 'split');
    value = str2double(parts{2});
    if any(strcmp(parts{1}, {'classification', 'use_missing_data', 'missing_indicators'})), value = value == 1; end
    if strcmp(parts{1}, 'classification'), ref.classification = value; end
    ref.options = [ref.options, {names.(parts{1}), value}];
end
ref.predictions = numeric(readCsv(at('predictions.csv')));
array = numeric(readCsv(at('array_predictions.csv')));
ref.arrayPredictions = array.mean;
draws = numeric(readCsv(at('posterior_row1.csv')));
ref.posteriorRow1 = draws.draw';
ref.sigsqs = zeros(0, 1);
if ~ref.classification
    sigsqs = numeric(readCsv(at('sigsqs.csv')));
    ref.sigsqs = sigsqs.sigsq;
end
[counts, ref.features] = readCsv(at('split_counts.csv'));
ref.splitCounts = cell2mat(cellfun(@(name) toNumbers(counts.(name)), ref.features, 'UniformOutput', false));
ref.path = at('model.bart');
file = fopen(ref.path, 'r');
ref.bytes = fread(file, Inf, '*uint8')';
fclose(file);
end

function [columns, header] = readCsv(path)
% The columns of a file as cells of texts; an empty field is ''
lines = regexp(strtrim(fileread(path)), '\r?\n', 'split');
header = regexp(lines{1}, ',', 'split');
cells = cellfun(@(line) regexp(line, ',', 'split'), lines(2:end), 'UniformOutput', false);
cells = vertcat(cells{:});
columns = struct();
for j = 1:numel(header)
    columns.(header{j}) = cells(:, j);
end
end

function numbers = toNumbers(texts)
% Exactly the doubles that the texts stand for; '' is NaN. The files have the shortest digits that give the double back, and sscanf, as C's strtod,
% gives the nearest double.
numbers = nan(numel(texts), 1);
for i = 1:numel(texts)
    if ~isempty(texts{i})
        numbers(i) = sscanf(texts{i}, '%f');
    end
end
end

function columns = numeric(columns)
names = fieldnames(columns);
for i = 1:numel(names)
    columns.(names{i}) = toNumbers(columns.(names{i}));
end
end
