ref = getenv('BARTMACHINE_REF');
t = fileread(fullfile(ref, 'data.csv')); lines = strsplit(strtrim(t), sprintf('\n'));
c = cellfun(@(l) strsplit(l, ','), lines(2:end), 'UniformOutput', false); c = vertcat(c{:});
X = struct('x1', str2double(c(:, 1)), 'x2', str2double(c(:, 2)), 'group', {c(:, 3)});
p = fileread(fullfile(ref, 'predictions.csv')); pl = strsplit(strtrim(p), sprintf('\n'));
want = cellfun(@(l) str2double(strtok(l, ',')), pl(2:end))';
model = bartmachine.bartMachineLoad(fullfile(ref, 'model.bart'));
got = predict(model, X);
fprintf("equal: %d, %d rows\n", isequal(got, want), numel(got)); exit(~isequal(got, want));
