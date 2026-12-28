function tests = testNonparametricErrors()
%TESTNONPARAMETRICERRORS Models with nonparametric errors against bindings/reference/dpm (what R gives: make_dpm_reference.R): the same model files, numbers (isequaln)
%and texts, fitted and loaded.
tests = {@plain, @linear, @missingValues, @scaleFromTheMean, @whatIsRefused};
end

function plain(), compareWithR('plain'); end
function linear(), compareWithR('linear'); end
function missingValues(), compareWithR('missing'); end
function scaleFromTheMean(), compareWithR('mean'); end

function d = data()
columns = readColumns(fullfile(referenceFolder('wrappers'), 'data.csv'));
num = @(name) cellfun(@(t) sscanf(t, '%f'), columns.(name));
d = struct('X', struct('x1', num('x1'), 'x2', num('x2'), 'g', {columns.g}), 'y', num('y'));
end

function o = options(threads)
o = {'NumTrees', 10, 'NumBurnIn', 50, 'NumSamples', 100, 'NumChains', 2, 'Seed', 7, 'NonparametricErrors', true, 'NumThreads', threads};
end

function X = rowsOf(X, rows)
names = fieldnames(X);
for i = 1:numel(names), X.(names{i}) = X.(names{i})(rows); end
end

function want = numbersOf(name)
% A struct with the numbers of a file by name; the dot of a name is an underscore
lines = regexp(strtrim(fileread(fullfile(referenceFolder('dpm'), [name '.txt']))), '\r?\n', 'split');
want = struct();
for i = 1:numel(lines)
    parts = regexp(strtrim(lines{i}), ' ', 'split');
    values = zeros(numel(parts) - 1, 1);
    for j = 2:numel(parts)
        if strcmp(parts{j}, 'nan'), values(j - 1) = NaN; else, values(j - 1) = sscanf(parts{j}, '%f'); end
    end
    want.(strrep(parts{1}, '.', '_')) = values;
end
end

function same(want, field, values)
assert(isequaln(double(values(:)), want.(field)), '%s is not R''s', field);
end

function sameText(name, text)
all = [sprintf('\n') strrep(fileread(fullfile(referenceFolder('dpm'), 'messages.txt')), sprintf('\r'), '')];
parts = regexp(all, '\n== ', 'split');
found = parts(strncmp(parts, [name sprintf('\n')], numel(name) + 1));
want = regexprep(found{1}(numel(name) + 2:end), '\n+$', '');
text = regexprep(regexprep(text, 'built in [0-9.e-]+ secs on [0-9]+ cores?,', 'built in <time> secs on 2 cores,'), '\n+$', '');
assert(strcmp(text, want), 'the text %s is not R''s: %s', name, text);
end

function bytes = fileBytes(name)
file = fopen(fullfile(referenceFolder('dpm'), [name '.bart']), 'r');
bytes = fread(file, Inf, '*uint8')';
fclose(file);
end

function compareWithR(name)
d = data();
X = d.X;
o = {};
switch name
    case 'linear', o = {'LinearCovariates', 'x2', 'ErrorPrior', struct('Nu', 5, 'Q', 0.9, 'MeanScale', 5, 'Concentration', 0.7)};
    case 'missing'
        X.x2(3:7:end) = NaN;
        o = {'UseMissingData', true, 'ErrorPrior', struct('max_clusters', 20, 'power', 0)};
    case 'mean', o = {'SSqY', 'var'};
end
want = numbersOf(name);
file = fileBytes(name);
one = options(1);
two = options(2);
model = bartmachine.bartMachineExtended(X, d.y, o{:}, one{:});
assert(isequal(model.toBytes(), file), 'the file of %s is not R''s', name);
fit = @bartmachine.bartMachine;
if strcmp(name, 'linear'), fit = @bartmachine.bartMachineExtended; end
model = fit(X, d.y, o{:}, two{:});
assert(isa(model, 'bartmachine.ExtendedModel') && isequal(model.toBytes(), file), 'the file of %s is not R''s', name);
loaded = bartmachine.fromBytes(file);
rows = rowsOf(X, 1:9);
models = {model, loaded};
states = {'fit', 'loaded'};
for i = 1:2
    m = models{i};
    assert(isa(m, 'bartmachine.ExtendedModel') && isequal(m.toBytes(), file));
    assert(strcmp(m.Kind, 'nonparametric_errors') && m.NonparametricErrors && ~m.Heteroskedastic);
    r = m.predict(rows, 'KeepDraws', true);
    for field = {'mean', 'lower', 'upper', 'draws', 'prediction_lower', 'prediction_upper'}, same(want, field{1}, r.(field{1})); end
    r = m.predict(rows, 'ConfLevel', 0.8);
    same(want, 'prediction_80_lower', r.prediction_lower);
    same(want, 'prediction_80_upper', r.prediction_upper);
    e = m.getErrorDensity();
    assert(isequal(fieldnames(e)', {'grid', 'density', 'intervals', 'density_posterior_samples', 'num_clusters', 'concentration'}));
    assert(isequal(size(e.intervals), [201 2]) && isequal(size(e.density_posterior_samples), [201 100]));
    for field = {'grid', 'density', 'intervals', 'num_clusters', 'concentration'}, same(want, ['density_' field{1}], e.(field{1})); end
    e = m.getErrorDensity('Grid', [-1 -0.5 0 0.5 1], 'ConfLevel', 0.8, 'NumThreads', 1);
    for field = {'density', 'intervals', 'density_posterior_samples'}, same(want, ['density_at_' field{1}], e.(field{1})); end
    same(want, 'sigsqs', getSigsqs(m.treeModel()));
    if isfield(want, 'beta')
        part = m.getLinearPart();
        same(want, 'beta', part.beta);
    end
    sameText([name '.' states{i}], m.summary());
    s = m.summaryValues('NewData', X, 'NewY', flipud(d.y(:)));
    for field = {'held_out_n', 'held_out_rmse', 'held_out_coverage'}, same(want, ['errors_' field{1}], s.(field{1})); end
end
if strcmp(name, 'plain'), sameText('plain.held_out', model.summary('NewData', X, 'NewY', flipud(d.y(:)))); end
s = model.summaryValues();
assert(~isfield(s, 'normality_p_val'));
for field = {'sigsq_mean', 'num_clusters_mean', 'rmse', 'rhat'}, same(want, ['summary_' field{1}], s.(field{1})); end
assert(abs(s.zero_mean_p_val - want.summary_zero_mean_p_val) < 1e-9);  % R's own t-test
sameText([name '.convergence'], text(model.bartMachineConvergenceDiagnostics(X)));
expectError(@() model.checkAssumptionErrorNormality('Plot', false), 'does not assume normal errors', 'bartmachine:invalid');
end

function whatIsRefused()
d = data();
o = options(2);
fit = @(varargin) bartmachine.bartMachineExtended(d.X, d.y, o{:}, varargin{:});
expectError(@() fit('Heteroskedastic', true), 'heteroskedastic', 'bartmachine:invalid');
expectError(@() fit('RandomIntercepts', 'g'), 'random_intercepts', 'bartmachine:invalid');
expectError(@() fit('Censored', d.y > 1), 'censored', 'bartmachine:invalid');
expectError(@() fit('ResponseTransform', 'log'), 'response_transform', 'bartmachine:invalid');
expectError(@() fit('NumWarmStart', 2), 'num_warm_start', 'bartmachine:invalid');
expectError(@() fit('ErrorPrior', struct('Nu', 2)), 'above 2', 'bartmachine:invalid');
expectError(@() fit('ErrorPrior', struct('Nu', NaN)), 'finite', 'bartmachine:invalid');
expectError(@() fit('ErrorPrior', struct('Df', 2)), 'it has Df');
expectError(@() fit('ErrorPrior', 3), 'must be a struct', 'bartmachine:type');
expectError(@() bartmachine.bartMachine(d.X, d.y > 1, o{:}), 'numeric response', 'bartmachine:invalid');
expectError(@() bartmachine.bartMachine(d.X, d.y, o{:}, 'NonparametricErrors', false, 'ErrorPrior', struct('Nu', 5)), 'only used with', 'bartmachine:invalid');
expectError(@() bartmachine.covImportanceTest(d.X, d.y, 'NumPermutations', 2, o{:}), 'nonparametric_errors', 'bartmachine:invalid');
expectError(@() bartmachine.kFoldCv(d.X, d.y, [], 'KFolds', 3, o{:}), 'nonparametric_errors', 'bartmachine:invalid');
expectError(@() bartmachine.bartMachineArr(d.X, d.y, 2, o{:}), 'NonparametricErrors', 'bartmachine:value');
other = bartmachine.bartMachineLoad(fullfile(referenceFolder('extended'), 'heteroskedastic.bart'));
assert(~other.NonparametricErrors);
expectError(@() other.getErrorDensity(), 'not built with nonparametric_errors', 'bartmachine:invalid');
model = bartmachine.fromBytes(fileBytes('plain'));
expectError(@() model.getErrorDensity('ConfLevel', 1), 'conf_level', 'bartmachine:invalid');
end
