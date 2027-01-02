function tests = testQuantile()
%TESTQUANTILE Quantile models against bindings/reference/quantile (what R gives: make_quantile_reference.R): the same model files, numbers (isequaln) and texts,
%fitted and loaded.
tests = {@upper, @upperWithK, @mixed, @crossValidation, @defaultOfK, @refusals};
end

function upper(), sameAsR('upper', {'Quantile', 0.8}, 5); end
function upperWithK(), sameAsR('upper_k2', {'Quantile', 0.8, 'K', 2}, 2); end
function mixed(), sameAsR('mixed', {'Quantile', 0.3, 'LinearCovariates', 'x2', 'RandomIntercepts', 'g'}, 5); end

function d = data()
columns = readColumns(fullfile(referenceFolder('wrappers'), 'data.csv'));
num = @(name) cellfun(@(t) sscanf(t, '%f'), columns.(name));
d = struct('X', struct('x1', num('x1'), 'x2', num('x2'), 'g', {columns.g}), 'y', num('y'), 'event', num('event'));
end

function o = options()
o = {'NumTrees', 10, 'NumBurnIn', 50, 'NumSamples', 100, 'NumChains', 2, 'Seed', 7};
end

function want = numbersOf(name)
% A struct with the numbers of a file by name, with underscores for dots
lines = regexp(strtrim(fileread(fullfile(referenceFolder('quantile'), [name '.txt']))), '\r?\n', 'split');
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

function text = textOf(name)
all = [strrep(fileread(fullfile(referenceFolder('quantile'), 'messages.txt')), sprintf('\r'), '') '== '];
from = strfind(all, sprintf('== %s\n', name)) + numel(name) + 4;
ends = strfind(all, '== ');
text = all(from:min(ends(ends > from)) - 1);
end

function same(want, field, values)
assert(isequaln(double(values(:)), want.(field)), '%s is not R''s', field);
end

function sameAsR(name, given, k)
d = data();
want = numbersOf(name);
file = fopen(fullfile(referenceFolder('quantile'), [name '.bart']), 'r');
bytes = fread(file, Inf, '*uint8')';
fclose(file);
o = options();
for threads = 1:2
    model = bartmachine.bartMachineExtended(d.X, d.y, given{:}, o{:}, 'NumThreads', threads);
    assert(isequal(model.toBytes(), bytes), 'fitting %s does not give the bytes of the reference', name);
end
if ~strcmp(name, 'mixed')
    again = bartmachine.bartMachine(d.X, d.y, given{:}, o{:});
    assert(isequal(again.toBytes(), bytes));
end
loaded = bartmachine.fromBytes(bytes);
assert(isa(loaded, 'bartmachine.ExtendedModel') && isequal(loaded.toBytes(), bytes));
new = d.X;
names = fieldnames(new);
for i = 1:numel(names), new.(names{i}) = new.(names{i})([1:9 1]); end
if strcmp(name, 'mixed'), new.g{10} = 'd'; end  % a group that the training data did not have
states = {'fit', 'loaded'};
models = {model, loaded};
errors = {'check_loss', 'PseudoR1', 'share_below'};
for s = 1:2
    m = models{s};
    assert(strcmp(m.Kind, 'quantile') && m.Quantile == given{2} && ~m.LogResponse);
    r = m.predict(new, 'KeepDraws', true, 'NumThreads', 2);
    assert(isequal(r.y_hat, r.mean));
    r = rmfield(r, 'y_hat');
    assert(isequal(sort(fieldnames(r))', {'draws', 'lower', 'mean', 'upper'}));
    for field = fieldnames(r)', same(want, field{1}, r.(field{1})); end
    if strcmp(name, 'mixed')
        part = m.getLinearPart();
        for field = fieldnames(part)', same(want, field{1}, part.(field{1})); end
    end
    trees = m.treeModel();
    same(want, 'sigsqs', trees.getSigsqs());
    assert(strcmp(regexprep(m.summary(), 'built in [0-9.e-]+ secs on [0-9]+ cores?,', 'built in <time> secs on 2 cores,'), textOf([name '.' states{s}])));
    t = m.bartPredictForTestData(d.X, flipud(d.y));
    same(want, 'test_y_hat', t.YHat);
    same(want, 'test_e', t.e);
    v = m.summaryValues();
    g = m.glance();
    assert(~isfield(v, 'rmse') && v.prior_k == k && v.quantile == given{2} && g.quantile == given{2} && all(isnan([g.sigma g.rmse g.r_squared])));
    same(want, 'summary_sigsq_mean', v.sigsq_mean);
    for i = 1:3
        same(want, ['test_' errors{i}], t.(errors{i}));
        if s == 1, same(want, ['summary_' errors{i}], v.(errors{i})); else, assert(~isfield(v, errors{i})); end
    end
    if s == 1
        same(want, 'summary_rhat', v.rhat);
        same(want, 'glance_check_loss', g.check_loss);
        same(want, 'glance_pseudo_r1', g.pseudo_r1);
    end
    no = 'does not support quantile models .this one was built with quantile = 0.[38]';
    expectError(@() trees.calcPredictionIntervals(d.X), no, 'bartmachine:invalid');
    expectError(@() m.checkAssumptionErrorNormality('Plot', false), no, 'bartmachine:invalid');
    expectError(@() m.summary('NewData', d.X, 'NewY', d.y), no, 'bartmachine:invalid');
    expectError(@() m.plotYVsYhat(d.X, d.y, 'Intervals', 'prediction'), 'quantile models', 'bartmachine:invalid');
end
results = model.fitResults();
same(want, 'summary_check_loss', results.check_loss);
end

function crossValidation()
d = data();
o = options();
want = numbersOf('cv');
folds = 1 + mod((0:numel(d.y) - 1)', 3);
names = {'upper', 'upper_k2'};
more = {{}, {'K', 2}};
for i = 1:2
    cv = bartmachine.kFoldCv(d.X, d.y, [], 'KFolds', 3, 'FoldsVec', folds, 'Quantile', 0.8, more{i}{:}, o{:});
    same(want, [names{i} '_y_hat'], cv.Predictions);
    for field = {'check_loss', 'PseudoR1', 'share_below'}, same(want, [names{i} '_' field{1}], cv.(field{1})); end
    assert(~isfield(cv, 'rmse') && isequal(cv.oos_error, cv.check_loss));
end
end

function defaultOfK()
d = data();
o = options();
file = @(varargin) toBytes(bartmachine.bartMachine(d.X, d.y, varargin{:}, o{:}));
assert(isequal(file('Quantile', 0.8), file('Quantile', 0.8, 'K', 5)) && isequal(file('Quantile', 0.8), file('Quantile', 0.8, 'K', [])));
assert(~isequal(file('Quantile', 0.8), file('Quantile', 0.8, 'K', 2)));
assert(isequal(file(), file('K', 2)) && isequal(file(), file('Quantile', [])));
end

function refusals()
d = data();
o = options();
fit = @(varargin) bartmachine.bartMachineExtended(d.X, d.y, 'Quantile', 0.5, o{:}, varargin{:});
for bad = [0 1 -0.1 1.1 NaN]
    expectError(@() fit('Quantile', bad), 'strictly between 0 and 1', 'bartmachine:invalid');
    expectError(@() bartmachine.kFoldCv(d.X, d.y, [], 'Quantile', bad, o{:}), 'strictly between 0 and 1', 'bartmachine:invalid');
end
expectError(@() fit('Censored', d.event == 0), 'censored', 'bartmachine:invalid');
expectError(@() fit('YUpper', d.y + 1), 'censored', 'bartmachine:invalid');
expectError(@() fit('Heteroskedastic', true), 'heteroskedastic', 'bartmachine:invalid');
expectError(@() fit('ResponseTransform', 'log'), 'of the predictions', 'bartmachine:invalid');
expectError(@() fit('NumWarmStart', 2), 'num_warm_start', 'bartmachine:invalid');
expectError(@() bartmachine.bartMachine(d.X, d.y > 1, 'Quantile', 0.5, o{:}), 'must be numeric', 'bartmachine:invalid');
expectError(@() bartmachine.bartMachineCV(d.X, d.y, 'KFolds', 2, 'Quantile', 0.5, o{:}), 'check loss', 'bartmachine:invalid');
expectError(@() bartmachine.bartMachineArr(d.X, d.y, 2, 'Quantile', 0.5, o{:}), 'quantile models', 'bartmachine:value');
expectError(@() bartmachine.covImportanceTest(d.X, d.y, 'NumPermutations', 2, 'Quantile', 0.5, o{:}), 'quantile models', 'bartmachine:invalid');
plain = bartmachine.bartMachineExtended(d.X, d.y, 'LinearCovariates', 'x2', o{:});
assert(isempty(plain.Quantile));
expectError(@() plain.bartPredictForTestData(d.X, d.y), 'for quantile models', 'bartmachine:invalid');
end
