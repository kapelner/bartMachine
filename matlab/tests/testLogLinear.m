function tests = testLogLinear()
%TESTLOGLINEAR The log-linear models (Murray 2021): counts (bartMachineCount) and the multiclass method 'logit', against what R gives
%(bindings/reference/log_linear, make_log_linear_reference.R): the bytes of the files, every number exactly and R's texts.
tests = {@poisson, @negativeBinomial, @poissonWithMissingValues, @oneExposureForAll, @countRefusals, @logit, @logitCv, @logitRefusals};
end

function poisson()
d = data();
sameCounts('poisson', d.X, d.y_poisson, {'Exposure', d.exposure}, d.exposure(1:10), 'poisson');
end

function negativeBinomial()
d = data();
sameCounts('negative_binomial', d.X, d.y_nb, {'Family', 'negative_binomial', 'Exposure', d.exposure, 'PriorSd', 0.7, 'DispersionPrior', [4 2], 'ConfLevel', 0.9}, ...
           d.exposure(1:10), 'negative_binomial');
end

function poissonWithMissingValues()
d = data();
sameCounts('poisson_missing', withHoles(d.X), d.y_poisson, {'UseMissingData', true, 'MissingIndicators', true, 'K', 3, 'CovPriorVec', [1 2 1 1 1 1], ...
                                                          'InteractionConstraints', {{'x1'}, {'x2', 'g'}}}, [], 'poisson');
end

function sameCounts(name, X, y, given, exposure, family)
want = numbersOf(name);
path = fullfile(referenceFolder('log_linear'), [name '.bart']);
first = rows(X, 1:10);
loaded = bartmachine.bartMachineLoad(path);
assert(isempty(fieldnames(loaded.fitResults())));
sameText([name '.loaded'], summary(loaded));
models = {loaded};
options = settings();
for threads = [1 4]
    model = bartmachine.bartMachineCount(X, y, options{:}, given{:}, 'NumThreads', threads);
    sameText([name '.fit'], summary(model));
    r = fitResults(model);
    if strcmp(family, 'poisson'), assert(isempty(fieldnames(r)));
    else, assert(isequal(size(r.dispersion_trace), [101 2]) && isequal(r.dispersion_trace(:), want.dispersion_trace)); end
    models{end + 1} = model; %#ok<AGROW>
end
for i = 1:numel(models)
    m = models{i};
    assert(isa(m, 'bartmachine.WrapperModel') && strcmp(m.Kind, 'count') && isequal(m.Roles, {'intensity'}) && isequal(toBytes(m), fileBytes(path)));
    sameAll(want, 'expected', predict(m, first, 'Exposure', exposure, 'KeepDraws', true));
    r = predict(m, first, 'ConfLevel', 0.8, 'NumThreads', 1);
    assert(~isfield(r, 'mean_draws'));
    sameAll(want, 'rates', r);
    s = summaryValues(m);
    s.n = s.num_rows;
    sameAll(want, 'summary', s);
    assert(s.negative_binomial == strcmp(family, 'negative_binomial'));
    if s.negative_binomial, assert(isequal(s.dispersion(:), want.dispersion)); else, assert(isempty(s.dispersion)); end
end
end

function oneExposureForAll()
d = data();
model = bartmachine.bartMachineLoad(fullfile(referenceFolder('log_linear'), 'poisson.bart'));
first = rows(d.X, 1:10);
assert(isequal(predict(model, first, 'Exposure', 10), predict(model, first, 'Exposure', repmat(10, 10, 1))));
expectError(@() predict(model, first, 'Exposure', 0), 'positive', 'bartmachine:invalid');
expectError(@() predict(model, first, 'Exposure', [1 2]), 'per row', 'bartmachine:invalid');
expectError(@() predict(model, struct('x1', 0.5)), 'no column', 'bartmachine:invalid');
end

function countRefusals()
d = data();
options = settings();
fit = @(X, y, varargin) bartmachine.bartMachineCount(X, y, options{:}, 'NumThreads', 1, varargin{:});
expectError(@() fit(d.X, d.y_poisson + 0.5), 'whole numbers', 'bartmachine:invalid');
expectError(@() fit(d.X, -d.y_poisson), 'not negative', 'bartmachine:invalid');
expectError(@() fit(d.X, 0 * d.y_poisson), 'All counts are 0', 'bartmachine:invalid');
expectError(@() fit(d.X, d.y_poisson(2:end)), 'per row', 'bartmachine:invalid');
expectError(@() fit(d.X, d.y_poisson, 'Exposure', -d.exposure), 'exposure must be positive', 'bartmachine:invalid');
expectError(@() fit(d.X, d.y_poisson, 'Exposure', d.exposure(2:end)), 'per row', 'bartmachine:invalid');
expectError(@() fit(d.X, d.y_poisson, 'Family', 'binomial'), 'Family', 'bartmachine:invalid');
expectError(@() fit(d.X, d.y_poisson, 'PriorSd', 0), 'PriorSd', 'bartmachine:invalid');
expectError(@() fit(d.X, d.y_poisson, 'DispersionPrior', [0 3]), 'dispersion_prior', 'bartmachine:invalid');
expectError(@() fit(d.X, d.y_poisson, 'DispersionPrior', 1), 'DispersionPrior', 'bartmachine:invalid');
expectError(@() fit(d.X, d.y_poisson, 'SampleK', true), 'does not support sample_k', 'bartmachine:invalid');
expectError(@() fit(d.X, d.y_poisson, 'NumWarmStart', 5), 'does not support num_warm_start', 'bartmachine:invalid');
expectError(@() fit(d.X, d.y_poisson, 'DispersedStarts', true), 'does not support dispersed_starts', 'bartmachine:invalid');
expectError(@() fit(d.X, d.y_poisson, 'Q', 0.99), 'error variance', 'bartmachine:invalid');
expectError(@() fit(withHoles(d.X), d.y_poisson), 'missing', 'bartmachine:invalid');
expectError(@() fit(d.X, d.y_poisson, 'Progress', @(share) false), 'stopped', 'bartmachine:interrupted');
end

function logit()
[X, y] = threeClasses();
want = numbersOf('logit');
path = fullfile(referenceFolder('log_linear'), 'logit.bart');
options = [settings(), {'MulticlassMethod', 'logit'}];
first = rows(X, 1:10);
model = []; %#ok<NASGU>
text = evalc('model = bartmachine.bartMachine(X, y, options{:}, ''Verbose'', true, ''NumThreads'', 1);');
sameText('logit.messages', text);
fits = {model, bartmachine.bartMachineMulticlass(X, y, options{:}, 'NumThreads', 4)};
loaded = bartmachine.bartMachineLoad(path);
sameText('logit.loaded', summary(loaded));
for i = 1:2
    sameText('logit.fit', summary(fits{i}));
    sameAll(want, 'fit', fitResults(fits{i}));
    d = bartMachineConvergenceDiagnostics(fits{i}, X, 'NumRows', 5);
    sameText('logit.convergence', d.text());
    sameAll(want, 'convergence', d.Results);
end
models = [fits, {loaded}];
for i = 1:3
    m = models{i};
    assert(isa(m, 'bartmachine.MulticlassModel') && strcmp(m.Method, 'logit') && strcmp(m.Kind, 'multiclass_logit') && isequal(toBytes(m), fileBytes(path)));
    p = predict(m, first);
    draws = bartMachineGetPosterior(m, first);
    ends = calcCredibleIntervals(m, first);
    assert(isequal(p(:), want.probabilities__mean) && isequal(draws(:), want.probabilities__draws) && isequal(ends(:), want.credible_intervals));
    names = {'importance', 'importance_trees'};
    types = {'splits', 'trees'};
    for k = 1:2
        v = investigateVarImportance(m, 'Type', types{k});
        assert(isequal(v.ByForest(:), want.([names{k} '__by_forest'])) && isequal(v.Mean(:), want.([names{k} '__mean'])) && isequal(v.Forests(:)', {'hi', 'lo', 'mid'}));
    end
    pd = pdPlot(m, X, 'x1', want.pd__values, 'Plot', false);
    assert(isequal(pd.Averages(:), want.pd__draws));
    sameAll(want, 'errors', summaryValues(m, 'NewData', X, 'NewY', y(end:-1:1)));
end
t = bartmachine.covImportanceTest(X, y, options{:}, 'Covariates', 'g', 'NumPermutations', 7, 'NumThreads', 2);
assert(isequal(t.Fit, want.test_g__fit) && isequal(t.PermutedFits(:), want.test_g__permuted_fits) && isequal(t.PValue, want.test_g__p_value));
end

function logitCv()
[X, y] = threeClasses();
want = numbersOf('logit');
options = [settings(), {'MulticlassMethod', 'logit', 'NumTreesCvs', [5 10], 'KFolds', 3, 'FoldsVec', want.cv__folds, 'NumThreads', 2, 'Verbose', true}];
[model, cv] = deal([]);
text = evalc('[model, cv] = bartmachine.bartMachineCV(X, y, options{:});');
expected = messageOf('logit.cv');
assert(strncmp(strrep(text, sprintf('\n'), ' '), strrep(expected, sprintf('\n'), ' '), numel(expected)));
found = cv.CvStats;
if ~isstruct(found), found = table2struct(found, 'ToScalar', true); end
found.folds = cv.Folds;
found.mean = predict(model, rows(X, 1:10));
sameAll(want, 'cv', found);
assert(strcmp(model.Method, 'logit') && isequal(unique(found.k(:))', [1 2 3.5]));
end

function logitRefusals()
[X, y] = threeClasses();
options = [settings(), {'MulticlassMethod', 'logit'}];
bad = {'SampleK', true, 'sample_k'; 'NumWarmStart', 5, 'num_warm_start'; 'DispersedStarts', true, 'dispersed_starts'};
for i = 1:3
    expectError(@() bartmachine.bartMachine(X, y, options{:}, bad{i, 1:2}), ['does not support ' bad{i, 3}], 'bartmachine:invalid');
    expectError(@() bartmachine.bartMachineCV(X, y, options{:}, bad{i, 1:2}, 'NumTreesCvs', 5), ['does not support ' bad{i, 3}], 'bartmachine:invalid');
end
expectError(@() bartmachine.bartMachine(X, y, options{:}, 'ReferenceClass', 'lo'), 'only', 'bartmachine:invalid');
expectError(@() bartmachine.bartMachine(X, y, options{:}, 'ClassOrder', {'lo', 'hi'}), 'only', 'bartmachine:invalid');
end

function options = settings()
options = {'NumTrees', 10, 'NumBurnIn', 50, 'NumSamples', 100, 'NumChains', 2, 'Seed', 7};
end

function out = data()
d = readColumns(fullfile(referenceFolder('log_linear'), 'data.csv'));
num = @(name) cellfun(@(t) sscanf(t, '%f'), d.(name));
out = struct('exposure', num('exposure'), 'y_poisson', num('y_poisson'), 'y_nb', num('y_nb'));
out.X = struct('x1', num('x1'), 'x2', num('x2'), 'g', {d.g});
end

function [X, y] = threeClasses()
d = readColumns(fullfile(referenceFolder('multiclass'), 'data.csv'));
num = @(name) cellfun(@(t) sscanf(t, '%f'), d.(name));
X = struct('x1', num('x1'), 'x2', num('x2'), 'g', {d.g});
y = d.y;
end

function X = withHoles(X)
X.x2(1:3:end) = NaN;
end

function X = rows(X, which)
names = fieldnames(X);
for i = 1:numel(names), X.(names{i}) = X.(names{i})(which); end
end

function out = numbersOf(name)
% The lines of <name>.txt as a struct: a point in a name is two underscores
lines = readLines(fullfile(referenceFolder('log_linear'), [name '.txt']));
out = struct();
for i = 1:numel(lines), out.(strrep(lines(i).Label, '.', '__')) = lines(i).Values; end
end

function sameAll(want, prefix, got)
% every result <prefix>.<what> of the reference is got.<what>, exactly
names = fieldnames(want);
names = names(strncmp(names, [prefix '__'], numel(prefix) + 2));
assert(~isempty(names));
for i = 1:numel(names)
    value = double(got.(names{i}(numel(prefix) + 3:end)));
    assert(isequaln(value(:), want.(names{i})), '%s differs', names{i});
end
end

function text = messageOf(name)
all = regexp([sprintf('\n') strrep(fileread(fullfile(referenceFolder('log_linear'), 'messages.txt')), sprintf('\r'), '')], '\n== ', 'split');
for i = 2:numel(all)
    at = find(all{i} == sprintf('\n'), 1);
    if strcmp(all{i}(1:at - 1), name), text = regexprep(all{i}(at + 1:end), '\n+$', ''); return, end
end
error('bartmachine:tests', 'the reference has no text %s', name);
end

function sameText(name, text)
text = regexprep(regexprep(text, 'built in [0-9.]+ secs', 'built in <time> secs'), '\n+$', '');
assert(strcmp(text, messageOf(name)), 'the text %s is\n%s\nand R''s\n%s', name, text, messageOf(name));
end

function bytes = fileBytes(path)
file = fopen(path, 'r');
bytes = fread(file, Inf, '*uint8')';
fclose(file);
end
