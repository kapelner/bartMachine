function tests = testExtended()
%TESTEXTENDED The models with additions to the sampler and Bayesian causal forests against bindings/reference/extended (what R gives:
%make_extended_reference.R): the same model files (of bcf the MD5 sum), numbers (isequaln) and texts, fitted and loaded. The arguments are those of
%cpp_tests/test_extended.py.
tests = {@mixed, @mixedClass, @censored, @interval, @ordinal, @ordinalCloglog, @heteroskedastic, @heteroskedasticPrior, @priorOfTheVarianceForest, @ofLog, @ofLogMixed, @convergence, @modelsOfLog, @whatAModelHas, @extendedRefusals, @ordinalLevels, ...
         @causalForest, @causalForestWithScores, @causalForestRefusals, @causalForestImputes, @everythingWasCompared};
end

function mixed(), extended('mixed', 'random_intercepts'); end
function mixedClass(), extended('mixed_class', 'random_intercepts'); end
function censored(), extended('censored', 'censored'); end
function interval(), extended('interval', 'linear_part'); end
function ordinal(), extended('ordinal', 'ordinal'); end
function ordinalCloglog(), extended('ordinal_cloglog', 'ordinal'); end
function heteroskedastic(), extended('heteroskedastic', 'heteroskedastic'); end
function heteroskedasticPrior(), extended('heteroskedastic_prior', 'heteroskedastic'); end
function ofLog(), extended('of_log', 'log_response'); end
function ofLogMixed(), extended('of_log_mixed', 'log_response'); end
function causalForest(), forest('bcf'); end
function causalForestWithScores(), forest('bcf_given'); end

% ---- the reference

function out = compared(name)
persistent names
if isempty(names), names = {}; end
if nargin > 0, names{end + 1} = name; end
out = names;
end

function d = data()
persistent cached
if isempty(cached)
    columns = readColumns(fullfile(referenceFolder('wrappers'), 'data.csv'));
    num = @(name) cellfun(@(t) sscanf(t, '%f'), columns.(name));
    cached = struct('X', struct('x1', num('x1'), 'x2', num('x2'), 'g', {columns.g}), 'y', num('y'), 'time', num('time'), 'event', num('event'), ...
                    'treatment', num('treatment'));
    levels = {'low'; 'mid'; 'high'};
    cached.level = levels(1 + (cached.y > 0.8) + (cached.y > 1.6));
end
d = cached;
end

function o = options(threads)
o = {'NumTrees', 10, 'NumBurnIn', 50, 'NumSamples', 100, 'NumChains', 2, 'Seed', 7, 'NumThreads', threads};
end

function X = rowsOf(X, rows)
names = fieldnames(X);
for i = 1:numel(names), X.(names{i}) = X.(names{i})(rows); end
end

function want = numbersOf(name)
% A struct with the numbers of a file by name; the dot of aft. and causal. is an underscore
lines = regexp(strtrim(fileread(fullfile(referenceFolder('extended'), [name '.txt']))), '\r?\n', 'split');
want = struct();
for i = 1:numel(lines)
    parts = regexp(strtrim(lines{i}), ' ', 'split');
    values = zeros(numel(parts) - 1, 1);
    for j = 2:numel(parts)
        if strcmp(parts{j}, 'nan'), values(j - 1) = NaN; elseif strcmp(parts{j}, 'inf'), values(j - 1) = Inf; else, values(j - 1) = sscanf(parts{j}, '%f'); end
    end
    want.(strrep(parts{1}, '.', '_')) = values;
end
end

function text = textOf(name)
persistent texts
if isempty(texts)
    parts = regexp(['~' strrep(fileread(fullfile(referenceFolder('extended'), 'messages.txt')), sprintf('\r'), '')], '(?:^~|\n)== ', 'split');
    texts = struct('Name', {}, 'Text', {});
    for i = 2:numel(parts)
        line = find(parts{i} == sprintf('\n'), 1);
        texts(end + 1) = struct('Name', parts{i}(1:line - 1), 'Text', regexprep(parts{i}(line + 1:end), '\n+$', '')); %#ok<AGROW>
    end
end
which = find(strcmp({texts.Name}, name), 1);
assert(~isempty(which), 'the reference has no text %s', name);
text = texts(which).Text;
end

function sameText(name, text)
text = regexprep(regexprep(text, 'built in [0-9.e-]+ secs on [0-9]+ cores?,', 'built in <time> secs on 2 cores,'), '\n+$', '');
assert(strcmp(text, textOf(name)), 'the text %s is not R''s: %s', name, text);
end

function same(name, want, field, values)
assert(isequaln(double(values(:)), want.(field)), '%s of %s is not R''s', field, name);
compared([name '/' field]);
end

function bytes = fileBytes(name)
file = fopen(fullfile(referenceFolder('extended'), [name '.bart']), 'r');
bytes = fread(file, Inf, '*uint8')';
fclose(file);
end

function text = warningOf(call)
lastwarn('');
call();
text = lastwarn();
end

function hex = md5(bytes)
% The MD5 sum of a uint8 row, in both programs
if exist('OCTAVE_VERSION', 'builtin')
    hex = hash('md5', char(bytes));
else
    digest = java.security.MessageDigest.getInstance('MD5');
    hex = sprintf('%02x', typecast(digest.digest(typecast(bytes, 'int8')), 'uint8'));
end
end

% ---- the models with additions to the sampler

function model = fitted(name, threads, varargin)
d = data();
o = [options(threads), varargin];
switch name
    case 'mixed', model = bartmachine.bartMachineExtended(d.X, d.y, 'LinearCovariates', 'x2', 'RandomIntercepts', 'g', o{:});
    case 'mixed_class', model = bartmachine.bartMachineExtended(d.X, d.event, 'Classification', true, 'RandomIntercepts', 'g', o{:});
    case 'censored', model = bartmachine.bartMachineExtended(d.X, numbersOf('censored_response').log_time, 'Censored', d.event == 0, o{:});
    case 'interval'
        upper = d.y;
        upper(1:3:end) = upper(1:3:end) + 0.5;
        model = bartmachine.bartMachineExtended(d.X, d.y, 'YUpper', upper, 'LinearCovariates', {'x2'}, o{:});
    case 'ordinal', model = bartmachine.bartMachineOrdinal(d.X, d.level, 'Levels', {'low', 'mid', 'high'}, 'LinearCovariates', {'x2'}, o{:});
    case 'ordinal_cloglog', model = bartmachine.bartMachineOrdinal(d.X, d.level, 'Levels', {'low', 'mid', 'high'}, 'OrdinalLink', 'cloglog', o{:});
    case 'heteroskedastic_prior'
        model = bartmachine.bartMachineExtended(d.X, d.y, 'Heteroskedastic', true, 'NumVarianceTrees', 5, 'VariancePriorSd', 0.5, o{:});
    case 'of_log', model = bartmachine.bartMachine(d.X, d.time, 'ResponseTransform', 'log', o{:});
    case 'of_log_mixed'
        model = bartmachine.bartMachineExtended(d.X, d.time, 'ResponseTransform', 'log', 'LinearCovariates', 'x2', 'RandomIntercepts', 'g', ...
                                                'Heteroskedastic', true, 'NumVarianceTrees', 5, o{:});
    otherwise, model = bartmachine.bartMachineExtended(d.X, d.y, 'Heteroskedastic', true, 'NumVarianceTrees', 5, o{:});
end
end

function extended(name, kind)
d = data();
want = numbersOf(name);
file = fileBytes(name);
one = fitted(name, 1);
assert(isequal(one.toBytes(), file), 'fitting %s does not give the bytes of the reference', name);
shares('reset');
model = fitted(name, 2, 'Progress', @shares);
seen = shares('get');
assert(isequal(model.toBytes(), file) && all(seen >= 0 & seen <= 1));
path = [tempname() '.bart'];
model.bartMachineSave(path);
loaded = bartmachine.bartMachineLoad(path);
delete(path);
assert(isa(loaded, 'bartmachine.ExtendedModel') && isequal(loaded.toBytes(), file));
known = rowsOf(d.X, [1:9 1]);
new = known;
if ~isempty(model.RandomIntercepts), new.g{10} = 'd'; end  % a group that the training data did not have
states = {'fit', 'loaded'};
models = {model, loaded};
for s = 1:2
    m = models{s};
    assert(strcmp(m.Kind, kind) && m.NumSamples == 100);
    r = m.predict(new, 'KeepDraws', true, 'NumThreads', 2);
    for field = {'mean', 'lower', 'upper', 'draws', 'prediction_lower', 'prediction_upper', 'sd_mean', 'sd_draws', 'class_probs'}
        assert(isfield(want, field{1}) == isfield(r, field{1}), field{1});
        if isfield(r, field{1}), same(name, want, field{1}, r.(field{1})); end
    end
    assert(~isfield(m.predict(new), 'draws'));
    if isfield(want, 'beta') || isfield(want, 'tau_sq')
        part = m.getLinearPart();
        assert(isequal(sort(fieldnames(part))', intersect({'beta', 'random_intercepts', 'tau_sq'}, fieldnames(want)')));
        for field = fieldnames(part)', same(name, want, field{1}, part.(field{1})); end
    else
        expectError(@() m.getLinearPart(), 'neither', 'bartmachine:invalid');
    end
    if m.Ordinal
        same(name, want, 'class', r.class - 1);  % the levels from 1 in MATLAB
        same(name, want, 'cutpoints', m.getCutpoints());
        assert(isequal(size(m.getCutpoints()), [100 2]) && isequal(m.Classes, {'low', 'mid', 'high'}));
        assert(isequal(size(r.class_draws), [10 100 3]) && max(max(abs(sum(r.class_draws, 3) - 1))) < 1e-9);
        assert(isequal(m.predictClass(new), reshape(m.Classes(r.class), [], 1)));
    else
        expectError(@() m.getCutpoints(), 'ordinal', 'bartmachine:invalid');
    end
    if strcmp(name, 'mixed_class')
        labels = m.predictClass(new, 'ProbRuleClass', 0.7);
        assert(m.Classification && isequal(labels, reshape(m.Classes(1 + (r.mean > 0.7)), [], 1)));
    elseif ~m.Ordinal
        assert(isempty(m.Classes));
        expectError(@() m.predictClass(new), 'regression', 'bartmachine:invalid');
    end
    if strcmp(name, 'censored')
        curves = m.bartMachineAftSurvival(known, [0.5 1 2], 'KeepDraws', true, 'NumThreads', 2);
        for field = fieldnames(want)'
            if strncmp(field{1}, 'aft_', 4), same(name, want, field{1}, curves.(field{1}(5:end))); end
        end
        assert(~isfield(m.bartMachineAftSurvival(known, [0.5 1], 'RmstHorizon', 0.8), 'rmst'));
    elseif strcmp(name, 'interval')   % censored too, so it has survival curves
        curves = m.bartMachineAftSurvival(known, [0.5 1 2]);
        assert(isequal(size(curves.survival_mean), [3 10]));
    else
        expectError(@() m.bartMachineAftSurvival(known, [0.5 1 2]), '.', 'bartmachine:invalid');
    end
    if m.Heteroskedastic
        same(name, want, 'sd_draws', m.bartMachineGetSdPosterior(new, 'NumThreads', 2));
        near = abs(mean(m.bartMachineGetSdPosterior(new), 2) - r.sd_mean) <= 1e-12 * r.sd_mean;  % R's sd_hat
        assert(all(near));
    else
        expectError(@() m.bartMachineGetSdPosterior(new), 'not built with', 'bartmachine:invalid');
    end
    assert(m.Censored == any(strcmp(name, {'censored', 'interval'})) && m.Heteroskedastic == any(strcmp(name, {'heteroskedastic', 'heteroskedastic_prior', 'of_log_mixed'})));
    assert(m.LogResponse == strncmp(name, 'of_log', 6));
    sameText([name '.' states{s}], m.summary());
    assert(strcmp(evalc('disp(m)'), m.summary()));
    trees = m.treeModel();
    assert(isa(trees, 'bartmachine.BartModel') && sum(sum(trees.getVarCountsOverChain())) > 0);
    assert(numel(trees.Columns) == 3 - numel(m.LinearCovariates) - ~isempty(m.RandomIntercepts));
    more = new;
    more.extra = (1:10)';
    assert(~isempty(strfind(warningOf(@() m.predict(more, 'Verbose', true)), sprintf('    extra\n'))));
    assert(isempty(warningOf(@() m.predict(more))) && isempty(warningOf(@() m.predict(known, 'Verbose', true))));
end
% the engine standardizes the linear covariates and turns them back for the in-sample means, which rounds: then not to the last bit
results = model.fitResults();
inSample = model.predict(d.X);
% that of a model of log(y) is on the scale of log(y)
assert(model.LogResponse || max(abs(results.in_sample_mean - inSample.mean) ./ abs(results.in_sample_mean)) <= 1e-12 * isfield(want, 'beta'));
if model.Ordinal, assert(isequal(results.class, inSample.class)); end
assert(isempty(fieldnames(loaded.fitResults())));
end

function priorOfTheVarianceForest()
d = data();
same = fitted('heteroskedastic', 2, 'VariancePriorSd', 1.5);
other = fitted('heteroskedastic', 2, 'VariancePriorSd', 0.5);
assert(isequal(same.toBytes(), fileBytes('heteroskedastic')));
assert(~isfield(same.summaryValues(), 'variance_prior_sd') && other.summaryValues().variance_prior_sd == 0.5);
s = same.summaryValues(); g = same.glance();   % the numbers are checked against R's with the summaries
assert(isnan(s.sigsq_mean) && isnan(g.sigma) && isequal([g.noise_sd_min g.noise_sd_median g.noise_sd_max], [s.noise_sd_min s.noise_sd_median s.noise_sd_max]));
sds = same.predict(d.X).sd_mean;
assert(isequal([min(sds) max(sds)], [s.noise_sd_min s.noise_sd_max]) && s.noise_sd_min < s.noise_sd_median && s.noise_sd_median < s.noise_sd_max);
for wrong = [0 0.001 11 NaN]
    expectError(@() fitted('heteroskedastic', 2, 'VariancePriorSd', wrong), 'between 0.01 and 10', 'bartmachine:invalid');
end
few = {'NumBurnIn', 5, 'NumSamples', 10, 'NumChains', 1, 'Seed', 1, 'VariancePriorSd', 0.5};
expectError(@() bartmachine.bartMachineExtended(d.X, d.y, 'RandomIntercepts', 'g', few{:}), 'needs heteroskedastic', 'bartmachine:invalid');
expectError(@() bartmachine.kFoldCv(d.X, d.y, [], few{:}), 'needs heteroskedastic', 'bartmachine:invalid');
expectError(@() bartmachine.bartMachineCV(d.X, d.y, 'NumTreesCvs', 5, 'KCvs', 2, few{:}), 'needs heteroskedastic', 'bartmachine:invalid');
end

function convergence()
% f(x) of the whole model, as R's (extended/convergence.txt and convergence_messages.txt)
d = data();
want = numbersOf('convergence');
for name = {'mixed', 'mixed_class', 'censored', 'interval', 'ordinal', 'ordinal_cloglog', 'heteroskedastic', 'heteroskedastic_prior', 'of_log', 'of_log_mixed'}
    m = fitted(name{1}, 2);
    sameDiagnostics(want, name{1}, m.bartMachineConvergenceDiagnostics(d.X, 'NumThreads', 2), 10);
    if strcmp(name{1}, 'mixed')
        few = m.bartMachineConvergenceDiagnostics(d.X, 'Rows', [5 1 60 22 37], 'RhatThreshold', 1.05, 'GewekeFrac1', 0.2, 'GewekeFrac2', 0.4, 'GewekeZThreshold', 1);
        sameDiagnostics(want, 'mixed_rows', few, 1);
        expectError(@() m.bartMachineConvergenceDiagnostics('Rows', 1), 'training data', 'bartmachine:invalid');
        expectError(@() m.bartMachineConvergenceDiagnostics(rmfield(d.X, 'x2')), 'x2', 'bartmachine:invalid');
    end
    if any(strcmp(name{1}, {'mixed', 'ordinal', 'of_log'}))
        loaded = bartmachine.fromBytes(fileBytes(name{1}));
        sameDiagnostics(want, [name{1} '_loaded'], loaded.bartMachineConvergenceDiagnostics(), 10);
    end
end
end

function sameDiagnostics(want, name, d, shown)
assert(isa(d, 'bartmachine.ConvergenceDiagnostics'));
for field = fieldnames(d.Results)'
    assert(isequaln(double(d.Results.(field{1})(:)), want.([name '_' field{1}])), 'the diagnostic %s of %s is not R''s', field{1}, name);
end
assert(isequal(d.Results.log_response, double(strncmp(name, 'of_log', 6))) && ...
    numel(fieldnames(d.Results)) == 23 + isfield(want, [name '_censored']) + isfield(want, [name '_k_fold_cv']) + isfield(want, [name '_heteroskedastic'])); % these three only where they say something
printed = strrep(fileread(fullfile(referenceFolder('extended'), 'convergence_messages.txt')), sprintf('\r'), '');
assert(~isempty(strfind([printed '== '], [sprintf('== %s\n', name) text(d, 'MaxRowsShown', shown) '== '])), 'the text of %s is not R''s', name);
end

function modelsOfLog()
d = data();
o = options(2);
name = 'of_log_cv';
want = numbersOf(name);
folds = 1 + mod((0:numel(d.time) - 1)', 3);
cv = bartmachine.kFoldCv(d.X, d.time, [], 'KFolds', 3, 'FoldsVec', folds, 'ResponseTransform', 'log', o{:});
same(name, want, 'cv_y_hat', cv.Predictions);
for field = {'L1_err', 'L2_err', 'rmse', 'PseudoRsq'}, same(name, want, ['cv_' field{1}], cv.(field{1})); end
[tuned, found] = bartmachine.bartMachineCV(d.X, d.time, 'NumTreesCvs', [5 10], 'KCvs', [2 3], 'NuQCvs', [3 0.9], 'KFolds', 3, 'FoldsVec', folds, ...
                                           'ResponseTransform', 'log', o{3:end});
stats = [];
for field = {'k', 'nu', 'q', 'num_trees', 'oos_error', 'alpha'}, stats = [stats; reshape(found.CvStats.(field{1}), [], 1)]; end %#ok<AGROW>
same(name, want, 'tuned_stats', stats);
assert(isa(tuned, 'bartmachine.ExtendedModel') && tuned.LogResponse);
r = tuned.predict(rowsOf(d.X, 1:9));
same(name, want, 'tuned_mean', r.mean);
forest = {'NumVarianceTrees', 5, 'KFolds', 3, 'FoldsVec', folds, 'ResponseTransform', 'log'};
cv = bartmachine.kFoldCv(d.X, d.time, [], 'Heteroskedastic', true, 'LossFunction', 'log_density', forest{:}, o{:});
same(name, want, 'cv_hetero_y_hat', cv.Predictions);
for field = {'L1_err', 'L2_err', 'rmse', 'PseudoRsq', 'log_density', 'pointwise_log_density'}, same(name, want, ['cv_hetero_' field{1}], cv.(field{1})); end
[tuned, found] = bartmachine.bartMachineCV(d.X, d.time, 'NumTreesCvs', [5 10], 'KCvs', [2 3], 'NuQCvs', [3 0.9], 'HeteroskedasticCvs', [false true], forest{:}, o{3:end});
stats = [];
for field = {'k', 'nu', 'q', 'num_trees', 'oos_error', 'alpha', 'heteroskedastic'}, stats = [stats; reshape(found.CvStats.(field{1}), [], 1)]; end %#ok<AGROW>
same(name, want, 'tuned_hetero_stats', stats);
assert(tuned.LogResponse && tuned.Heteroskedastic == (found.CvStats.heteroskedastic(1) == 1));
r = tuned.predict(rowsOf(d.X, 1:9));
same(name, want, 'tuned_hetero_mean', r.mean);

plain = bartmachine.bartMachine(d.X, log(d.time), o{:});
f = plain.bartMachineGetPosterior(d.X);
byHand = mean(exp(f + repmat(reshape(plain.getSigsqs(), 1, []) / 2, size(f, 1), 1)), 2);
r = fitted('of_log', 1).predict(d.X);
assert(max(abs(r.mean ./ byHand - 1)) < 1e-10);
assert(isa(bartmachine.bartMachine(d.X, d.time, 'ResponseTransform', 'none', o{:}), 'bartmachine.BartModel'));
fit = @(y, varargin) bartmachine.bartMachine(d.X, y, o{:}, varargin{:});
expectError(@() fit(d.time - min(d.time), 'ResponseTransform', 'log'), 'needs y > 0', 'bartmachine:invalid');
expectError(@() fit(d.event, 'Classification', true, 'ResponseTransform', 'log'), 'for regression', 'bartmachine:invalid');
expectError(@() fit(d.time, 'ResponseTransform', 'sqrt'), '"none" or "log"', 'bartmachine:invalid');
expectError(@() bartmachine.bartMachineExtended(d.X, d.time, 'Censored', d.event == 0, 'ResponseTransform', 'log', o{:}), 'censored', 'bartmachine:invalid');
expectError(@() bartmachine.covImportanceTest(d.X, d.time, 'NumPermutations', 2, 'ResponseTransform', 'log', o{:}), 'response_transform', 'bartmachine:invalid');
end

function whatAModelHas()
d = data();
m = bartmachine.fromBytes(fileBytes('mixed'));
assert(isequal(m.LinearCovariates, {'x2'}) && strcmp(m.RandomIntercepts, 'g') && isequal(m.Groups, {'a', 'b', 'c'}));
c = bartmachine.fromBytes(fileBytes('mixed_class'));
assert(isequal(c.Classes, {'0', '1'}));
numbers = fitted('mixed_class', 1);
assert(isequal(numbers.Classes, [0 1]));
expectError(@() m.predict(rmfield(d.X, 'g')), '"?g"?', 'bartmachine:invalid');
expectError(@() bartmachine.fromBytes(fileBytes('mixed'), 'Classes', {'a', 'b'}), 'labels');
m.delete();
if exist('OCTAVE_VERSION', 'builtin')
    expectError(@() m.getLinearPart(), 'closed', 'bartmachine:closed');
else
    expectError(@() m.getLinearPart(), 'deleted object', 'MATLAB:class:InvalidHandle');  % MATLAB refuses a deleted object itself, before the method runs
end
end

function extendedRefusals()
d = data();
o = options(1);
fit = @(varargin) bartmachine.bartMachineExtended(d.X, d.y, o{:}, varargin{:});
expectError(@() fit(), 'none of the parts', 'bartmachine:invalid');
expectError(@() fit('LinearCovariates', 'x9'), 'x9', 'bartmachine:invalid');
expectError(@() fit('LinearCovariates', 'g'), 'numbers', 'bartmachine:invalid');
expectError(@() fit('LinearCovariates', {'x1', 'x1'}), 'twice', 'bartmachine:invalid');
expectError(@() fit('RandomIntercepts', 'x1'), 'factor', 'bartmachine:invalid');
expectError(@() fit('YUpper', d.y - 1), 'below y', 'bartmachine:invalid');
expectError(@() fit('YUpper', d.y(2:end)), 'per row', 'bartmachine:invalid');
expectError(@() fit('YUpper', d.y, 'Censored', d.event), 'not both', 'bartmachine:invalid');
expectError(@() fit('Censored', d.y), 'true or false', 'bartmachine:type');
expectError(@() fit('LinearCovariates', {'x1', 'x2'}, 'RandomIntercepts', 'g'), 'at least one predictor', 'bartmachine:invalid');
expectError(@() fit('Heteroskedastic', true, 'NoSuchOption', 1), 'there is no option');
expectError(@() fit('Heteroskedastic', true, 'Progress', @(share) false), 'stopped', 'bartmachine:interrupted');
end

function ordinalLevels()
d = data();
o = options(1);
levels = {'low', 'mid', 'high'};
fit = @(varargin) bartmachine.bartMachineOrdinal(d.X, d.level, o{:}, varargin{:});
expectError(@() fit(), 'Levels', 'bartmachine:invalid');
expectError(@() fit('Levels', {'low', 'mid', 'top'}), 'not one of the levels', 'bartmachine:invalid');
expectError(@() fit('Levels', [levels, {'top'}]), 'every level', 'bartmachine:invalid');
expectError(@() fit('Levels', {'low', 'low', 'high'}), 'different', 'bartmachine:invalid');
expectError(@() fit('Levels', levels, 'OrdinalLink', 'logit'), 'OrdinalLink must be one of', 'bartmachine:invalid');
expectError(@() fit('Levels', levels, 'Progress', @(share) false), 'stopped', 'bartmachine:interrupted');
% numbers as levels
[~, codes] = ismember(d.level, levels);
expected = fit('Levels', levels);
model = bartmachine.bartMachineOrdinal(d.X, 10 * codes, 'Levels', [10 20 30], o{:});
a = model.predict(d.X);
b = expected.predict(d.X);
assert(isequal(a.class_probs, b.class_probs) && isequal(model.Classes, [10 20 30]) && all(ismember(model.predictClass(d.X), [10 20 30])));
if ~exist('OCTAVE_VERSION', 'builtin')  % an ordinal categorical has its levels, and fit makes an ordinal model of it
    model = bartmachine.bartMachine(d.X, categorical(d.level, levels, 'Ordinal', true), o{:});
    assert(isa(model, 'bartmachine.ExtendedModel') && isequal(model.toBytes(), expected.toBytes()));
end
end

% ---- Bayesian causal forests

function forest(name)
d = data();
want = numbersOf(name);
given = {};
nine = {};
if strcmp(name, 'bcf_given')
    scores = 0.3 + 0.4 * d.X.x1;
    given = {'Propensity', scores};
    nine = {'Propensity', scores(1:9)};
end
o1 = options(1);
o2 = options(2);
one = bartmachine.bartMachineBcf(d.X, d.treatment, d.y, o1{:}, 'NumEffectTrees', 5, given{:});
shares('reset');
model = bartmachine.bartMachineBcf(d.X, d.treatment, d.y, o2{:}, 'NumEffectTrees', 5, given{:}, 'Progress', @shares);
seen = shares('get');
assert(issorted(seen) && seen(end) <= 1);
file = model.toBytes();
assert(isequal(one.toBytes(), file));
if isempty(given)  % R's is too large to keep: its MD5 sum
    assert(strcmp(md5(file), textOf('bcf.md5')), 'the file of bcf is not R''s');
else
    assert(isequal(file, fileBytes(name)), 'the file of %s is not R''s', name);
end
loaded = bartmachine.fromBytes(file);
assert(isa(loaded, 'bartmachine.BcfModel') && isequal(loaded.toBytes(), file));
states = {'fit', 'loaded'};
models = {model, loaded};
known = rowsOf(d.X, 1:9);
for s = 1:2
    m = models{s};
    r = m.bcfEffects(known, nine{:}, 'NumThreads', 2);
    for field = {'ate_draws', 'cate_mean', 'cate_draws', 'cate_lower', 'cate_upper', 'mu_0', 'mu_1'}
        same(name, want, field{1}, r.(field{1}));
    end
    averages = m.summaryValues();
    same(name, want, 'ate_draws_training', averages.ate_draws);
    assert(averages.num_units == 80 && averages.num_treated == sum(d.treatment));
    sameText([name '.' states{s}], m.summary());
    assert(strcmp(evalc('disp(m)'), m.summary()));
    assert(strcmp(m.Kind, 'bcf') && isequal([m.NumTrees m.NumEffectTrees m.NumSamples], [10 5 100]) && m.EstimatedPropensity == isempty(given));
    assert(isequal({m.Columns.Name}, {'x1', 'x2', 'g'}) && isequal(m.Columns(3).Levels, {'a', 'b', 'c'}));
    more = known;
    more.extra = (1:9)';
    assert(~isempty(strfind(warningOf(@() m.bcfEffects(more, nine{:}, 'Verbose', true)), sprintf('    extra\n'))));
    assert(isempty(warningOf(@() m.bcfEffects(known, nine{:}, 'Verbose', true))));
end
averages = model.summaryValues();
for field = {'estimates', 'num_averaged', 'num_flagged', 'att_draws'}, same(name, want, ['causal_' field{1}], averages.(field{1})); end
results = model.fitResults();
for field = {'sd_factual', 'sd_counterfactual', 'flagged'}, same(name, want, ['causal_' field{1}], results.(field{1})); end
same(name, want, 'propensity', results.propensity);
e = model.estimates();
assert(isequal(e.estimate, averages.estimates(:, 1)) && isempty(fieldnames(loaded.fitResults())));
expectError(@() loaded.estimates(), 'no estimates', 'bartmachine:invalid');
if ~isempty(given), expectError(@() model.bcfEffects(known), 'propensity scores', 'bartmachine:invalid'); end
expectError(@() bartmachine.internal.bartmex('xdeserialize', file), 'another kind', 'bartmachine:invalid');
end

function causalForestRefusals()
d = data();
o = options(1);
fit = @(z, varargin) bartmachine.bartMachineBcf(d.X, z, d.y, o{:}, varargin{:});
expectError(@() fit(ones(80, 1)), 'both values', 'bartmachine:invalid');
expectError(@() fit(d.treatment, 'Propensity', [0.5; 0.5]), 'per row', 'bartmachine:invalid');
expectError(@() fit(d.treatment, 'OverlapRule', 'other'), 'OverlapRule must be one of', 'bartmachine:invalid');
expectError(@() fit(d.treatment, 'NumVarianceTrees', 5), 'there is no option');
expectError(@() fit(d.treatment, 'Progress', @(share) false), 'stopped', 'bartmachine:interrupted');
% the defaults of the forest of mu are those of bart_machine_bcf(), not those of a plain model
m = bartmachine.bartMachineBcf(d.X, d.treatment, d.y, 'NumSamples', 4, 'NumBurnIn', 2, 'NumChains', 1, 'Seed', 1);
assert(isequal([m.NumTrees m.NumEffectTrees m.NumSamples], [200 50 4]));
end

function causalForestImputes()
d = data();
few = {'NumTrees', 5, 'NumEffectTrees', 3, 'NumBurnIn', 10, 'NumSamples', 20, 'NumChains', 1, 'Seed', 7};
holes = d.X;
holes.x2(1:9) = NaN;
holes.g(5:12) = {''};
model = bartmachine.bartMachineBcf(holes, d.treatment, d.y, few{:}, 'NumThreads', 2);
assert(~isempty(strfind(model.summary(), 'missing values imputed: 9 of x2, 8 of g')));
one = bartmachine.bartMachineBcf(holes, d.treatment, d.y, few{:}, 'NumThreads', 1);
assert(isequal(one.toBytes(), model.toBytes()));
r = model.bcfEffects(holes);
results = model.fitResults();
assert(max(abs(r.cate_mean - results.cate_mean)) < 1e-12);
blank = struct('x1', d.X.x1(1:3), 'x2', nan(3, 1), 'g', {{''; ''; ''}});
other = struct('x1', d.X.x1(1:3), 'x2', {{''; ''; ''}}, 'g', nan(3, 1));   % the columns keep the types of the training data
r = model.bcfEffects(blank);
again = model.bcfEffects(other);
assert(all(isfinite(r.cate_mean)) && isequal(r.cate_mean, again.cate_mean));
new = rowsOf(d.X, 1:3);
new.x1(1) = NaN;
expectError(@() model.bcfEffects(new), 'had none', 'bartmachine:invalid');
check = checkCausalAssumptions(model, holes, 'KFolds', 2, 'Seed', 1, 'Plot', false);
assert(isa(check, 'bartmachine.ModelCheck'));
expectError(@() bartmachine.bartMachineBcf(holes, d.treatment, d.y, few{:}, 'Impute', false), 'missing values', 'bartmachine:invalid');
loaded = bartmachine.fromBytes(model.toBytes());
r = model.bcfEffects(rowsOf(d.X, 20:25));
again = loaded.bcfEffects(rowsOf(d.X, 20:25));
assert(isequal(r.cate_draws, again.cate_draws));
expectError(@() loaded.bcfEffects(holes), 'no models to impute', 'bartmachine:invalid');
end

function everythingWasCompared()
% runs last: every line of the numbers of the reference was compared by the tests above
want = {};
for name = {'mixed', 'mixed_class', 'censored', 'interval', 'ordinal', 'ordinal_cloglog', 'heteroskedastic', 'heteroskedastic_prior', 'of_log', 'of_log_mixed', 'of_log_cv', 'bcf', 'bcf_given'}
    want = [want, cellfun(@(field) [name{1} '/' field], fieldnames(numbersOf(name{1}))', 'UniformOutput', false)]; %#ok<AGROW>
end
left = setdiff(want, compared());
assert(isempty(left), 'not compared: %s', strjoin(left, ', '));
end
