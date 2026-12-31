function tests = testOrdinal()
%TESTORDINAL What is done with many ordinal models, and their partial dependence, against bindings/reference/ordinal (what R gives: make_ordinal_reference.R): numbers with
%isequaln, texts exactly. The arguments are those of cpp_tests/test_ordinal.py.
tests = {@plainKFold, @mixedKFold, @cloglogKFold, @plainCv, @mixedCv, @cloglogCv, @plainTest, @mixedTest, @cloglogTest, @plainDependence, @mixedDependence, ...
         @cloglogDependence, @plainSelection, @mixedSelection, @cloglogSelection, @whatIsRefused};
end

function plainKFold(), kFold('plain'); end
function mixedKFold(), kFold('mixed'); end
function cloglogKFold(), kFold('cloglog'); end
function plainCv(), searches('plain'); end
function mixedCv(), searches('mixed'); end
function cloglogCv(), searches('cloglog'); end
function plainTest(), covariateTest('plain'); end
function mixedTest(), covariateTest('mixed'); end
function cloglogTest(), covariateTest('cloglog'); end
function plainDependence(), dependence('plain'); end
function mixedDependence(), dependence('mixed'); end
function cloglogDependence(), dependence('cloglog'); end
function plainSelection(), selection('plain'); end
function mixedSelection(), selection('mixed'); end
function cloglogSelection(), selection('cloglog'); end

% ---- the reference

function d = data()
persistent kept
if isempty(kept)
    columns = readColumns(fullfile(referenceFolder('wrappers'), 'data.csv'));
    y = str2double(columns.y);
    level = repmat({'high'}, numel(y), 1);
    level(y <= 1.6) = {'mid'};
    level(y <= 0.8) = {'low'};
    kept = struct('X', struct('x1', str2double(columns.x1), 'x2', str2double(columns.x2), 'g', {columns.g}), 'y', y, 'level', {level});
end
d = kept;
end

function o = options(name, threads)
% The options of the models without the number of trees
o = {'NumBurnIn', 50, 'NumSamples', 100, 'NumChains', 2, 'Seed', 7, 'NumThreads', threads, 'Levels', {'low', 'mid', 'high'}};
switch name
    case 'mixed', o = [o, {'LinearCovariates', 'x2', 'RandomIntercepts', 'g'}];
    case 'cloglog', o = [o, {'OrdinalLink', 'cloglog'}];
end
end

function same(name, what, actual)
persistent files
if isempty(files), files = struct(); end
if ~isfield(files, name)
    lines = regexp(strtrim(fileread(fullfile(referenceFolder('ordinal'), [name '.txt']))), '\r?\n', 'split');
    map = containers.Map();
    for i = 1:numel(lines)
        parts = regexp(strtrim(lines{i}), ' ', 'split');
        values = zeros(numel(parts) - 1, 1);
        for j = 2:numel(parts)
            if strcmp(parts{j}, 'nan'), values(j - 1) = NaN; else, values(j - 1) = sscanf(parts{j}, '%f'); end
        end
        map(parts{1}) = values;
    end
    files.(name) = map;
end
map = files.(name);
assert(isKey(map, what), 'the reference has no %s', what);
assert(isequaln(double(actual(:)), map(what)) || (isempty(actual) && isempty(map(what))), '%s of %s is not R''s', what, name);
end

function text = messageOf(name)
parts = regexp(['~' strrep(fileread(fullfile(referenceFolder('ordinal'), 'messages.txt')), sprintf('\r'), '')], '(?:^~|\n)== ', 'split');
text = '';
for i = 2:numel(parts)
    line = find(parts{i} == sprintf('\n'), 1);
    if strcmp(parts{i}(1:line - 1), name), text = regexprep(parts{i}(line + 1:end), '\n+$', ''); end
end
assert(~isempty(text));
end

% ---- the tests

function kFold(name)
d = data();
for threads = 1:2
    o = options(name, threads);
    r = bartmachine.kFoldCv(d.X, d.level, [], o{:}, 'NumTrees', 10, 'KFolds', 3);
    same(name, 'k_fold.phat', r.Predictions);
    same(name, 'k_fold.folds', r.Folds);
    for what = {'confusion_matrix', 'misclassification_error', 'ranked_probability_score', 'brier_score', 'log_loss'}
        same(name, ['k_fold.' what{1}], r.(what{1}));
    end
    assert(isequal(r.Best, 1) && isequal(r.oos_error, r.ranked_probability_score) && isequal(r.Classes, {'low', 'mid', 'high'}));
end
o = options(name, 2);
r = bartmachine.kFoldCv(d.X, d.level, struct('NumTrees', [5 10]), o{:}, 'KFolds', 3, 'LossFunction', 'log');
assert(isequal(size(r.Predictions), [numel(d.y) 3 2]) && isequal(r.oos_error, r.log_loss));
same(name, 'k_fold.phat', r.Predictions(:, :, 2));
end

function searches(name)
d = data();
o = [options(name, 2), {'NumTreesCvs', [5 10], 'KFolds', 3}];
if ~strcmp(name, 'cloglog'), o = [o, {'KCvs', [1 2]}]; end
more = {'AlphaCvs', [0.95 0.5], 'NumCutsCvs', [0 20]};
flags = {'SparseCvs', [true false]};
if ~strcmp(name, 'cloglog'), flags = [flags, {'SampleKCvs', [false true]}]; end
cases = {'cv', {}; 'cv_more', [more, {'CvChainShare', 0.5, 'LossFunction', 'log'}]; 'random', {'Search', 'random', 'SearchBudget', 4}; ...
         'halving', {'Search', 'halving', 'SearchBudget', 4}; 'bayesopt', {'Search', 'bayesopt', 'SearchBudget', 4}; 'cv_flags', flags};
nine = struct('x1', d.X.x1(1:9), 'x2', d.X.x2(1:9), 'g', {d.X.g(1:9)});
for i = 1:size(cases, 1)
    [model, cv] = bartmachine.bartMachineCV(d.X, d.level, o{:}, cases{i, 2}{:});
    assert(isa(model, 'bartmachine.ExtendedModel') && model.Ordinal);
    r = model.predict(nine, 'NumThreads', 2);
    same(name, [cases{i, 1} '.prediction'], r.class_probs);
    same(name, [cases{i, 1} '.folds'], cv.Folds);
    for what = {'k', 'num_trees', 'alpha', 'oos_error', 'percent_diff'}
        same(name, [cases{i, 1} '.' what{1}], cv.CvStats.(what{1}));
        if ~isempty(cv.CvTrials) && ~strcmp(what{1}, 'percent_diff'), same(name, [cases{i, 1} '.trial_' what{1}], cv.CvTrials.(what{1})); end
    end
    assert(isempty(cv.CvTrials) == ~any(strcmp('Search', cases{i, 2}(1:2:end))));
end
printed(name, 'cv', o);
printed(name, 'cv_random', [o, more, {'Search', 'random', 'SearchBudget', 3}]);
printed(name, 'cv_flags', [o, flags]);
end

function printed(name, what, o)
d = data();  %#ok<NASGU>
text = evalc('bartmachine.bartMachineCV(d.X, d.level, o{:}, ''Verbose'', true);');
lines = regexp(strrep(text, sprintf('\r'), ''), '\n', 'split');
lines = lines(strncmp(lines, '  bartMachine CV', 16));
assert(strcmp(strjoin(lines, sprintf('\n')), messageOf([name '.' what])), 'the messages of %s are not R''s', what);
end

function covariateTest(name)
d = data();
both = {'x1', 'x2'};
if strcmp(name, 'mixed'), both = 'x1'; end
cases = {'x1', {'Covariates', 'x1', 'NumPermutations', 5}; 'all', {'NumPermutations', 5}; 'stop', {'Covariates', both, 'NumPermutations', 19, 'StopAlpha', 0.15}};
if strcmp(name, 'mixed'), cases = [cases; {'linear', {'Covariates', 'x2', 'NumPermutations', 5}; 'groups', {'Covariates', 'g', 'NumPermutations', 5}}]; end
for i = 1:size(cases, 1)
    for threads = 1:2
        o = options(name, threads);
        t = bartmachine.covImportanceTest(d.X, d.level, o{:}, 'NumTrees', 10, cases{i, 2}{:});
        same(name, ['test_' cases{i, 1} '.fit'], t.Fit);
        same(name, ['test_' cases{i, 1} '.permuted_fits'], t.PermutedFits);
        same(name, ['test_' cases{i, 1} '.p_value'], t.PValue);
    end
end
fig = bartmachine.plot(t);
close(fig);
end

function dependence(name)
d = data();
o = options(name, 2);
model = bartmachine.bartMachineOrdinal(d.X, d.level, o{:}, 'NumTrees', 10);
x = sort(d.X.x1);
values = referenceValues(name, 'pd.values');
assert(all(values >= x(1) & values <= x(end)));
[pd, fig] = model.pdPlot(d.X, 'x1', values, 'NumThreads', 2);
close(fig);
assert(isequal(size(pd.Averages), [3 100 3]));
same(name, 'pd.averages', pd.Averages);
same(name, 'pd.latent', pd.Latent);
if strcmp(name, 'mixed')
    pd = model.pdPlot(d.X, 'x2', referenceValues(name, 'pd_linear.values'), 'Plot', false);
    same(name, 'pd_linear.averages', pd.Averages);
    same(name, 'pd_linear.latent', pd.Latent);
end
expectError(@() model.pdPlot(d.X, 'g', 0.5), 'g');
end

function values = referenceValues(name, what)
line = regexp(fileread(fullfile(referenceFolder('ordinal'), [name '.txt'])), ['(?:^|\n)' strrep(what, '.', '\.') ' ([^\r\n]*)'], 'tokens', 'once');
values = sscanf(line{1}, '%f');
end

function selection(name)
d = data();
o = options(name, 2);
r = bartmachine.investigateVarImportance(d.X, d.level, o{:}, 'NumReplicates', 3, 'NumTrees', 5);
features = {'x1', 'x2', 'g_a', 'g_b', 'g_c'};
if strcmp(name, 'mixed'), features = {'x1'}; end
assert(isequal(reshape(r.Features, 1, []), features));
same(name, 'inclusion', r.Proportions);
r = bartmachine.investigateVarImportance(d.X, d.level, o{:}, 'NumReplicates', 3, 'NumTrees', 5, 'Type', 'trees');
same(name, 'inclusion_trees', r.Proportions);
r = bartmachine.interactionInvestigator(d.X, d.level, o{:}, 'NumReplicates', 3, 'NumTrees', 5);
same(name, 'interactions.mean', r.Mean);
same(name, 'interactions.sd', r.Sd);
o(9:10) = [];  % NumThreads is an option of the selection
own = {'Model', [o, {'NumTrees', 10}], 'NumThreads', 2, 'NumReplicates', 2, 'NumPermutations', 19, 'NumTrees', 5};
r = bartmachine.varSelectionByPermute(d.X, d.level, own{:});
same(name, 'select.inclusion', r.InclusionProportions);
same(name, 'select.chosen', [ismember(features, r.Local), ismember(features, r.GlobalMax), ismember(features, r.GlobalSe)]);
fig = bartmachine.plot(r);
close(fig);
r = bartmachine.varSelectionByPermuteCv(d.X, d.level, own{:}, 'KFolds', 3, 'NumTreesFinal', 10);
same(name, 'selection.error_by_method', r.ErrorByMethod);
rules = {'local', 'global_max', 'global_se'};
same(name, 'selection.best_method', find(strcmp(r.BestMethod, rules)) - 1);
[~, numbers] = ismember(r.ImportantVars, features);
same(name, 'selection.important_vars_cv', numbers - 1);
end

function whatIsRefused()
d = data();
o = {'NumBurnIn', 5, 'NumSamples', 10, 'NumChains', 1, 'Seed', 1, 'NumThreads', 1};
levels = {'Levels', {'low', 'mid', 'high'}};
expectError(@() bartmachine.kFoldCv(d.X, d.y, [], o{:}, 'OrdinalLink', 'cloglog'), 'Levels', 'bartmachine:invalid');
expectError(@() bartmachine.kFoldCv(d.X, d.level, [], o{:}, levels{:}, 'Classification', true), 'ordinal', 'bartmachine:invalid');
expectError(@() bartmachine.kFoldCv(d.X, d.level, struct('Nu', 3), o{:}, levels{:}), 'nu and q');
expectError(@() bartmachine.kFoldCv(d.X, strcmp(d.level, 'low'), [], o{:}, 'LossFunction', 'rps'), 'LossFunction', 'bartmachine:invalid');
expectError(@() bartmachine.bartMachineCV(d.X, d.level, o{:}, levels{:}, 'OrdinalLink', 'cloglog', 'KCvs', [1 2]), 'k has no effect');
other = bartmachine.bartMachineExtended(d.X, d.y, 'LinearCovariates', 'x2', o{:});
expectError(@() other.pdPlot(d.X, 'x1', 0.5), 'ordinal', 'bartmachine:invalid');
end
