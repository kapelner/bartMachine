function tests = testStudies()
%TESTSTUDIES R's messages and warnings, cross-validation, the search for hyperparameters, the selection of variables by cross-validation, counts by
%trees, the split probabilities, the scaled projection weights and the diagnostics of multiclass models, against bindings/reference/studies (what R
%gives: make_studies_reference.R): numbers with isequaln, texts exactly. The arguments are those of cpp_tests/test_studies.py.
tests = {@regressionKFold, @classificationKFold, @regressionSearches, @classificationSearches, @regressionFitCvPrints, @classificationFitCvPrints, ...
         @fitCvRefusals, @regressionSelection, @classificationSelection, @regressionCounts, @classificationCounts, @scaledWeights, @newDataWarnings, ...
         @fitPrints, @tooFewPermutations, @multiclassDiagnostics, @multiclassCv, @modelsBuiltOnTheFits, @everythingWasCompared};
end

function regressionKFold(), kFold('regression'); end
function classificationKFold(), kFold('classification'); end
function regressionSearches(), searches('regression'); end
function classificationSearches(), searches('classification'); end
function regressionFitCvPrints(), fitCvPrints('regression'); end
function classificationFitCvPrints(), fitCvPrints('classification'); end
function regressionSelection(), selection('regression'); end
function classificationSelection(), selection('classification'); end
function regressionCounts(), counts('regression'); end
function classificationCounts(), counts('classification'); end

% ---- the reference, and what was compared with it

function out = compared(name)
% Remembers the names of what was compared; without an argument, gives them
persistent names
if isempty(names), names = {}; end
if nargin > 0, names{end + 1} = name; end
out = names;
end

function file = numbersOf(kind)
persistent files
if isempty(files), files = struct(); end
if ~isfield(files, kind)
    lines = regexp(strtrim(fileread(fullfile(referenceFolder('studies'), [kind '.txt']))), '\r?\n', 'split');
    names = cell(1, numel(lines));
    values = cell(1, numel(lines));
    for i = 1:numel(lines)
        parts = regexp(strtrim(lines{i}), ' ', 'split');
        names{i} = parts{1};
        values{i} = zeros(numel(parts) - 1, 1);
        for j = 2:numel(parts)
            if strcmp(parts{j}, 'nan'), values{i}(j - 1) = NaN; else, values{i}(j - 1) = sscanf(parts{j}, '%f'); end
        end
    end
    files.(kind) = struct('Names', {names}, 'Values', {values});
end
file = files.(kind);
end

function same(kind, name, actual, tolerance)
file = numbersOf(kind);
which = find(strcmp(file.Names, name), 1);
assert(~isempty(which), 'the reference has no %s', name);
want = file.Values{which};
got = double(actual(:));
if nargin > 3
    ok = numel(got) == numel(want) && all(abs(got - want) <= tolerance * abs(want));
else
    ok = isequaln(got, want);
end
assert(ok, '%s of %s is not R''s', name, kind);
compared([kind '/' name]);
end

function sameAll(kind, prefix, found)
% Every result <prefix>.<what> of the reference
file = numbersOf(kind);
names = file.Names(strncmp(file.Names, [prefix '.'], numel(prefix) + 1));
assert(~isempty(names));
for i = 1:numel(names), same(kind, names{i}, found.(names{i}(numel(prefix) + 2:end))); end
end

function texts = messages()
% The texts of messages.txt, a row {name, text} each
persistent all
if isempty(all)
    parts = regexp(['~' strrep(fileread(fullfile(referenceFolder('studies'), 'messages.txt')), sprintf('\r'), '')], '(?:^~|\n)== ', 'split');
    parts = parts(2:end);
    all = cell(numel(parts), 2);
    for i = 1:numel(parts)
        line = find(parts{i} == sprintf('\n'), 1);
        all{i, 1} = parts{i}(1:line - 1);
        all{i, 2} = regexprep(parts{i}(line + 1:end), '\n+$', '');
    end
end
texts = all;
end

function text = messageOf(name)
texts = messages();
which = find(strcmp(texts(:, 1), name), 1);
assert(~isempty(which), 'the reference has no text %s', name);
text = texts{which, 2};
compared(['text/' name]);
end

function sameText(name, text)
assert(strcmp(regexprep(text, '\n+$', ''), messageOf(name)), 'the text %s is not R''s: %s', name, text);
end

function text = warningOf(call)
% The warning that a call gives ('' for none)
lastwarn('');
before = warning('off', 'bartmachine:newData');
more = warning('off', 'bartmachine:permutations');
restore = onCleanup(@() warning([before; more]));
warning('on', 'bartmachine:newData');
warning('on', 'bartmachine:permutations');
call();
text = lastwarn();
end

function n = threadsOf()
n = str2double(getenv('BARTMACHINE_THREADS'));
if isnan(n), n = 2; end
end

function X = rowsOf(X, rows)
names = fieldnames(X);
for i = 1:numel(names), X.(names{i}) = X.(names{i})(rows); end
end

function p = predictionOf(model, X)
p = model.predict(rowsOf(X, 1:9));
end

function g = gridOf(kind)
g = {'NumTreesCvs', [5 10], 'KCvs', [2 3], 'KFolds', 3};
if strcmp(kind, 'regression'), g = [g, {'NuQCvs', [3 0.9; 10 0.75]}]; end
end

function found = foundBy(cv, prediction)
% Everything of the second result of fitCv under the names of the reference
found = columnsOf(cv.CvStats);
if ~isempty(cv.CvTrials)
    trials = columnsOf(cv.CvTrials);
    names = fieldnames(trials);
    for i = 1:numel(names), found.(['trial_' names{i}]) = trials.(names{i}); end
end
found.folds = cv.Folds;
found.prediction = prediction;
end

function s = columnsOf(t)
s = t;
if ~isstruct(t), s = table2struct(t, 'ToScalar', true); end
end

% ---- the tests

function kFold(kind)
ref = reference(kind);
for run = {{'k_fold', 2, 1}, {'k_fold', 2, 3}, {'k_fold_one_chain', [], 2}}
    options = ref.options;
    options{find(strcmp(options, 'NumChains')) + 1} = run{1}{2};  % [] is the default
    cv = bartmachine.kFoldCv(ref.X, ref.y, [], options{:}, 'KFolds', 5, 'NumThreads', run{1}{3});
    found = cv;
    found.y_hat = cv.Predictions;
    found.folds = cv.Folds;
    sameAll(kind, run{1}{1}, found);
    assert(cv.Best == 1);
    if ref.classification
        assert(isequal(cv.oos_error, cv.brier_score) && isequal(cv.Classes, [1 0]) && isequal(size(cv.confusion_matrix), [3 3]));
    else
        assert(isequal(cv.oos_error, cv.rmse));
    end
end
cv = bartmachine.kFoldCv(ref.X, ref.y, struct('K', [2 3], 'NumTrees', [5 10]), ref.options{:}, 'KFolds', 3);
[~, best] = min(cv.oos_error);
assert(isequal(size(cv.oos_error), [1 4]) && cv.Best == best);
if ref.classification
    assert(isequal(size(cv.confusion_matrix), [3 3 4]));
    logs = bartmachine.kFoldCv(ref.X, ref.y, [], ref.options{:}, 'KFolds', 3, 'LossFunction', 'log');
    assert(isequal(logs.oos_error, logs.log_loss));
    expectError(@() bartmachine.kFoldCv(ref.X, ref.y, [], ref.options{:}, 'LossFunction', 'other'), 'LossFunction must be one of', 'bartmachine:invalid');
    for loss = {'rmse', 'log_density'}
        expectError(@() bartmachine.kFoldCv(ref.X, ref.y, [], ref.options{:}, 'LossFunction', loss{1}), 'for regression', 'bartmachine:invalid');
    end
    expectError(@() bartmachine.kFoldCv(ref.X, ref.y, [], ref.options{:}, 'Heteroskedastic', true), 'numeric response', 'bartmachine:invalid');
else
    for run = {{'k_fold_density', {}}, {'k_fold_hetero', {'Heteroskedastic', true, 'NumVarianceTrees', 5}}, ...
               {'k_fold_hetero_prior', {'Heteroskedastic', true, 'NumVarianceTrees', 5, 'VariancePriorSd', 0.5}}}
        cv = bartmachine.kFoldCv(ref.X, ref.y, [], ref.options{:}, 'KFolds', 5, 'NumThreads', threadsOf(), 'LossFunction', 'log_density', run{1}{2}{:});
        found = cv;
        found.y_hat = cv.Predictions;
        found.folds = cv.Folds;
        sameAll(kind, run{1}{1}, found);
        assert(isequal(cv.oos_error, -cv.log_density) && isequal(size(cv.pointwise_log_density), [60 1]));
    end
    cv = bartmachine.kFoldCv(ref.X, ref.y, [], ref.options{:}, 'KFolds', 3, 'LossFunction', 'rmse');
    assert(~isfield(cv, 'log_density') && ~isfield(cv, 'pointwise_log_density'));
end
end

function searches(kind)
ref = reference(kind);
loss = 'log';
if ~ref.classification, loss = []; end
cases = {'cv', {}; 'cv_more', {'AlphaCvs', [0.95 0.5], 'NumCutsCvs', [0 20], 'CvChainShare', 0.5, 'LossFunction', loss}; ...
         'random', {'Search', 'random', 'SearchBudget', 6}; 'halving', {'Search', 'halving', 'SearchBudget', 6}; ...
         'bayesopt', {'Search', 'bayesopt', 'SearchBudget', 6}; 'cv_flags', {'SampleKCvs', [false true], 'SparseCvs', [true false]}; ...
         'flags_random', {'SampleKCvs', [false true], 'SparseCvs', [true false], 'Search', 'random', 'SearchBudget', 2}};
if ~ref.classification
    noise = {'HeteroskedasticCvs', [false true], 'NumVarianceTrees', 5};
    cases = [cases; {'cv_density', {'LossFunction', 'log_density'}; 'density_bayesopt', {'LossFunction', 'log_density', 'Search', 'bayesopt', 'SearchBudget', 6}; ...
                     'cv_hetero', noise; 'hetero_random', [noise, {'Search', 'random', 'SearchBudget', 2, 'LossFunction', 'rmse'}]; ...
                     'cv_hetero_prior', [noise, {'VariancePriorSd', 0.5}]; ...
                     'cv_all_hetero', {'Heteroskedastic', true, 'NumVarianceTrees', 5}}];
end
grid = gridOf(kind);
for i = 1:size(cases, 1)
    shares('reset');
    [model, cv] = deal([]);  % what evalc assigns must exist before
    text = evalc('[model, cv] = bartmachine.bartMachineCV(ref.X, ref.y, ref.options{:}, grid{:}, cases{i, 2}{:}, ''NumThreads'', 2, ''Progress'', @shares);');
    seen = shares('get');
    assert(isempty(text) && ~isempty(seen) && issorted(seen) && seen(1) >= 0 && seen(end) <= 1);
    tried = columnsOf(cv.CvStats);
    trees = model;
    prediction = predictionOf(model, ref.X);
    if strcmp(cases{i, 1}, 'cv_all_hetero') || (isfield(tried, 'heteroskedastic') && tried.heteroskedastic(1) == 1)
        assert(isa(model, 'bartmachine.ExtendedModel') && model.Heteroskedastic);
        trees = treeModel(model);
        prediction = prediction.mean;
    end
    assert(isa(trees, 'bartmachine.BartModel') && trees.Classification == ref.classification);
    sameAll(kind, cases{i, 1}, foundBy(cv, prediction));
    assert(isempty(cv.CvTrials) == ~any(strcmp('Search', cases{i, 2}(1:2:end))) && trees.NumTrees == cv.CvStats.num_trees(1));
end
% the folds given are the folds used
[model, cv] = bartmachine.bartMachineCV(ref.X, ref.y, ref.options{:}, grid{:}, 'KFolds', [], 'FoldsVec', cv.Folds);
sameAll(kind, 'cv', foundBy(cv, predictionOf(model, ref.X)));
end

function fitCvPrints(kind)
ref = reference(kind);
o = [ref.options, gridOf(kind), {'NumThreads', threadsOf(), 'Verbose', true}];
cases = {'cv', {}; 'cv_random', {'AlphaCvs', [0.95 0.5], 'NumCutsCvs', [0 20], 'Search', 'random', 'SearchBudget', 3}; ...
         'cv_flags', {'SampleKCvs', [false true], 'SparseCvs', [true false]}; ...
         'flags_random', {'SampleKCvs', [false true], 'SparseCvs', [true false], 'NumCutsCvs', [0 20], 'Search', 'random'}};
if ~ref.classification
    noise = {'HeteroskedasticCvs', [false true], 'NumVarianceTrees', 5};
    cases = [cases; {'cv_hetero', noise; 'hetero_random', [noise, {'NumCutsCvs', [0 20], 'Search', 'random', 'LossFunction', 'rmse'}]}];
end
for i = 1:size(cases, 1)
    cv = [];
    text = evalc('[~, cv] = bartmachine.bartMachineCV(ref.X, ref.y, o{:}, cases{i, 2}{:});');
    % R's lines about the settings, and then what R prints of the model with the chosen one
    cuts = cv.CvStats.num_cuts(1);
    if isnan(cuts), cuts = 0; end
    best = {'NumTrees', cv.CvStats.num_trees(1), 'NumCuts', cuts, 'Verbose', true};
    fitted = evalc('bartmachine.bartMachine(ref.X, ref.y, ref.options{:}, best{:});');
    sameText([kind '.' cases{i, 1}], withoutEnd(text, fitted));
end
end

function text = withoutEnd(text, last)
assert(~isempty(last) && numel(text) > numel(last) && strcmp(text(end - numel(last) + 1:end), last), 'the text does not end with that of the fit: %s', text);
text = text(1:end - numel(last));
end

function fitCvRefusals()
ref = reference('regression');
fitCv = @(varargin) bartmachine.bartMachineCV(ref.X, ref.y, ref.options{:}, varargin{:});
expectError(@() fitCv('SearchBudget', 3), 'search_budget', 'bartmachine:invalid');
expectError(@() fitCv('KFolds', 1), 'num_folds', 'bartmachine:invalid');
expectError(@() fitCv('FoldsVec', [1 2]), '.', 'bartmachine:invalid');
expectError(@() fitCv('Search', 'other'), 'Search must be one of', 'bartmachine:invalid');
expectError(@() fitCv('KCvs', 'a'), 'KCvs must be numbers', 'bartmachine:type');
expectError(@() fitCv('NuQCvs', [3 10 2]), 'row \[nu q\] per pair', 'bartmachine:type');
expectError(@() fitCv('NoSuchOption', 1), 'there is no option');
expectError(@() fitCv('Progress', @(share) false), 'stopped', 'bartmachine:interrupted');
expectError(@() fitCv('Progress', @(share) error('oh no')), 'oh no', 'bartmachine:progress');
expectError(@() fitCv('Heteroskedastic', true, 'HeteroskedasticCvs', [false true]), 'not both', 'bartmachine:invalid');
two = reference('classification');
expectError(@() bartmachine.bartMachineCV(two.X, two.y, two.options{:}, 'NuQCvs', [3 0.9]), 'regression only', 'bartmachine:invalid');
for given = {{'LossFunction', 'rmse'}, {'LossFunction', 'log_density'}, {'Heteroskedastic', true}, {'HeteroskedasticCvs', [false true]}}
    expectError(@() bartmachine.bartMachineCV(two.X, two.y, two.options{:}, given{1}{:}), 'for regression', 'bartmachine:invalid');
end
end

function selection(kind)
ref = reference(kind);
options = ref.options;
which = find(strcmp(options, 'Classification'));
options([which, which + 1]) = [];  % it is given beside the options of the models
% two threads, as the reference has: the models that select have a chain per thread for classification
call = {'Model', options, 'NumThreads', 2, 'Classification', ref.classification};
s = bartmachine.varSelectionByPermute(ref.X, ref.y, call{:}, 'NumReplicates', 2, 'NumPermutations', 39, 'NumTrees', 10);
chosen = [ismember(s.Features(:), s.Local(:)), ismember(s.Features(:), s.GlobalMax(:)), ismember(s.Features(:), s.GlobalSe(:))];
sameAll(kind, 'select', struct('inclusion', s.InclusionProportions, 'chosen', double(chosen), 'local_cutoffs', s.LocalCutoffs, ...
                               'global_max_cutoff', s.GlobalMaxCutoff, 'global_se_cutoffs', s.GlobalSeCutoffs));
s = bartmachine.varSelectionByPermuteCv(ref.X, ref.y, call{:}, 'KFolds', 3, 'NumReplicates', 2, 'NumPermutations', 39, 'NumTrees', 10, 'NumTreesFinal', 10);
rule = find(strcmp(s.BestMethod, {'local', 'global_max', 'global_se'}));
[~, numbers] = ismember(s.ImportantVars, s.Features);
sameAll(kind, 'selection', struct('error_by_method', s.ErrorByMethod, 'best_method', rule - 1, 'important_vars_cv', numbers - 1));
assert(isequal(size(s.ErrorByMethod), [3 3]) && isequal(size(s.Chosen), [numel(s.Features) 3]) && isequal(unique(s.Folds)', 1:3));
assert(isequal(sort(numbers(:))', find(s.Chosen(:, rule))'));
expectError(@() bartmachine.varSelectionByPermuteCv(ref.X, ref.y, call{:}, 'KFolds', 1), 'num_folds', 'bartmachine:invalid');
expectError(@() bartmachine.varSelectionByPermuteCv(ref.X, ref.y, call{:}, 'Progress', @(share) false), 'stopped', 'bartmachine:interrupted');
end

function counts(kind)
ref = reference(kind);
model = bartmachine.bartMachine(ref.X, ref.y, ref.options{:}, 'NumThreads', threadsOf());
same(kind, 'tree_counts', model.getVarCountsOverChain('Type', 'trees'));
same(kind, 'tree_shares', model.getVarPropsOverChain('Type', 'trees'));
same(kind, 'split_shares', model.getVarPropsOverChain());
same(kind, 'split_probs', model.splitProbabilities());
same(kind, 'split_concentrations', model.splitConcentrations());
record = model.samplerRecord();
assert(isequal(size(model.splitConcentrations()), [record.NumIterations + 1, 2]) && isequal(size(model.splitProbabilities()), size(model.Features)));
loaded = bartmachine.bartMachineLoad(ref.path);
expectError(@() loaded.splitProbabilities(), 'loaded', 'bartmachine:invalid');
uniform = bartmachine.bartMachine(ref.X, ref.y, ref.options{:}, 'Sparse', false);
expectError(@() uniform.splitConcentrations(), 'Sparse', 'bartmachine:invalid');
end

function scaledWeights()
ref = reference('regression');
model = bartmachine.bartMachine(ref.X, ref.y, ref.options{:}, 'NumThreads', threadsOf());
new = rowsOf(ref.X, 1:9);
same('regression', 'scaled_weights', model.getProjectionWeights(ref.X, new, 'RegressionKludge', true, 'Y', ref.y), 1e-10);
expectError(@() model.getProjectionWeights(ref.X, new, 'RegressionKludge', true), 'needs Y', 'bartmachine:invalid');
expectError(@() model.getProjectionWeights(ref.X, new, 'RegressionKludge', true, 'Y', ref.y(2:end)), '59 values', 'bartmachine:invalid');
two = reference('classification');
model = bartmachine.bartMachineLoad(two.path);
expectError(@() model.getProjectionWeights(two.X, new, 'RegressionKludge', true, 'Y', two.y), 'regression', 'bartmachine:invalid');
end

function newDataWarnings()
for kind = {'regression', 'classification'}
    ref = reference(kind{1});
    model = bartmachine.bartMachineLoad(ref.path, 'Classes', classesOf(ref));
    known = rowsOf(ref.X, 1:9);
    new = rowsOf(ref.X, 1:3);
    new.group = {'violet'; 'blue'; 'red'};
    new.extra = [1; 2; 3];
    calls = {@(X, varargin) model.predict(X, varargin{:}), @(X, varargin) model.bartMachineGetPosterior(X, varargin{:}), ...
             @(X, varargin) model.calcCredibleIntervals(X, varargin{:}), @(X, varargin) bartmachine.predictBartMachineArr({model, model}, X, varargin{:}), ...
             @(X, varargin) model.calcPredictionIntervals(X, varargin{:})};
    if ref.classification, calls{5} = @(X, varargin) model.predictClass(X, varargin{:}); end
    for i = 1:numel(calls)
        sameText([kind{1} '.new_data'], warningOf(@() calls{i}(new, 'Verbose', true)));
        assert(isempty(warningOf(@() calls{i}(new))) && isempty(warningOf(@() calls{i}(known, 'Verbose', true))));
    end
end
matrix = bartmachine.bartMachine([1:20; 20:-1:1]', (1:20)', 'NumTrees', 2, 'NumBurnIn', 2, 'NumSamples', 2, 'NumChains', 1);
assert(isempty(warningOf(@() matrix.predict([1 2], 'Verbose', true))));
end

function classes = classesOf(ref)
classes = [];
if ref.classification, classes = [0 1]; end
end

function fitPrints()
for kind = {'regression', 'classification'}
    ref = reference(kind{1});
    model = [];
    text = evalc('model = bartmachine.bartMachine(ref.X, ref.y, ref.options{:}, ''Verbose'', true);');
    sameText([kind{1} '.fit'], text);
    assert(isequal(model.toBytes(), ref.bytes));
    assert(isempty(evalc('bartmachine.bartMachine(ref.X, ref.y, ref.options{:});')));
    more = {'NumTrees', 7, 'DispersedStarts', true, 'Thin', 2, 'NumCuts', 20, 'Verbose', true};
    if ~ref.classification, more = [more, {'SigSqEst', 2}]; end
    sameText([kind{1} '.fit_all'], evalc('bartmachine.bartMachine(ref.X, ref.y, ref.options{:}, more{:});'));
end
labels = {'no'; 'yes'};
labels = labels(1 + (ref.y == 1));
text = evalc('bartmachine.bartMachine(ref.X, labels, ref.options{:}, ''PositiveClass'', ''no'', ''Verbose'', true);');
assert(~isempty(strfind(text, 'where "no" is considered the target level')));
ref = reference('regression');
sameText('few_rows.fit', evalc('bartmachine.bartMachine(rowsOf(ref.X, 1:4), ref.y(1:4), ref.options{:}, ''NumTrees'', 5, ''Verbose'', true);'));
text = evalc('bartmachine.bartMachine(ref.X, int32(ref.y), ref.options{:}, ''Verbose'', true);');
assert(~isempty(strfind(text, 'The response y is integer')));
end

function tooFewPermutations()
texts = messages();
for name = texts(strncmp(texts(:, 1), 'permutations.', 13), 1)'
    given = sscanf(strrep(name{1}(14:end), '_', ' '), '%f');
    sameText(name{1}, bartmachine.internal.utf8text(bartmachine.internal.bartmex('permutations_warning', given(1), given(2))));
end
assert(isempty(bartmachine.internal.bartmex('permutations_warning', 19, 0.05)));
[X, y, options] = small();
few = {'Model', options(1:end - 2), 'NumThreads', threadsOf(), 'NumReplicates', 1, 'NumPermutations', 2, 'NumTrees', 5};
assert(~isempty(strfind(warningOf(@() bartmachine.varSelectionByPermute(X, y, few{:}, 'Verbose', true)), 'use at least 19 permutations')));
assert(isempty(warningOf(@() bartmachine.varSelectionByPermute(X, y, few{:}))));
text = warningOf(@() bartmachine.varSelectionByPermuteCv(X, y, few{:}, 'KFolds', 2, 'NumTreesFinal', 5, 'Verbose', true));
assert(~isempty(strfind(text, 'use at least 19 permutations')));
end

function [X, y, options] = threeClasses()
d = readColumns(fullfile(referenceFolder('multiclass'), 'data.csv'));
num = @(name) cellfun(@(t) sscanf(t, '%f'), d.(name));
X = struct('x1', num('x1'), 'x2', num('x2'), 'g', {d.g});
y = d.y;
options = {'NumTrees', 10, 'NumBurnIn', 50, 'NumSamples', 100, 'NumChains', 2, 'Seed', 7, 'NumThreads', threadsOf()};
end

function multiclassDiagnostics()
[X, y, options] = threeClasses();
methods = {'sequential', {'ClassOrder', {'lo', 'mid', 'hi'}}; 'probit_independent', {}; 'probit', {'ReferenceClass', 'lo'}};
for i = 1:3
    model = bartmachine.bartMachineMulticlass(X, y, 'MulticlassMethod', methods{i, 1}, methods{i, 2}{:}, options{:});
    d = model.bartMachineConvergenceDiagnostics(X, 'NumRows', 4);
    sameAll('multiclass', ['convergence_' methods{i, 1}], d.Results);
    sameText(['multiclass.convergence_' methods{i, 1}], d.text());
    assert(strcmp(evalc('disp(d)'), d.text()));
    assert(numel(d.Results.class) == numel(d.Results.rhat) && isequal(unique(d.Results.class)', 1:3));
    some = model.bartMachineConvergenceDiagnostics(X, 'Rows', [1 90]);
    assert(isequal(some.Results.rows(:)', [1 90]));
    expectError(@() model.bartMachineConvergenceDiagnostics(X, 'Rows', 0), '.', 'bartmachine:invalid');
    loaded = bartmachine.fromBytes(model.toBytes());
    expectError(@() loaded.bartMachineConvergenceDiagnostics(X, 'NumRows', 4), 'no record', 'bartmachine:invalid');
    new = X;
    new.extra = X.x1;
    calls = {@(A, varargin) model.predict(A, varargin{:}), @(A, varargin) model.predictClass(A, varargin{:}), ...
             @(A, varargin) model.bartMachineGetPosterior(A, varargin{:}), @(A, varargin) model.calcCredibleIntervals(A, varargin{:})};
    for c = 1:numel(calls)
        assert(~isempty(strfind(warningOf(@() calls{c}(new, 'Verbose', true)), 'extra')));
        assert(isempty(warningOf(@() calls{c}(new))) && isempty(warningOf(@() calls{c}(X, 'Verbose', true))));
    end
end
end

function multiclassCv()
[X, y, options] = threeClasses();
sameText('multiclass.fit', evalc('bartmachine.bartMachine(X, y, options{:}, ''Verbose'', true);'));
assert(isempty(evalc('bartmachine.bartMachine(X, y, options{:});')));
grid = {'NumTreesCvs', [5 10], 'KCvs', [1 2], 'KFolds', 3};
for threads = [1 3]
    [model, cv] = deal([]);
    text = evalc('[model, cv] = bartmachine.bartMachineCV(X, y, options{:}, grid{:}, ''NumThreads'', threads, ''Verbose'', true);');
    sameText('multiclass.cv', withoutEnd(text, sprintf('%s\n', messageOf('multiclass.fit'))));
    assert(isa(model, 'bartmachine.MulticlassModel') && isempty(cv.CvTrials));
    sameAll('multiclass', 'cv', foundBy(cv, predictionOf(model, X)));
end
sequential = bartmachine.bartMachineCV(X, y, options{:}, grid{:}, 'MulticlassMethod', 'sequential');
assert(strcmp(sequential.Method, 'sequential'));
expectError(@() bartmachine.bartMachineCV(X, y, options{:}, 'Search', 'random'), 'grid', 'bartmachine:invalid');
expectError(@() bartmachine.bartMachineCV(X, y, options{:}, grid{:}, 'Progress', @(share) false), 'stopped', 'bartmachine:interrupted');
end

function modelsBuiltOnTheFits()
[X, y, options] = small();
X = struct('x1', X(:, 1), 'x2', X(:, 2), 'x3', X(:, 3));
new = X;
new.extra = X.x1;
n = numel(y);
z = double(X.x2 > 0.5);
causal = [];
assert(isempty(evalc('causal = bartmachine.bartMachineCausal(X, z, y, options{:}, ''Verbose'', true);')));  % as R
hurdle = bartmachine.bartMachineHurdle(X, max(y - 1.5, 0), options{:});
survival = bartmachine.bartMachineSurvival(X, 1 + abs(y), z, options{:}, 'NumTimePoints', 4);
recurrent = bartmachine.bartMachineRecurrent(X, repmat({[1 2]}, n, 1), repmat(5, n, 1), options{:}, 'NumTimePoints', 4);
calls = {@(A, varargin) causal.predict(A, varargin{:}), @(A, varargin) hurdle.predict(A, 'Seed', 1, varargin{:}), ...
         @(A, varargin) survival.predict(A, varargin{:}), @(A, varargin) survival.bartMachineHazardRatio(A, X, varargin{:}), ...
         @(A, varargin) recurrent.predict(A, repmat({1}, n, 1), repmat(5, n, 1), varargin{:})};
for i = 1:numel(calls)
    assert(~isempty(strfind(warningOf(@() calls{i}(new, 'Verbose', true)), 'extra')));
    assert(isempty(warningOf(@() calls{i}(new))) && isempty(warningOf(@() calls{i}(X, 'Verbose', true))));
end
end

function everythingWasCompared()
% runs last: every number and text of the reference was compared by the tests above
texts = messages();
want = cellfun(@(name) ['text/' name], texts(:, 1)', 'UniformOutput', false);
for kind = {'regression', 'classification', 'multiclass'}
    file = numbersOf(kind{1});
    want = [want, cellfun(@(name) [kind{1} '/' name], file.Names, 'UniformOutput', false)]; %#ok<AGROW>
end
left = setdiff(want, compared());
assert(isempty(left), 'not compared: %s', strjoin(left, ', '));
end
