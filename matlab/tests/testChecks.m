function tests = testChecks()
%TESTCHECKS The checks of the assumptions about the noise, the numbers of R's summary(), tidy(), glance() and augment(), and the messages of the
%extended models, against bindings/reference/checks (what R gives: make_checks_reference.R): numbers with isequaln, but R's own shapiro.test() and
%t.test() to 1e-9, and texts exactly.
tests = {@checksOfTheNoise, @checkWithMissingValues, @checkRefusals, @summaryRegression, @summaryClassification, @mixed, @mixedClass, @censored, @ordinal, ...
         @heteroskedastic, @summaryMulticlass, @tidyAndAugmentCausal, @causalForestMessages, @howTheEngineWasBuilt, @messagesWithMoreOptions, ...
         @plotOfAnExtendedModel, @tidyAndAugmentForest, @heldOutErrors, @heldOutErrorsExtended};
end

function summaryRegression(), summaryTidyGlance('regression'); end
function summaryClassification(), summaryTidyGlance('classification'); end

% ---- the reference

function want = numbersOf(name)
% A struct with a field per result: the first dot of a name is two underscores, the others are one
lines = regexp(strtrim(fileread(fullfile(referenceFolder('checks'), [name '.txt']))), '\r?\n', 'split');
want = struct();
for i = 1:numel(lines)
    parts = regexp(strtrim(lines{i}), ' ', 'split');
    values = nan(numel(parts) - 1, 1);
    for j = 2:numel(parts)
        if ~strcmp(parts{j}, 'nan'), values(j - 1) = sscanf(parts{j}, '%f'); end
    end
    at = regexp(parts{1}, '\.', 'once');
    if isempty(at), at = numel(parts{1}) + 1; end
    key = parts{1}(1:at - 1);
    if at < numel(parts{1}), key = [key '__' strrep(parts{1}(at + 1:end), '.', '_')]; end
    want.(key) = values;
end
end

function text = textOf(name)
parts = regexp(['~' strrep(fileread(fullfile(referenceFolder('checks'), 'messages.txt')), sprintf('\r'), '')], '(?:^~|\n)== ', 'split');
for i = 2:numel(parts)
    line = find(parts{i} == sprintf('\n'), 1);
    if strcmp(parts{i}(1:line - 1), name)
        text = regexprep(parts{i}(line + 1:end), '\n+$', '');
        return
    end
end
error('the reference has no text %s', name);
end

function d = data()
columns = readColumns(fullfile(referenceFolder('wrappers'), 'data.csv'));
num = @(name) cellfun(@(t) sscanf(t, '%f'), columns.(name));
d = struct('X', struct('x1', num('x1'), 'x2', num('x2'), 'g', {columns.g}), 'y', num('y'), 'time', num('time'), 'event', num('event'), 'treatment', num('treatment'));
end

function model = fitted(kind)
ref = reference(kind);
model = bartmachine.bartMachine(ref.X, ref.y, ref.options{:}, 'NumThreads', 2);
end

function near(a, b), assert(numel(a) == numel(b) && all(abs(a(:) - b(:)) <= 1e-9 * abs(b(:)))); end

function sameCheck(name, check, kind)
if nargin < 3, kind = 'regression'; end
want = numbersOf(kind);
normality = strncmp(name, 'normality', 9);
names = {'breusch_pagan', 'white', 'bart', 'ljung_box', 'durbin_watson', 'bart_order', 'groups', 'bart_groups', 'morans_i', 'bart_coordinates', ...
         'shapiro_wilk', 't_test_mean_zero'};
[~, codes] = ismember(check.Table.test, names);
assert(isequal(codes(:) - 1, want.([name '__test'])));
for column = {'statistic', 'df', 'p_value', 'n'}
    key = [name '__' column{1}];
    if strcmp(column{1}, 'df') && normality
        assert(~isfield(want, key));
    elseif normality
        near(check.Table.(column{1}), want.(key));
    else
        assert(isequaln(check.Table.(column{1}), want.(key)), '%s is not R''s', key);
    end
end
if strcmp(kind, 'regression')
    assert(isequal(check.Residuals, want.([name '__residuals'])));
else  % the sum of the parts of the model, which R adds in another order
    assert(max(abs(check.Residuals(:) - want.([name '__residuals']))) < 1e-12);
end
end

function sameList(kind, name, s)
% Every number of the reference is in the struct, and nothing else but what is no number of R's list
want = numbersOf(kind);
keys = fieldnames(want);
keys = keys(strncmp(keys, [name '__'], numel(name) + 2));
assert(~isempty(keys));
found = cellfun(@(key) key(numel(name) + 3:end), keys, 'UniformOutput', false);
others = setdiff(fieldnames(s), [found; {'version'; 'pred_type'; 'rhat_of'; 'time_to_build'; 'num_cores'; 'multiclass_method'; 'classes'}]);
assert(isempty(others), 'R does not give %s', strjoin(others(:)', ', '));
for i = 1:numel(keys)
    values = double(s.(found{i}));
    if any(strcmp(found{i}, {'normality_p_val', 'zero_mean_p_val'})), near(values, want.(keys{i}));
    else, assert(isequaln(values(:), want.(keys{i})), '%s is not R''s', keys{i}); end
end
end

% ---- the tests

function checksOfTheNoise()
ref = reference('regression');
want = numbersOf('regression');
model = fitted('regression');
small = {'NumPermutations', 19, 'NumTrees', 5, 'Seed', 3};
check = checkAssumptionHomoskedasticity(model, ref.X, 'Plot', false, small{:});
sameCheck('homoskedasticity', check);
assert(max(abs(ref.y - check.Fitted - check.Residuals)) < 1e-12);
sameCheck('homoskedasticity_folds', checkAssumptionHomoskedasticity(model, ref.X, 'Plot', false, 'Residuals', 'out_of_fold', 'KFolds', 4, small{:}));
white = checkAssumptionHomoskedasticity(model, ref.X, 'Plot', false, 'Tests', 'white', small{:});
assert(isequal(white.Table.p_value, want.homoskedasticity__p_value(2)));
structures = {'Order', want.order, 'Groups', ref.X.group, 'Coordinates', [ref.X.x1 ref.X.x2]};
small = {'NumPermutations', 99, 'BartPermutations', 19, 'NumTrees', 5, 'Seed', 4};
check = checkAssumptionIndependence(model, structures{:}, small{:});
sameCheck('independence', check);
assert(isequal(check.Table.structure(:)', {'order', 'order', 'order', 'groups', 'groups', 'coordinates', 'coordinates'}));
sameCheck('independence_some', checkAssumptionIndependence(model, structures{:}, 'Tests', {'morans_i', 'ljung_box'}, 'MaxLag', 3, 'KNeighbors', 4, small{:}));
sameCheck('normality', checkAssumptionErrorNormality(model, 'Plot', false));
end

function plotsOfTheChecks()
set(0, 'DefaultFigureVisible', 'off');
ref = reference('regression');
model = fitted('regression');
want = numbersOf('regression');
before = numel(get(0, 'children'));
[check, fig, ax] = checkAssumptionErrorNormality(model);  % by default with the plot
sameCheck('normality', check);
assert(isscalar(ax) && any(strcmp(get(fig, 'type'), 'figure')) && titled(ax, 'Assessment of Normality'));
close(fig);
[check, fig, ax] = checkAssumptionErrorNormality(model, 'Plot', false);
sameCheck('normality', check);
assert(isempty(fig) && isempty(ax));
o = {'NumPermutations', 19, 'NumTrees', 5, 'Seed', 3};
kinds = {{}, {'HeteroPlot', 'ys'}, {'Residuals', 'out_of_fold', 'KFolds', 4}};
names = {'homoskedasticity', 'homoskedasticity', 'homoskedasticity_folds'};
labels = {'Fitted', 'Actual', 'Fitted'};
for i = 1:3
    [check, fig, ax] = checkAssumptionHomoskedasticity(model, ref.X, kinds{i}{:}, o{:});
    sameCheck(names{i}, check);
    shown = get(get(ax, 'xlabel'), 'string');
    assert(isscalar(ax) && ~isempty(strfind(strjoin(reshape(cellstr(shown), 1, []), ' '), labels{i})), 'the axis is %s', strjoin(reshape(cellstr(shown), 1, []), ' '));
    points = findobj(ax, 'type', 'line', 'linestyle', 'none');
    drawn = get(points(1), 'ydata');
    assert(max(abs(sort(drawn(:)) - sort(check.Residuals))) < 1e-9);  % the residuals that were tested, also those of the folds, as in R
    against = check.Fitted;
    if i == 2, against = check.Fitted + check.Residuals; end
    at = get(points(1), 'xdata');
    assert(max(abs(sort(at(:)) - sort(against))) < 1e-9);
    close(fig);
    [~, fig, ax] = checkAssumptionHomoskedasticity(model, ref.X, kinds{i}{:}, o{:}, 'Plot', false);
    assert(isempty(fig) && isempty(ax));
end
assert(numel(get(0, 'children')) == before);
expectError(@() checkAssumptionHomoskedasticity(model, ref.X, 'HeteroPlot', 'x', o{:}), 'HeteroPlot', 'bartmachine:invalid');
old = {'checkErrorNormality', 'checkHomoskedasticity', 'checkIndependence', 'plotErrorAssumptions'};
assert(~any(ismember(old, methods(model))) && ~any(ismember(old, methods('bartmachine.ExtendedModel'))));
d = data();
mixed = bartmachine.bartMachineExtended(d.X, d.y, 'RandomIntercepts', 'g', 'NumTrees', 5, 'NumBurnIn', 5, 'NumSamples', 10, 'NumChains', 1, 'Seed', 1);
[~, fig, ax] = checkAssumptionErrorNormality(mixed);
assert(titled(ax, 'Assessment of Normality'));
close(fig);
end

function yes = titled(ax, text)
yes = ~isempty(strfind(strjoin(reshape(cellstr(get(get(ax, 'title'), 'string')), 1, []), ' '), text));
end

function checkWithMissingValues()
ref = reference('classification');
want = numbersOf('regression');
model = bartmachine.bartMachine(ref.X, want.y_missing, 'NumTrees', 10, 'NumBurnIn', 50, 'NumSamples', 100, 'NumChains', 2, 'Seed', 12, 'UseMissingData', true, ...
                        'MissingIndicators', true, 'NumThreads', 2);
sameCheck('homoskedasticity_missing', checkAssumptionHomoskedasticity(model, ref.X, 'Plot', false, 'NumPermutations', 19, 'NumTrees', 5, 'Seed', 3));
end

function checkRefusals()
ref = reference('regression');
model = fitted('regression');
expectError(@() checkAssumptionHomoskedasticity(model, ref.X, 'Plot', false, 'Tests', 'nothing'), 'Tests must be one of', 'bartmachine:invalid');
expectError(@() checkAssumptionHomoskedasticity(model, ref.X, 'Plot', false, 'Residuals', 'out_of_fold', 'KFolds', 1), 'KFolds', 'bartmachine:invalid');
expectError(@() checkAssumptionIndependence(model), 'structure', 'bartmachine:invalid');
expectError(@() checkAssumptionIndependence(model, 'Order', [1 2]), 'order', 'bartmachine:invalid');
groups = ref.X.group;
groups{1} = '';
expectError(@() checkAssumptionIndependence(model, 'Groups', groups), 'missing', 'bartmachine:invalid');
expectError(@() checkAssumptionHomoskedasticity(model, ref.X, 'Plot', false, 'Progress', @(share) false), '.', 'bartmachine:interrupted');
loaded = bartmachine.fromBytes(toBytes(model));
expectError(@() checkAssumptionHomoskedasticity(loaded, ref.X, 'Plot', false), 'loaded model', 'bartmachine:invalid');
expectError(@() checkAssumptionErrorNormality(loaded, 'Plot', false), 'loaded model', 'bartmachine:invalid');
expectError(@() checkAssumptionErrorNormality(fitted('classification'), 'Plot', false), 'regression', 'bartmachine:invalid');
end

function summaryTidyGlance(kind)
want = numbersOf(kind);
model = fitted(kind);
loaded = bartmachine.fromBytes(toBytes(model));
s = summaryValues(model);
sameList(kind, 'summary', s);
sameList(kind, 'summary_loaded', summaryValues(loaded));
assert(strcmp(s.pred_type, kind) && strcmp(s.version, bartmachine.engineVersion()));
types = {'splits', 'trees'};
names = {'tidy', 'tidy_trees'};
for i = 1:2
    t = tidy(model, 'Type', types{i});
    [~, terms] = ismember(t.term, model.Features);
    assert(isequal(terms(:) - 1, want.([names{i} '__term'])));
    assert(isequal(t.inclusion_proportion, want.([names{i} '__inclusion_proportion'])) && isequal(t.count, want.([names{i} '__count'])));
end
% R's bart_predict_for_test_data(), of the training data, whose errors R's summary() has
ref = reference(kind);
r = bartPredictForTestData(model, ref.X, ref.y, 'NumThreads', 2);
if strcmp(kind, 'regression')
    assert(isequal(r.YHat, ref.predictions.mean) && ~isfield(r, 'PHat') && isequal(r.e, ref.y(:) - r.YHat));
    near([r.L1_err r.L2_err r.rmse r.PseudoRsq], [want.summary__L1_err want.summary__L2_err want.summary__rmse want.summary__PseudoRsq]);
else
    assert(isequal(r.PHat, ref.predictions.mean) && isequal(r.YHat, predictClass(model, ref.X)));
    confusion = reshape(want.summary__confusion_matrix, 3, 3);
    assert(isequal(r.counts, confusion(1:2, 1:2)) && r.misclassification_error == want.summary__misclassification_error);
    positive = ref.y(:) == model.Classes(2);
    e = bartmachine.classificationErrors(positive, ref.predictions.mean);
    assert(isequal([r.brier_score r.log_loss], [e.brier_score e.log_loss]));
    strict = bartPredictForTestData(model, ref.X, ref.y, 'ProbRuleClass', 0.95);
    assert(isequal(strict.YHat, predictClass(model, ref.X, 'ProbRuleClass', 0.95)) && isequal(sum(strict.counts(:, 1)), sum(ref.predictions.mean > 0.95)));
    unnamed = bartmachine.fromBytes(toBytes(model, 2));
    expectError(@() bartPredictForTestData(unnamed, ref.X, ref.y), 'no labels of its classes', 'bartmachine:invalid');
end
sameList(kind, 'glance', glance(model));
g = glance(loaded);
assert(isnan(g.nobs));
end

function text = sameErrors(kind, name, model, X, y)
% The held-out errors of data given as test data, in the list and in the text
given = {'NewData', X, 'NewY', flipud(y(:)), 'NumThreads', 2};
s = summaryValues(model, given{:});
names = fieldnames(s);
mine = strncmp(names, 'held_out', 8);
sameList(kind, name, rmfield(s, names(~mine)));
more = {};
if strcmp(name, 'errors_of_log'), more = {'unreliable_means'}; end
assert(isequal(names(~mine), [fieldnames(summaryValues(model)); more]));
text = summary(model, given{:});
assert(~isempty(strfind(text, sprintf('held-out statistics (n = %d', numel(y)))) && isempty(strfind(text, 'held-out error:')));
assert(~isempty(strfind(summary(model), 'held-out error:')));
end

function heldOutErrors()
kinds = {'regression', 'classification'};
for k = 1:2
    ref = reference(kinds{k});
    model = fitted(kinds{k});
    lines = @(t) strjoin(regexprep(regexp(strtrim(t), '\r?\n', 'split'), '^built in.*$', ''), '|');
    text = sameErrors(kinds{k}, 'errors', model, ref.X, ref.y);
    assert(strcmp(lines(text), lines(fileread(fullfile(referenceFolder(kinds{k}), 'summary_held_out.txt')))), 'the text is not R''s: %s', text);
    s = summaryValues(model);
    assert(strcmp(s.rhat_of, 'f(x)'));
    expectError(@() summary(model, 'NewData', ref.X), 'both NewData and NewY', 'bartmachine:invalid');
    expectError(@() summary(model, 'NewData', ref.X, 'NewY', ref.y(2:end)), 'one value for every row', 'bartmachine:invalid');
end
end

function heldOutErrorsExtended()
d = data();
o = {'NumTrees', 10, 'NumBurnIn', 50, 'NumSamples', 100, 'NumChains', 2, 'Seed', 7, 'NumThreads', 2};
names = {'low'; 'mid'; 'high'};
level = names(1 + (d.y > 0.8) + (d.y > 1.6));
sameErrors('extended', 'errors_mixed', bartmachine.bartMachineExtended(d.X, d.y, 'LinearCovariates', 'x2', 'RandomIntercepts', 'g', o{:}), d.X, d.y);
sameErrors('extended', 'errors_mixed_class', bartmachine.bartMachineExtended(d.X, d.event, 'Classification', true, 'RandomIntercepts', 'g', o{:}), d.X, d.event);
sameErrors('extended', 'errors_ordinal', bartmachine.bartMachineOrdinal(d.X, level, 'Levels', names, 'LinearCovariates', 'x2', o{:}), d.X, level);
sameErrors('extended', 'errors_heteroskedastic', bartmachine.bartMachineExtended(d.X, d.y, 'Heteroskedastic', true, 'NumVarianceTrees', 5, o{:}), d.X, d.y);
text = sameErrors('extended', 'errors_of_log', bartmachine.bartMachine(d.X, d.time, 'ResponseTransform', 'log', o{:}), d.X, d.time);
assert(~isempty(strfind(text, 'on the scale of y')));
censored = bartmachine.bartMachineExtended(d.X, log(d.time), 'Censored', d.event == 0, o{:});
assert(isempty(strfind(summary(censored), 'held-out error:')));
expectError(@() summary(censored, 'NewData', d.X, 'NewY', d.y), 'censored', 'bartmachine:invalid');
end

function extended(name, fit)
model = [];
said = evalc('model = fit({''NumTrees'', 10, ''NumBurnIn'', 50, ''NumSamples'', 100, ''NumChains'', 2, ''Seed'', 7, ''NumThreads'', 2, ''Verbose'', true});');
assert(strcmp(regexprep(said, '\n+$', ''), textOf(name)), 'the messages of %s are not R''s: %s', name, said);
quiet = evalc('fit({''NumTrees'', 10, ''NumBurnIn'', 50, ''NumSamples'', 100, ''NumChains'', 2, ''Seed'', 7, ''NumThreads'', 2});');
assert(isempty(quiet), 'something is printed without Verbose: %s', quiet);
if any(strcmp(name, {'mixed', 'censored', 'heteroskedastic'}))
    sameCheck(['normality_' name], checkAssumptionErrorNormality(model, 'Plot', false), 'extended');
else
    expectError(@() checkAssumptionErrorNormality(model, 'Plot', false), 'regression', 'bartmachine:invalid');
end
sameList('extended', ['summary_' name], summaryValues(model));
g = glance(model);
assert(g.nobs == 80 && isnan(g.rhat) == strcmp(name, 'ordinal') && isequal(tidy(model), tidy(treeModel(model))));
end

function mixed()
d = data();
extended('mixed', @(o) bartmachine.bartMachineExtended(d.X, d.y, 'LinearCovariates', 'x2', 'RandomIntercepts', 'g', o{:}));
end
function mixedClass()
d = data();
extended('mixed_class', @(o) bartmachine.bartMachineExtended(d.X, d.event, 'Classification', true, 'RandomIntercepts', 'g', o{:}));
end
function censored()
d = data();
logTime = sscanf(strrep(fileread(fullfile(referenceFolder('extended'), 'censored_response.txt')), 'log_time', ''), '%f');
extended('censored', @(o) bartmachine.bartMachineExtended(d.X, logTime, 'Censored', d.event == 0, o{:}));
end
function ordinal()
d = data();
names = {'low'; 'mid'; 'high'};
level = names(1 + (d.y > 0.8) + (d.y > 1.6));
extended('ordinal', @(o) bartmachine.bartMachineOrdinal(d.X, level, 'Levels', names, 'LinearCovariates', 'x2', o{:}));
end
function heteroskedastic()
d = data();
extended('heteroskedastic', @(o) bartmachine.bartMachineExtended(d.X, d.y, 'Heteroskedastic', true, 'NumVarianceTrees', 5, o{:}));
end

function summaryMulticlass()
columns = readColumns(fullfile(referenceFolder('multiclass'), 'data.csv'));
num = @(name) cellfun(@(t) sscanf(t, '%f'), columns.(name));
X = struct('x1', num('x1'), 'x2', num('x2'), 'g', {columns.g});
methods = {'sequential', 'probit_independent', 'probit'};
extra = {{'ClassOrder', {'lo', 'mid', 'hi'}}, {}, {'ReferenceClass', 'lo'}};
for i = 1:3
    model = bartmachine.bartMachineMulticlass(X, columns.y, 'MulticlassMethod', methods{i}, extra{i}{:}, 'NumTrees', 10, 'NumBurnIn', 50, 'NumSamples', 100, ...
                                              'NumChains', 2, 'Seed', 7, 'NumThreads', 2);
    s = summaryValues(model);
    sameErrors('multiclass', ['errors_' methods{i}], model, X, columns.y);
    sameList('multiclass', ['summary_' methods{i}], s);
    assert(strcmp(s.multiclass_method, methods{i}) && isequal(s.classes(:)', {'hi', 'lo', 'mid'}));
end
end

function multiclassStudies()
% importance, the permutation test and partial dependence of models of three classes, with their plots
columns = readColumns(fullfile(referenceFolder('multiclass'), 'data.csv'));
num = @(name) cellfun(@(t) sscanf(t, '%f'), columns.(name));
X = struct('x1', num('x1'), 'x2', num('x2'), 'g', {columns.g});
methods = {'sequential', 'probit_independent', 'probit'};
extra = {{'ClassOrder', {'lo', 'mid', 'hi'}}, {}, {'ReferenceClass', 'lo'}};
forests = {{'lo vs later'; 'mid vs later'}, {'hi'; 'lo'; 'mid'}, {'hi'; 'mid'}};
want = numbersOf('multiclass');
for i = 1:3
    o = [{'MulticlassMethod', methods{i}}, extra{i}, {'NumTrees', 10, 'NumBurnIn', 50, 'NumSamples', 100, 'NumChains', 2, 'Seed', 7}];
    model = bartmachine.bartMachineMulticlass(X, columns.y, o{:}, 'NumThreads', 2);
    kinds = {'importance', 'importance_trees'};
    types = {'splits', 'trees'};
    for k = 1:2
        v = investigateVarImportance(model, 'Type', types{k});
        if k == 1, assert(isequal(v, investigateVarImportance(model))); end
        key = [kinds{k} '_' methods{i}];
        order = want.([key '__term']) + 1;
        assert(isequal(v.Mean(order)', want.([key '__mean'])) && issorted(-v.Mean(order)));
        assert(isequal(reshape(v.ByForest(:, order), [], 1), want.([key '__by_forest'])) && isequal(v.Forests, forests{i}));
        loaded = investigateVarImportance(bartmachine.fromBytes(toBytes(model)), 'Type', types{k});
        assert(isequal(loaded.ByForest, v.ByForest) && isequal(loaded.Features, v.Features));
    end
    [fig, ax] = bartmachine.plot(v, 'NumVarPlot', 3);
    assert(isscalar(ax));
    close(fig);
    tests = {'test_g', {'Covariates', 'g'}; 'test_all', {}};
    for k = 1:2
        for threads = 1:2
            t = bartmachine.covImportanceTest(X, columns.y, o{:}, tests{k, 2}{:}, 'NumPermutations', 7, 'NumThreads', threads);
            key = [tests{k, 1} '_' methods{i}];
            assert(isequal(t.Fit, want.([key '__fit'])) && isequal(t.PermutedFits(:), want.([key '__permuted_fits'])) && isequal(t.PValue, want.([key '__p_value'])));
        end
    end
    [fig, ax] = bartmachine.plot(t);
    assert(isscalar(ax));
    close(fig);
    r = bartPredictForTestData(model, X, columns.y, 'NumThreads', 2);
    counts = reshape(want.(['summary_' methods{i} '__confusion_matrix']), 4, 4);  % R's, of the training data, with the errors in the margins
    assert(isequal(r.PHat, predict(model, X)) && isequal(r.YHat, predictClass(model, X)) && isequal(r.counts, counts(1:3, 1:3)));
    e = fitResults(model);
    assert(isequal([r.misclassified r.brier r.log_loss], [e.misclassified e.brier e.log_loss]));
    expectError(@() bartPredictForTestData(model, X, repmat({'top'}, 90, 1)), 'not trained on: top', 'bartmachine:invalid');
    values = want.(['pd_' methods{i} '__values']);
    pd = pdPlot(model, X, 'x1', values, 'NumThreads', 2, 'Plot', false);
    draws = pd.Averages;
    assert(isequal(pd.Values, values(:)) && isequal(size(draws), [3 100 3]) && isequal(draws(:), want.(['pd_' methods{i} '__draws'])));
    [again, fig, ax] = pdPlot(model, X, 'x1', values);
    assert(isequal(again, pd) && numel(ax) == 3);
    names = {'hi', 'lo', 'mid'};
    for k = 1:3, assert(strcmp(strjoin(cellstr(get(get(ax(k), 'title'), 'string'))', ''), names{k})); end
    close(fig);
end
expectError(@() pdPlot(model, X, 'nothing', 1), 'no feature', 'bartmachine:invalid');
expectError(@() bartmachine.covImportanceTest(X, columns.y, 'Covariates', 'nothing', o{:}), 'no column', 'bartmachine:invalid');
expectError(@() bartmachine.covImportanceTest(X, columns.y, 'StopAlpha', 0.1, o{:}), 'StopAlpha', 'bartmachine:invalid');
expectError(@() bartmachine.covImportanceTest(X, columns.y, o{:}, 'Progress', @(share) false), 'stopped', 'bartmachine:interrupted');
end

function tidyAndAugmentCausal()
want = numbersOf('causal');
model = bartmachine.bartMachineLoad(fullfile(referenceFolder('wrappers'), 'causal.bart'));
names = {'tidy', 'tidy_80'};
levels = {{}, {'ConfLevel', 0.8}};
for i = 1:2
    t = tidy(model, levels{i}{:});
    assert(isequal(t.term(:)', {'ATE', 'ATT', 'ATC'}));
    for column = {'estimate', 'std_error', 'conf_low', 'conf_high', 'n'}
        assert(isequal(t.(column{1}), want.([names{i} '__' column{1}])), '%s of %s is not R''s', column{1}, names{i});
    end
end
d = data();
expectError(@() augment(model, d.X, d.treatment), 'loaded', 'bartmachine:invalid');
fit = bartmachine.bartMachineCausal(d.X, d.treatment, d.y, 'NumTrees', 5, 'NumBurnIn', 5, 'NumSamples', 10, 'NumChains', 1, 'Seed', 7);
a = augment(fit, d.X, d.treatment);
r = fitResults(fit);
assert(isequal(a.cate, r.cate_mean(:)) && isequal(a.g, d.X.g) && isequal(a.treatment, d.treatment));
assert(isequal(a.fitted(d.treatment == 1), r.mu_1(d.treatment == 1)) && isequal(a.fitted(d.treatment == 0), r.mu_0(d.treatment == 0)));
taken = d.X;
taken.cate = d.y;
expectError(@() augment(fit, taken, d.treatment), 'cate', 'bartmachine:invalid');
end

function causalForestMessages()
d = data();
small = {'NumTrees', 5, 'NumEffectTrees', 2, 'NumBurnIn', 5, 'NumSamples', 10, 'NumChains', 1, 'Seed', 7, 'Verbose', true};
said = evalc('bartmachine.bartMachineBcf(d.X, d.treatment, d.y, small{:});');
assert(strcmp(regexprep(said, '\n+$', ''), textOf('bcf')));
said = evalc('bartmachine.bartMachineBcf(d.X, d.treatment, d.y, ''Propensity'', 0.5 * ones(80, 1), small{:});');
assert(isempty(said));
said = evalc('bartmachine.bartMachineBcf(d.X, d.treatment, d.y, small{1:end - 2});');   % without Verbose
assert(isempty(said));
end

function howTheEngineWasBuilt()
info = bartmachine.bartMachineBuildInfo();
assert(isequal(fieldnames(info)', {'version', 'compiler', 'openmp', 'kernels', 'fast_math'}));
assert(strcmp(info.version, bartmachine.engineVersion()) && isequal(info.fast_math, false));
end

function choiceOfAGpu()
bartmachine.setBartMachineGpu('off');
assert(strcmp(bartmachine.bartMachineGpuStatus(), 'CPU (no GPU was asked for)'));
bartmachine.setBartMachineGpu();
assert(~isempty(bartmachine.bartMachineGpuStatus()));
assert(isequal(fieldnames(bartmachine.bartMachineGpuDevices())', {'name', 'vendor', 'backend', 'precision', 'integrated', 'memory'}));
bartmachine.setBartMachineGpu('off');
said = '';
try
    bartmachine.setBartMachineGpu('cuda');
catch e
    said = e.message;
end
assert(~isempty(strfind(said, 'gpu must be auto, off'))); %#ok<STREMP>
end

function messagesWithMoreOptions()
d = data();
o = {'NumTrees', 10, 'NumBurnIn', 50, 'NumSamples', 100, 'NumChains', 2, 'Seed', 7, 'NumThreads', 2, 'Verbose', true};
quiet = o(1:end - 2);
upper = d.y + 0.5 * (mod((1:80)', 3) == 1); %#ok<NASGU>
names = {'low'; 'mid'; 'high'};
level = names(1 + (d.y > 0.8) + (d.y > 1.6)); %#ok<NASGU>
said = evalc('bartmachine.bartMachineExtended(d.X, d.y, ''YUpper'', upper, ''LinearCovariates'', ''x2'', o{:});');
assert(strcmp(regexprep(said, '\n+$', ''), textOf('interval')));
assert(isempty(evalc('bartmachine.bartMachineExtended(d.X, d.y, ''YUpper'', upper, ''LinearCovariates'', ''x2'', quiet{:});')));
said = evalc('bartmachine.bartMachineOrdinal(d.X, level, ''Levels'', names, ''OrdinalLink'', ''cloglog'', o{:});');
assert(strcmp(regexprep(said, '\n+$', ''), textOf('ordinal_cloglog')));
assert(isempty(evalc('bartmachine.bartMachineOrdinal(d.X, level, ''Levels'', names, ''OrdinalLink'', ''cloglog'', quiet{:});')));
o{2} = 7;
quiet{2} = 7; %#ok<NASGU>
more = {'RandomIntercepts', 'g', 'DispersedStarts', true, 'Thin', 2, 'NumCuts', 20, 'SigSqEst', 2, 'UseMissingData', true, 'MissingIndicators', true}; %#ok<NASGU>
said = evalc('bartmachine.bartMachineExtended(d.X, int32(d.event), more{:}, o{:});');
assert(strcmp(regexprep(said, '\n+$', ''), textOf('mixed_options')), 'the messages are not R''s: %s', said);
assert(isempty(evalc('bartmachine.bartMachineExtended(d.X, int32(d.event), more{:}, quiet{:});')));
end

function plotOfAnExtendedModel()
d = data();
o = {'NumTrees', 10, 'NumBurnIn', 50, 'NumSamples', 100, 'NumChains', 2, 'Seed', 7, 'NumThreads', 2};
model = bartmachine.bartMachineExtended(d.X, d.y, 'Heteroskedastic', true, 'NumVarianceTrees', 5, o{:});
for intervals = {{}, {'Intervals', 'credible'}, {'Intervals', 'prediction'}}
    [fig, ax] = plotYVsYhat(model, d.X, d.y, intervals{1}{:});
    assert(~isempty(ax) && ~isempty(get(ax(1), 'children')));
    close(fig);
end
ordered = bartmachine.bartMachineOrdinal(d.X, 1 + (d.y > 0.8) + (d.y > 1.6), 'Levels', [1 2 3], o{:});
expectError(@() plotYVsYhat(ordered, d.X, d.y), 'regression', 'bartmachine:invalid');
end

function tidyAndAugmentForest()
d = data();
lines = regexp(fileread(fullfile(referenceFolder('extended'), 'bcf.txt')), 'causal\.estimates ([^\n]*)', 'tokens', 'once');
want = sscanf(lines{1}, '%f');
model = bartmachine.bartMachineBcf(d.X, d.treatment, d.y, 'NumEffectTrees', 5, 'NumTrees', 10, 'NumBurnIn', 50, 'NumSamples', 100, 'NumChains', 2, 'Seed', 7, 'NumThreads', 2);
e = estimates(model);
assert(isequal([e.estimate(:); e.sd(:); e.lower(:); e.upper(:)], want));
t = tidy(model, 'ConfLevel', 0.95);
assert(isequal(tidy(model), t));
% R's tidy(), of a forest that leaves flagged units out: it computes the numbers from the draws
want = numbersOf('causal');
others = {'Propensity', 0.3 + 0.4 * d.X.x1, 'OverlapCut', 0.1, 'ExcludeFlagged', true, 'NumEffectTrees', 5, 'NumTrees', 10, 'NumBurnIn', 50, 'NumSamples', 100, ...
          'NumChains', 2, 'Seed', 7, 'NumThreads', 2};
flagging = bartmachine.bartMachineBcf(d.X, d.treatment, d.y, others{:});
at_80 = bartmachine.bartMachineBcf(d.X, d.treatment, d.y, others{:}, 'ConfLevel', 0.8);
found = {'forest', tidy(flagging); 'forest_80', tidy(flagging, 'ConfLevel', 0.8); 'forest_80', tidy(at_80)};
for i = 1:3
    for column = {'estimate', 'std_error', 'conf_low', 'conf_high', 'n'}
        assert(isequal(found{i, 2}.(column{1}), want.([found{i, 1} '__' column{1}])), '%s of %s is not R''s', column{1}, found{i, 1});
    end
end
narrow = tidy(model, 'ConfLevel', 0.5);
assert(all(narrow.conf_low > t.conf_low));
a = augment(model, d.X, d.treatment);
r = fitResults(model);
assert(isequal(a.cate, r.cate_mean(:)) && isequal(a.fitted(d.treatment == 1), r.mu_1(d.treatment == 1)) && isequal(a.flagged, r.flagged(:) ~= 0));
loaded = bartmachine.fromBytes(toBytes(model));
expectError(@() tidy(loaded), 'from a file', 'bartmachine:invalid');
expectError(@() augment(loaded, d.X, d.treatment), 'loaded', 'bartmachine:invalid');
end
