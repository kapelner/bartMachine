function tests = testReference()
%TESTREFERENCE The reference models, compared exactly
tests = {@regressionWith1Thread, @regressionWith4Threads, @classificationWith1Thread, @classificationWith4Threads, @regressionFileLoads, ...
         @classificationFileLoads, @tablesGiveTheSameModels, @responsesOfMatlabsClasses, @regressionVersion1Loads, @classificationVersion1Loads, @regressionArray, ...
         @classificationArray, @regressionSummary, @classificationSummary};
end

function regressionWith1Thread(), fitted('regression', 1); end
function regressionWith4Threads(), fitted('regression', 4); end
function classificationWith1Thread(), fitted('classification', 1); end
function classificationWith4Threads(), fitted('classification', 4); end
function regressionFileLoads(), loaded('regression'); end
function classificationFileLoads(), loaded('classification'); end

function regressionSummary(), summaryIsRs('regression'); end
function classificationSummary(), summaryIsRs('classification'); end

function summaryIsRs(kind)
% summary of the reference fit (1 thread) and of model.bart loaded: R's print(model), line for line, the build time masked
ref = reference(kind);
mask = @(text) regexprep(text, 'built in [0-9.]+ (secs|mins)', 'built in TIME');
folder = fileparts(ref.path);
file = @(name) mask(fileread(fullfile(folder, name)));
labels = {};
if ref.classification, labels = {'1', '0'}; end
model = bartmachine.bartMachine(ref.X, ref.y, ref.options{:}, 'NumThreads', 1);
assert(bartmachine.internal.bartmex('num_rows', model.Id) == numel(ref.y));
assert(strcmp(mask(model.summary('Labels', labels)), file('summary_fit.txt')), 'the summary of the fit is not R''s');
shown = evalc('disp(model)');
assert(strcmp(shown, model.summary()), 'disp does not show the summary');
if ref.classification
    assert(strcmp(model.summary(), model.summary('Labels', {'1', '0'})));
    assert(strcmp(mask(model.summary('Labels', labels, 'ProbRuleClass', 0.7)), file('summary_fit_prob_rule_0.7.txt')));
end
loaded = bartmachine.bartMachineLoad(ref.path);
assert(bartmachine.internal.bartmex('num_rows', loaded.Id) == 0);
assert(strcmp(mask(loaded.summary('Labels', labels)), file('summary_loaded.txt')), 'the summary of the loaded model is not R''s');
end

function regressionArray(), arrayOfModels('regression'); end
function classificationArray(), arrayOfModels('classification'); end

function arrayOfModels(kind)
% the fit and 2 replicates (R's bartMachineArr(fit, R = 3)), averaged: R's predict_bartMachineArr, bit for bit
ref = reference(kind);
models = bartmachine.bartMachineArr(ref.X, ref.y, 3, ref.options{:}, 'NumThreads', 2);
assert(numel(models) == 3 && isequal(models{1}.toBytes(), ref.bytes) && ~isequal(models{2}.toBytes(), models{3}.toBytes()));
assert(isequal(bartmachine.predictBartMachineArr(models, ref.X), ref.arrayPredictions(:)), 'the average is not R''s predict_bartMachineArr');
end

function fitted(kind, threads)
ref = reference(kind);
model = bartmachine.bartMachine(ref.X, ref.y, ref.options{:}, 'NumThreads', threads);
check(model, ref, threads);
assert(isequal(model.toBytes(), ref.bytes), 'saving does not give the bytes of model.bart');
path = [tempname() '.bart'];
model.bartMachineSave(path);
file = fopen(path, 'r');
written = fread(file, Inf, '*uint8')';
fclose(file);
delete(path);
assert(isequal(written, ref.bytes));
end

function loaded(kind)
ref = reference(kind);
model = bartmachine.bartMachineLoad(ref.path);
check(model, ref, 1);
assert(isequal(model.toBytes(), ref.bytes));
assert(isequal([model.NumTrees, model.NumSamples], [10 100]));
assert(isequal({model.Columns.Name}, {'x1', 'x2', 'group'}));
assert(isequal(model.Columns(3).Levels, {'blue', 'green', 'red'}) && isempty(model.Columns(1).Levels));
end

function regressionVersion1Loads(), loadedV1('regression'); end
function classificationVersion1Loads(), loadedV1('classification'); end

function loadedV1(kind)
% model_v1.bart, the layout of bartMachine 2.2, predicts the same, saves as version 2 and, asked to, as version 1. That of the classification, as
% model_v2.bart, has no labels: with those the user gives it saves as model.bart
ref = reference(kind);
path = strrep(ref.path, 'model.bart', 'model_v1.bart');
model = bartmachine.bartMachineLoad(path);
check(model, ref, 1);
if ref.classification
    v2 = strrep(ref.path, 'model.bart', 'model_v2.bart');
    file = fopen(v2, 'r');
    without = fread(file, Inf, '*uint8')';
    fclose(file);
    assert(isempty(model.Classes) && isequal(model.toBytes(), without) && isequal(toBytes(bartmachine.bartMachineLoad(v2)), without));
    assert(isequal(toBytes(bartmachine.bartMachineLoad(v2, 'Classes', [0 1])), ref.bytes));
    labelled = bartmachine.bartMachineLoad(ref.path);
    assert(isequal(labelled.Classes, {'0', '1'}));
    model = bartmachine.bartMachineLoad(path, 'Classes', [0 1]);
end
assert(isequal(model.toBytes(), ref.bytes));
file = fopen(path, 'r');
v1 = fread(file, Inf, '*uint8')';
fclose(file);
assert(isequal(model.toBytes(1), v1));
out = [tempname() '.bart'];
model.bartMachineSave(out, 'Version', 1);
file = fopen(out, 'r');
written = fread(file, Inf, '*uint8')';
fclose(file);
delete(out);
assert(isequal(written, v1));
expectError(@() model.toBytes(4), 'version');
end

function check(model, ref, threads)
expected = ref.predictions;
assert(model.Classification == ref.classification);
assert(isequal(model.predict(ref.X, 'NumThreads', threads), expected.mean));
assert(isequal(model.calcCredibleIntervals(ref.X, 'NumThreads', threads), [expected.credible_lower, expected.credible_upper]));
if ref.classification
    expectError(@() model.calcPredictionIntervals(ref.X), 'prediction intervals are not possible', 'bartmachine:invalid');
else
    assert(isequal(model.calcPredictionIntervals(ref.X, 'NumThreads', threads), [expected.prediction_lower, expected.prediction_upper]));
end
assert(isequal(model.getSigsqs(), ref.sigsqs));
draws = model.bartMachineGetPosterior(ref.X, 'NumThreads', threads);
assert(isequal(draws(1, :), ref.posteriorRow1));
assert(isequal(model.Features, ref.features));
assert(isequal(model.getVarCountsOverChain(), ref.splitCounts));
end

function responsesOfMatlabsClasses()
% a response as string or categorical gives the model of the cellstr, and tables come back where MATLAB has them
if exist('OCTAVE_VERSION', 'builtin') || ~exist('table', 'class')
    disp('      (no strings or categoricals here: not run)');
    return
end
X = (1:20)' / 20;
y = repmat({'a'; 'b'}, 10, 1);
o = {'NumTrees', 5, 'NumBurnIn', 5, 'NumSamples', 10, 'Seed', 1, 'NumThreads', 1};
bytes = bartmachine.bartMachine(X, y, o{:}).toBytes();
assert(isequal(bartmachine.bartMachine(X, string(y), o{:}).toBytes(), bytes));
assert(isequal(bartmachine.bartMachine(X, categorical(y), o{:}).toBytes(), bytes));
assert(istable(bartmachine.bartMachineLoad(fullfile(fileparts(fileparts(reference('regression').path)), 'wrappers', 'causal.bart')).estimates()));
end

function tablesGiveTheSameModels()
if exist('OCTAVE_VERSION', 'builtin') || ~exist('table', 'class')
    disp('      (no tables here: not run)');
    return
end
kinds = {'regression', 'classification'};
for k = 1:2
    ref = reference(kinds{k});
    present = ~strcmp(ref.X.group, '');
    group = categorical(repmat({'red'}, numel(present), 1), {'red', 'blue', 'green'});
    group(present) = categorical(ref.X.group(present), {'red', 'blue', 'green'});
    group(~present) = categorical(missing);
    T = table(ref.X.x1, ref.X.x2, group, 'VariableNames', {'x1', 'x2', 'group'});
    model = bartmachine.bartMachine(T, ref.y, ref.options{:}, 'NumThreads', 1);
    assert(isequal(model.toBytes(), ref.bytes));
    texts = string(ref.X.group);
    texts(~present) = missing;
    T2 = table(texts, ref.X.x2, ref.X.x1, 'VariableNames', {'group', 'x2', 'x1'});
    assert(isequal(model.predict(T2), ref.predictions.mean));
end
end
