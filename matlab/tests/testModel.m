function tests = testModel()
%TESTMODEL Every function of the toolbox, errors, stopping and deleted models
tests = {@versionsAndDefaults, @shapes, @namesAreRs, @dependence, @everyOptionIsUsed, @missingValuesAndLevelsOfNewData, @levelsAreSortedByBytes, @classes, ...
         @crossValidation, @errorsOfPredictions, @averageOfModels, @permutations, @variableSelection, @errors, @progressStopsAFit, @deletedModels};
end

function model = fitted()
persistent kept
if isempty(kept)
    [X, y, options] = small();
    kept = bartmachine.bartMachine(X, y, options{:});
end
model = kept;
end

function versionsAndDefaults()
% the toolbox's major.minor is the engine's (2.4.x holds the engine of 2.4); the patch number is the toolbox's own
toolbox = regexp(bartmachine.version(), '^\d+\.\d+', 'match', 'once');
engine = regexp(bartmachine.engineVersion(), '^\d+\.\d+', 'match', 'once');
assert(strcmp(toolbox, engine));
assert(~isempty(regexp(bartmachine.engineVersion(), '^\d+\.\d+\.\d+$', 'once')));
defaults = bartmachine.defaultOptions();
assert(defaults.NumTrees == 50 && isequal(defaults.MhProbSteps, [2.5 2.5 4]) && isempty(defaults.Seed) && defaults.Sparse == -1 && defaults.SampleK == -1);
assert(strcmp(defaults.SSqY, 'mse'));
[X, y, options] = small();
names = fieldnames(defaults);
values = struct2cell(defaults);
given = [names'; values'];
model = bartmachine.bartMachine(X, y, given{:}, options{:});
assert(isequal(model.toBytes(), fitted().toBytes()), 'giving the defaults changes the model');
other = bartmachine.bartMachine(X, y, 'num_trees', 10, 'numBurnIn', 20, 'NUMSAMPLES', 40, options{7:end});
assert(isequal(other.toBytes(), model.toBytes()));
end

function shapes()
[X, ~, ~] = small();
model = fitted();
assert(isequal(model.Features, {'x1', 'x2', 'x3'}));
draws = model.bartMachineGetPosterior(X);
assert(isequal(size(draws), [80 40]));
assert(max(abs(mean(draws, 2) - model.predict(X))) < 1e-9);
credible = model.calcCredibleIntervals(X, 'ConfLevel', 0.5);
future = model.calcPredictionIntervals(X, 'ConfLevel', 0.5);
assert(isequal(size(credible), [80 2]) && all(diff(credible, 1, 2) >= 0) && mean(diff(future, 1, 2)) > mean(diff(credible, 1, 2)));
simulated = model.calcPredictionIntervals(X, 'ConfLevel', 0.5, 'NumDrawsPerRow', 50);
assert(isequal(size(simulated), [80 2]) && ~isequal(simulated, future));
assert(isequal(size(model.getSigsqs()), [40 1]) && isequal(size(model.getVarCountsOverChain()), [40 3]));
shares = model.getVarPropsOverChain();
assert(abs(sum(shares) - 1) < 1e-12 && shares(1) == max(shares));
counts = model.interactionCounts();
assert(isequal(size(counts), [3 3]) && counts(3, 1) == 0);
c = model.convergence();
assert(c.Rhat > 0.9 && c.EssBulk > 0 && c.EssTail > 0);
shown = evalc('disp(model)');
assert(~isempty(regexp(shown, 'bartMachine v[0-9.]+ for regression', 'once')) && ~isempty(regexp(shown, '10 trees, 20 burn-in and 40 post. samples', 'once')));
end

function namesAreRs()
gone = {'fit', 'fitMulticlass', 'fitExtended', 'fitOrdinal', 'fitCv', 'fitArray', 'fitCausal', 'fitSurvival', 'fitCompetingRisks', 'fitRecurrent', 'fitHurdle', ...
        'fitBcf', 'averagePrediction', 'crossValidate', 'selectVariables', 'selectVariablesCv', 'permutationTest', 'varImportance', 'interactions', ...
        'modelMatrix', 'buildInfo', 'load', 'BartMachine'};
folder = fullfile(fileparts(fileparts(mfilename('fullpath'))), '+bartmachine');
files = dir(fullfile(folder, '*.m'));
assert(~any(ismember(strcat(gone, '.m'), {files.name})));
assert(numel(unique(lower({files.name}))) == numel(files));  % one file each where the file system ignores case
old = {'posterior', 'credibleIntervals', 'predictionIntervals', 'partialDependence', 'plotPartialDependence', 'sigsqs', 'splitCounts', ...
       'inclusionProportions', 'linearPart', 'cutpoints', 'aftSurvival', 'nodeTable', 'sameLeaf', 'projectionWeights', 'convergenceDiagnostics', ...
       'hazardRatio', 'varImportance', 'save', 'summaryText'};
for name = {'BartModel', 'MulticlassModel', 'ExtendedModel', 'WrapperModel', 'BcfModel'}
    has = methods(['bartmachine.' name{1}]);
    assert(~any(ismember(old, has)), 'an old name of %s is there', name{1});
    assert(all(ismember({'bartMachineSave', 'toBytes', 'summary', 'summaryValues'}, has)));
end
assert(~ismember('predict', methods('bartmachine.BcfModel')));
end

function dependence()
[X, ~, ~] = small();
model = fitted();
pd = model.pdPlot(X, 'x1', [0.1 0.9], 'Plot', false);
draws = pd.Averages;
assert(isequal(pd.Values, [0.1; 0.9]));
assert(isequal(size(draws), [2 40]) && mean(draws(2, :)) > mean(draws(1, :)) + 1);
assert(isequal(pd, model.pdPlot(X, 1, [0.1; 0.9], 'Plot', false)));
expectError(@() model.pdPlot(X, 'x9', 1), 'there is no feature', 'bartmachine:invalid');
expectError(@() model.pdPlot(X, 4, 1), 'there is no such feature');
expectError(@() model.pdPlot(X, 1, []), 'no value');
end

function everyOptionIsUsed()
[X, y, options] = small();
base = fitted().toBytes();
changes = struct('NumTrees', 11, 'NumBurnIn', 21, 'NumSamples', 42, 'Alpha', 0.5, 'Beta', 1, 'K', 3, 'Q', 0.75, 'Nu', 10, 'MhProbSteps', [1 1 1], ...
                 'NumChains', 1, 'Thin', 2, 'NumCuts', 5, 'DispersedStarts', true, 'ChangeAnyNode', true, 'SampleK', 1, 'Sparse', false, ...
                 'NumWarmStart', 2, 'SSqY', 'var', 'SigSqEst', 5, 'Seed', 4, 'CovPriorVec', [1 5 1], 'InteractionConstraints', {{{'x1'}, [2 3]}});
names = fieldnames(changes)';
for i = 1:numel(names)
    model = bartmachine.bartMachine(X, y, options{:}, names{i}, changes.(names{i}));
    assert(~isequal(model.toBytes(), base), names{i});
end
missing = X;
missing(1:5:end, 2) = NaN;
model = bartmachine.bartMachine(missing, y, options{:}, 'UseMissingData', true, 'MissingIndicators', true);
assert(isequal(model.Features, {'x1', 'x2', 'x3', 'M_x2'}));
levels = struct('x', X(:, 1), 'f', {arrayfun(@(i) sprintf('level %d', mod(i, 7)), (1:80)', 'UniformOutput', false)});
model = bartmachine.bartMachine(levels, y, options{:}, 'FactorOrders', 3);
assert(isequal(model.Features, {'x', 'f_order_1', 'f_order_2', 'f_order_3'}));
model = bartmachine.bartMachine(X, y, options{:}, 'KeepLeafYAvg', true);
assert(isequal(model.toBytes(), base), 'KeepLeafYAvg changes no draw and is not in the file');
assert(isequal(sort([names, {'UseMissingData', 'MissingIndicators', 'FactorOrders', 'KeepLeafYAvg', 'ResponseTransform', 'Quantile', 'NonparametricErrors', 'ErrorPrior', 'ConstantVarianceShare'}]), sort(fieldnames(bartmachine.defaultOptions())')));
end

function missingValuesAndLevelsOfNewData()
ref = reference('classification');
model = bartmachine.bartMachineLoad(ref.path);
full = struct('x1', [0.5025; 0.5; 0.1; 0.7], 'x2', [0.1026; 0.2; 0.3; 0.3], 'group', {{''; 'red'; 'green'; 'blue'}});
together = model.predict(full);
for i = 1:4  % rows do not depend on each other, whatever levels the others have
    one = struct('x1', full.x1(i), 'x2', full.x2(i), 'group', {full.group(i)});
    assert(model.predict(one) == together(i));
end
unseen = model.predict(struct('x1', 0.5025, 'x2', 0.1026, 'group', {{'violet'}}));
assert(unseen ~= together(1));  % a level that the model does not know is not a missing value
assert(unseen == model.predict(struct('x1', 0.5025, 'x2', 0.1026, 'group', {{'another'}})));
assert(model.predict(struct('x1', 0.5025, 'x2', 0.1026, 'group', NaN)) == together(1));
end

function levelsAreSortedByBytes()
[~, y, options] = small();
accented = char([195 169]);  % e with an acute accent, as Octave keeps it: in UTF-8
if ~exist('OCTAVE_VERSION', 'builtin'), accented = native2unicode(uint8([195 169]), 'UTF-8'); end
letters = {accented, 'z', 'a', 'Z'};
f = letters(mod(0:79, 4) + 1)';
model = bartmachine.bartMachine(struct('f', {f}, 'ok', mod((1:80)', 2) == 0), y, options{:});
assert(isequal(model.Columns(1).Levels, letters([4 3 2 1])));
assert(isempty(model.Columns(2).Levels));
end

function names = classesIn(bytes, varargin)
model = bartmachine.fromBytes(bytes, varargin{:});
names = model.Classes;
end

function classes()
[X, y, options] = small();
labels = repmat({'no'}, 80, 1);
labels(y > mean(y)) = {'yes'};
model = bartmachine.bartMachine(X, labels, options{:});
assert(model.Classification && isequal(model.Classes, {'no', 'yes'}));
p = model.predict(X);
assert(mean(p(y > mean(y))) > 0.7 && mean(p(y <= mean(y))) < 0.3);
predicted = model.predictClass(X);
assert(iscellstr(predicted) && mean(strcmp(predicted, labels)) > 0.8);
other = bartmachine.bartMachine(X, labels, options{:}, 'PositiveClass', 'no');
assert(isequal(other.Classes, {'yes', 'no'}));
logicals = bartmachine.bartMachine(X, y > mean(y), options{:});
assert(isequal(logicals.Classes, [false true]) && islogical(logicals.predictClass(X)));
numbers = bartmachine.bartMachine(X, 9 + (y > mean(y)), options{:}, 'Classification', true);
assert(isequal(numbers.Classes, [9 10]) && isequal(numbers.toBytes(2), model.toBytes(2)));
% the file has the labels
saved = model.toBytes();
loaded = bartmachine.fromBytes(saved);
assert(isequal(loaded.Classes, {'no', 'yes'}) && isequal(loaded.predict(X), p) && isequal(loaded.predictClass(X), predicted) && isequal(loaded.toBytes(), saved));
% labels that contradict it are an error; the same again have their types
expectError(@() bartmachine.fromBytes(saved, 'Classes', {'yes', 'no'}), 'in the other order');
expectError(@() bartmachine.fromBytes(saved, 'Classes', {'a', 'b'}), 'the classes of the model are "yes"');
assert(isequal(classesIn(numbers.toBytes()), {'9', '10'}));
assert(isequal(classesIn(numbers.toBytes(), 'Classes', [9 10]), [9 10]));
assert(isequal(classesIn(logicals.toBytes()), {'false', 'true'}));
% files without labels: versions 1 and 2
for version = 1:2
    plain = model.toBytes(version);
    unnamed = bartmachine.fromBytes(plain);
    assert(isempty(unnamed.Classes) && isequal(unnamed.predict(X), p) && isequal(unnamed.toBytes(version), plain) && isequal(unnamed.toBytes(), model.toBytes(2)));
    expectError(@() unnamed.predictClass(X), 'no labels of its classes');
    again = bartmachine.fromBytes(plain, 'Classes', {'no', 'yes'});
    assert(isequal(again.predictClass(X), predicted) && isequal(again.toBytes(), saved));
end
% damaged labels: '10' and '9' end the file of numbers
bytes = numbers.toBytes();
text = @(s) [uint8([numel(s) 0 0 0 0 0 0 0]), uint8(s)];
damaged = @(labels) classesIn([bytes(1:end - 27), uint8([numel(labels) 0 0 0 0 0 0 0]), cell2mat(cellfun(text, labels, 'UniformOutput', false))]);
assert(isequal(damaged({'b', 'a'}), {'a', 'b'}));
for wrong = {{'a'}, {'a', 'b', 'c'}, {'a', 'a'}, {'a', 255}, {[97 0 98], 'a'}}
    expectError(@() damaged(wrong{1}), 'label');
end
expectError(@() bartmachine.bartMachine(X, repmat({'a'}, 80, 1)), 'two classes, and has 1');
expectError(@() bartmachine.bartMachine(X, labels, 'PositiveClass', 'maybe'), 'PositiveClass');
expectError(@() bartmachine.fromBytes(fitted().toBytes(), 'Classes', {'a', 'b'}), 'no classes');
labels{1} = '';
expectError(@() bartmachine.bartMachine(X, labels), 'response has missing');
end

function crossValidation()
[X, y, options] = small();
folds = mod(0:79, 4) + 1;
cv = bartmachine.kFoldCv(X, y, struct('K', [1 2 3], 'NumTrees', [5 10]), options{:}, 'KFolds', 4, 'FoldsVec', folds);
assert(numel(cv.Points) == 6 && isequal(cv.Points(2), struct('K', 1, 'NumTrees', 10)) && isequal(size(cv.Predictions), [80 6]));
errors = cv.Predictions - repmat(y, 1, 6);
assert(max(sqrt(mean(errors .^ 2, 1))) < std(y));
one = bartmachine.kFoldCv(X, y, [], options{:}, 'KFolds', 4, 'FoldsVec', folds, 'NumThreads', 1);
assert(isequal(one.Predictions, cv.Predictions(:, 4)));  % K = 2 and 10 trees are the options
expectError(@() bartmachine.kFoldCv(X, y, struct('Thin', 1)), 'cannot be in the grid');
expectError(@() bartmachine.kFoldCv(X, y, [], options{:}, 'KFolds', 3, 'FoldsVec', folds), 'folds must be');
expectError(@() bartmachine.kFoldCv(X, y, [], options{:}, 'KFolds', 4, 'FoldsVec', folds - 1), 'folds must be');  % fold labels are from 1
% a struct array is a list of points: the same points as the grid give the same predictions, and points need not be a grid
points = struct('K', {3, 1}, 'NumTrees', {10, 5});
listed = bartmachine.kFoldCv(X, y, points, options{:}, 'KFolds', 4, 'FoldsVec', folds);
assert(isequal(listed.Points, points) && isequal(listed.Predictions, cv.Predictions(:, [6 1])));
paired = bartmachine.kFoldCv(X, y, struct('Nu', {3, 10}, 'Q', {0.9, 0.75}), options{:}, 'KFolds', 4, 'FoldsVec', folds);
assert(isequal(size(paired.Predictions), [80 2]) && paired.Points(2).Nu == 10 && paired.Points(2).Q == 0.75);
expectError(@() bartmachine.kFoldCv(X, y, struct('Thin', {1, 2})), 'cannot be in the grid');
end

function permutations()
[X, y, options] = small();
t = bartmachine.covImportanceTest(X, y, options{:}, 'Covariates', 'x1', 'NumPermutations', 19);
assert(t.PValue == 0.05 && numel(t.PermutedFits) == 19 && t.Fit > max(t.PermutedFits));
t = bartmachine.covImportanceTest(X, y, options{:}, 'Covariates', [2 3], 'NumPermutations', 9);
assert(t.PValue > 0.1);
t = bartmachine.covImportanceTest(X, y, options{:}, 'NumPermutations', 9);
assert(t.PValue == 0.1);
expectError(@() bartmachine.covImportanceTest(X, y, 'Covariates', 'x7'), 'there is no column');
end

function variableSelection()
[X, y, options] = small();
chosen = bartmachine.varSelectionByPermute(X, y, 'NumReplicates', 3, 'NumPermutations', 30, 'NumTrees', 10, 'NumThreads', options{end}, ...
                                     'Model', {'NumBurnIn', 20, 'NumSamples', 40, 'NumChains', 2, 'Seed', 3});
assert(isequal(chosen.Features, {'x1', 'x2', 'x3'}) && numel(chosen.InclusionProportions) == 3);
assert(any(strcmp(chosen.Local, 'x1')) && any(strcmp(chosen.GlobalMax, 'x1')) && any(strcmp(chosen.GlobalSe, 'x1')));
expectError(@() bartmachine.varSelectionByPermute(X, y, 'Seed', 1), 'in ''Model''');
end

function errors()
[X, y, ~] = small();
model = fitted();
invalid = 'bartmachine:invalid';
expectError(@() bartmachine.bartMachine(X, y, 'NumTrees', 0), 'num_trees must be at least 1', invalid);
expectError(@() bartmachine.bartMachine(X, y, 'NumTrees', 2.5), 'num_trees must be an integer', invalid);
expectError(@() bartmachine.bartMachine(X, y, 'Seed', 2^40), 'seed must be an integer', invalid);
expectError(@() bartmachine.bartMachine(X, y, 'FactorOrders', -1), 'factor_orders', invalid);
expectError(@() bartmachine.bartMachine(X, y, 'SSqY', 'ols'), 's_sq_y', invalid);
expectError(@() bartmachine.bartMachine(X, y, 'Trees', 5), 'there is no option Trees', invalid);
expectError(@() bartmachine.bartMachine(X, y, 'NumTrees', 'many'), 'NumTrees must be one number', 'bartmachine:type');
expectError(@() bartmachine.bartMachine(X, y, 'NumTrees'), 'pairs');
expectError(@() bartmachine.bartMachine(X, y, struct('NumTrees', 5)), 'pairs');
expectError(@() bartmachine.bartMachine(X, y(2:end)), '80 rows and the response 79', invalid);
expectError(@() bartmachine.bartMachine(struct('a', [1; 2], 'b', 1), [1; 2]), 'different lengths', invalid);
expectError(@() bartmachine.bartMachine({1, 2}, [1; 2]), 'matrix with a row per observation');
expectError(@() bartmachine.bartMachine(struct('a', {{1; 2}}), [1; 2]), 'must be a vector of numbers or of texts', 'bartmachine:type');
expectError(@() bartmachine.bartMachine(X, [NaN; y(2:end)]), 'response has missing or infinite', invalid);
missing = X;
missing(1, 1) = NaN;
expectError(@() bartmachine.bartMachine(missing, y), 'set use_missing_data', invalid);
expectError(@() model.predict(missing), 'without use_missing_data', invalid);
expectError(@() model.predict(X(:, 1:2)), '2 columns and the model was built with 3', invalid);
expectError(@() model.predict(struct('x1', 1, 'x3', 1)), 'no column "x2"', invalid);
expectError(@() model.predict(struct('x1', 1, 'x2', {{'a'}}, 'x3', 1)), 'must not be a factor', invalid);
expectError(@() model.predict(zeros(0, 3)), 'data are empty', invalid);
expectError(@() model.calcCredibleIntervals(X, 'ConfLevel', 95), 'conf_level', invalid);
expectError(@() model.predict(X, 'NumTrees', 5), 'cannot be given here');
expectError(@() bartmachine.fromBytes(uint8('something else')), 'not a file', invalid);
bytes = model.toBytes();
expectError(@() bartmachine.fromBytes(bytes(1:end - 9)), 'damaged', invalid);
expectError(@() bartmachine.fromBytes('text'), 'must be uint8', 'bartmachine:type');
expectError(@() bartmachine.bartMachineLoad('there is no such file'), 'cannot read', 'bartmachine:file');
end

function progressStopsAFit()
[X, y, options] = small();
global bartmachineTestShares %#ok<GVMIS>
bartmachineTestShares = [];
bartmachine.bartMachine(X, y, options{:}, 'NumSamples', 200000, 'Progress', @recordShare);
shares = bartmachineTestShares;
assert(~isempty(shares) && issorted(shares) && shares(1) >= 0 && shares(end) <= 1);
long = [options, {'NumSamples', 2e7}];
expectError(@() bartmachine.bartMachine(X, y, long{:}, 'Progress', @(share) false), 'stopped by the progress function', 'bartmachine:interrupted');
expectError(@() bartmachine.bartMachine(X, y, long{:}, 'Progress', @(share) error('my:id', 'of the user')), 'progress function failed.*of the user', ...
            'bartmachine:progress');
expectError(@() bartmachine.bartMachine(X, y, 'Progress', 5), 'function handle');
model = bartmachine.bartMachine(X, y, options{:}, 'Progress', @(share) true);  % the engine works after a stopped fit
assert(isequal(model.toBytes(), fitted().toBytes()));
end

function recordShare(share)
global bartmachineTestShares %#ok<GVMIS>
bartmachineTestShares(end + 1) = share;
end

function deletedModels()
[X, ~, ~] = small();
model = bartmachine.fromBytes(fitted().toBytes());
same = model;  % a handle: the same model
delete(model);
expectError(@() same.predict(X), '.');
expectError(@() same.toBytes(), '.');
expectError(@() same.getSigsqs(), '.');
assert(isequal(size(fitted().predict(X)), [80 1]));  % other models are not touched
end

function errorsOfPredictions()
% regressionErrors and classificationErrors: R's names, and the numbers of the engine's errors (R's bart_errors_cpp) with ==
y = [1; 2; 3; 5];
prediction = [1; 2.5; 4; 4];
e = bartmachine.regressionErrors(y, prediction);
assert(isequal(fieldnames(e)', {'L1_err', 'L2_err', 'rmse', 'PseudoRsq'}));
assert(isequal([e.L1_err, e.L2_err, e.rmse, e.PseudoRsq], bartmachine.internal.bartmex('regression_errors', y, prediction)));
assert(e.L1_err == 2.5 && e.L2_err == 2.25 && abs(e.PseudoRsq - (1 - 2.25 / 8.75)) < 1e-15);
prob = [0.9; 0.2; 0.4; 0.6; 0.7];
c = bartmachine.classificationErrors(logical([1; 0; 1; 0; 1]), prob);
[values, counts] = bartmachine.internal.bartmex('classification_errors', [1; 0; 1; 0; 1], prob, 0.5);
assert(isequal(c.counts, [2 1; 1 1]) && isequal(c.counts, counts));  % actual by predicted, the class of the probabilities first
assert(isequal([c.misclassification_error, c.brier_score, c.log_loss], values) && c.misclassification_error == 0.4);
c7 = bartmachine.classificationErrors([1 0 1 0 1], prob, 0.65);
assert(isequal(c7.counts, [2 1; 0 2]));
expectError(@() bartmachine.regressionErrors(y, prediction(1:3)), 'one prediction');
expectError(@() bartmachine.classificationErrors([2 0], [0.1 0.2]), 'for the class');
[X, yy, options] = small();
cv = bartmachine.kFoldCv(X, yy, struct(), options{:}, 'KFolds', 3);
e = bartmachine.regressionErrors(yy, cv.Predictions(:, 1));
assert(isequal([e.L1_err, e.L2_err, e.rmse, e.PseudoRsq], bartmachine.internal.bartmex('regression_errors', yy(:), cv.Predictions(:, 1))));
end

function averageOfModels()  % not predictBartMachineArr: Octave would take it for bartmachine.predictBartMachineArr
% bartmachine.predictBartMachineArr: R's predict() of a bartMachineArr, by the engine
[X, y, options] = small();
first = bartmachine.bartMachine(X, y, options{:});
second = bartmachine.bartMachine(X, y, options{:}, 'Seed', 99);
one = first.predict(X);
assert(isequal(bartmachine.predictBartMachineArr({first, first}, X), one));
assert(isequal(bartmachine.predictBartMachineArr({first}, X), one));
both = bartmachine.predictBartMachineArr({first, second}, X, 'NumThreads', 1);
assert(isequal(both, bartmachine.internal.bartmex('average', [first.Id, second.Id], bartmachine.internal.toColumns(X, first.Info), 2)));
assert(~isequal(both, one) && max(abs(both - (one + second.predict(X)) / 2)) < 1e-12);
assert(isequal(bartmachine.predictBartMachineArr([first, second], X), both));   % an array of models, as a cell
other = bartmachine.bartMachine(X(:, 1:2), y, options{:});
expectError(@() bartmachine.predictBartMachineArr({first, other}, X), '.');
classifier = bartmachine.bartMachine(X, y > median(y), options{:});
expectError(@() bartmachine.predictBartMachineArr({first, classifier}, X), '.');
expectError(@() bartmachine.predictBartMachineArr({}, X), 'one or more models');
end
