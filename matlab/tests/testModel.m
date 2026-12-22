function tests = testModel()
%TESTMODEL Every function of the toolbox, errors, stopping and deleted models
tests = {@versionsAndDefaults, @shapes, @partialDependence, @everyOptionIsUsed, @missingValuesAndLevelsOfNewData, @levelsAreSortedByBytes, @classes, ...
         @crossValidation, @errorsOfPredictions, @averageOfModels, @permutations, @variableSelection, @errors, @progressStopsAFit, @deletedModels};
end

function model = fitted()
persistent kept
if isempty(kept)
    [X, y, options] = small();
    kept = bartmachine.fit(X, y, options{:});
end
model = kept;
end

function versionsAndDefaults()
% the toolbox's major.minor is the engine's (2.3.x holds the engine of 2.3); the patch number is the toolbox's own
toolbox = regexp(bartmachine.version(), '^\d+\.\d+', 'match', 'once');
engine = regexp(bartmachine.engineVersion(), '^\d+\.\d+', 'match', 'once');
assert(strcmp(toolbox, engine));
assert(~isempty(regexp(bartmachine.engineVersion(), '^\d+\.\d+\.\d+$', 'once')));
defaults = bartmachine.defaultOptions();
assert(defaults.NumTrees == 50 && isequal(defaults.MhProbSteps, [2.5 2.5 4]) && isempty(defaults.Seed) && islogical(defaults.Sparse) && defaults.Sparse && defaults.SampleK == -1);
assert(strcmp(defaults.SSqY, 'mse'));
[X, y, options] = small();
names = fieldnames(defaults);
values = struct2cell(defaults);
given = [names'; values'];
model = bartmachine.fit(X, y, given{:}, options{:});
assert(isequal(model.toBytes(), fitted().toBytes()), 'giving the defaults changes the model');
other = bartmachine.fit(X, y, 'num_trees', 10, 'numBurnIn', 20, 'NUMSAMPLES', 40, options{7:end});
assert(isequal(other.toBytes(), model.toBytes()));
end

function shapes()
[X, ~, ~] = small();
model = fitted();
assert(isequal(model.Features, {'x1', 'x2', 'x3'}));
draws = model.posterior(X);
assert(isequal(size(draws), [80 40]));
assert(max(abs(mean(draws, 2) - model.predict(X))) < 1e-9);
credible = model.credibleIntervals(X, 'ConfLevel', 0.5);
future = model.predictionIntervals(X, 'ConfLevel', 0.5);
assert(isequal(size(credible), [80 2]) && all(diff(credible, 1, 2) >= 0) && mean(diff(future, 1, 2)) > mean(diff(credible, 1, 2)));
simulated = model.predictionIntervals(X, 'ConfLevel', 0.5, 'NumDrawsPerRow', 50);
assert(isequal(size(simulated), [80 2]) && ~isequal(simulated, future));
assert(isequal(size(model.sigsqs()), [40 1]) && isequal(size(model.splitCounts()), [40 3]));
shares = model.inclusionProportions();
assert(abs(sum(shares) - 1) < 1e-12 && shares(1) == max(shares));
counts = model.interactionCounts();
assert(isequal(size(counts), [3 3]) && counts(3, 1) == 0);
c = model.convergence();
assert(c.Rhat > 0.9 && c.EssBulk > 0 && c.EssTail > 0);
shown = evalc('disp(model)');
assert(~isempty(regexp(shown, 'bartMachine v[0-9.]+ for regression', 'once')) && ~isempty(regexp(shown, '10 trees, 20 burn-in and 40 post. samples', 'once')));
end

function partialDependence()
[X, ~, ~] = small();
model = fitted();
draws = model.partialDependence(X, 'x1', [0.1 0.9]);
assert(isequal(size(draws), [2 40]) && mean(draws(2, :)) > mean(draws(1, :)) + 1);
assert(isequal(draws, model.partialDependence(X, 1, [0.1; 0.9])));
expectError(@() model.partialDependence(X, 'x9', 1), 'there is no feature', 'bartmachine:invalid');
expectError(@() model.partialDependence(X, 4, 1), 'there is no such feature');
expectError(@() model.partialDependence(X, 1, []), 'no value');
end

function everyOptionIsUsed()
[X, y, options] = small();
base = fitted().toBytes();
changes = struct('NumTrees', 11, 'NumBurnIn', 21, 'NumSamples', 42, 'Alpha', 0.5, 'Beta', 1, 'K', 3, 'Q', 0.75, 'Nu', 10, 'MhProbSteps', [1 1 1], ...
                 'NumChains', 1, 'Thin', 2, 'NumCuts', 5, 'DispersedStarts', true, 'ChangeAnyNode', true, 'SampleK', 1, 'Sparse', false, ...
                 'NumWarmStart', 2, 'SSqY', 'var', 'SigSqEst', 5, 'Seed', 4, 'CovPriorVec', [1 5 1], 'InteractionConstraints', {{{'x1'}, [2 3]}});
names = fieldnames(changes)';
for i = 1:numel(names)
    model = bartmachine.fit(X, y, options{:}, names{i}, changes.(names{i}));
    assert(~isequal(model.toBytes(), base), names{i});
end
missing = X;
missing(1:5:end, 2) = NaN;
model = bartmachine.fit(missing, y, options{:}, 'UseMissingData', true, 'MissingIndicators', true);
assert(isequal(model.Features, {'x1', 'x2', 'x3', 'M_x2'}));
levels = struct('x', X(:, 1), 'f', {arrayfun(@(i) sprintf('level %d', mod(i, 7)), (1:80)', 'UniformOutput', false)});
model = bartmachine.fit(levels, y, options{:}, 'FactorOrders', 3);
assert(isequal(model.Features, {'x', 'f_order_1', 'f_order_2', 'f_order_3'}));
model = bartmachine.fit(X, y, options{:}, 'KeepLeafYAvg', true);
assert(isequal(model.toBytes(), base), 'KeepLeafYAvg changes no draw and is not in the file');
assert(isequal(sort([names, {'UseMissingData', 'MissingIndicators', 'FactorOrders', 'KeepLeafYAvg'}]), sort(fieldnames(bartmachine.defaultOptions())')));
end

function missingValuesAndLevelsOfNewData()
ref = reference('classification');
model = bartmachine.load(ref.path);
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
model = bartmachine.fit(struct('f', {f}, 'ok', mod((1:80)', 2) == 0), y, options{:});
assert(isequal(model.Columns(1).Levels, letters([4 3 2 1])));
assert(isempty(model.Columns(2).Levels));
end

function classes()
[X, y, options] = small();
labels = repmat({'no'}, 80, 1);
labels(y > mean(y)) = {'yes'};
model = bartmachine.fit(X, labels, options{:});
assert(model.Classification && isequal(model.Classes, {'no', 'yes'}));
p = model.predict(X);
assert(mean(p(y > mean(y))) > 0.7 && mean(p(y <= mean(y))) < 0.3);
predicted = model.predictClass(X);
assert(iscellstr(predicted) && mean(strcmp(predicted, labels)) > 0.8);
other = bartmachine.fit(X, labels, options{:}, 'PositiveClass', 'no');
assert(isequal(other.Classes, {'yes', 'no'}));
logicals = bartmachine.fit(X, y > mean(y), options{:});
assert(isequal(logicals.Classes, [false true]) && islogical(logicals.predictClass(X)));
numbers = bartmachine.fit(X, 9 + (y > mean(y)), options{:}, 'Classification', true);
assert(isequal(numbers.Classes, [9 10]) && isequal(numbers.toBytes(), model.toBytes()));
loaded = bartmachine.fromBytes(model.toBytes());
assert(isempty(loaded.Classes) && isequal(loaded.predict(X), p));
expectError(@() loaded.predictClass(X), 'without the labels');
again = bartmachine.fromBytes(model.toBytes(), 'Classes', {'no', 'yes'});
assert(isequal(again.predictClass(X), predicted));
expectError(@() bartmachine.fit(X, repmat({'a'}, 80, 1)), 'two classes, and has 1');
expectError(@() bartmachine.fit(X, labels, 'PositiveClass', 'maybe'), 'PositiveClass');
expectError(@() bartmachine.fromBytes(fitted().toBytes(), 'Classes', {'a', 'b'}), 'no classes');
labels{1} = '';
expectError(@() bartmachine.fit(X, labels), 'response has missing');
end

function crossValidation()
[X, y, options] = small();
folds = mod(0:79, 4) + 1;
cv = bartmachine.crossValidate(X, y, struct('K', [1 2 3], 'NumTrees', [5 10]), options{:}, 'NumFolds', 4, 'Folds', folds);
assert(numel(cv.Points) == 6 && isequal(cv.Points(2), struct('K', 1, 'NumTrees', 10)) && isequal(size(cv.Predictions), [80 6]));
errors = cv.Predictions - repmat(y, 1, 6);
assert(max(sqrt(mean(errors .^ 2, 1))) < std(y));
one = bartmachine.crossValidate(X, y, [], options{:}, 'NumFolds', 4, 'Folds', folds, 'NumThreads', 1);
assert(isequal(one.Predictions, cv.Predictions(:, 4)));  % K = 2 and 10 trees are the options
expectError(@() bartmachine.crossValidate(X, y, struct('Thin', 1)), 'cannot be in the grid');
expectError(@() bartmachine.crossValidate(X, y, [], options{:}, 'NumFolds', 3, 'Folds', folds), 'folds must be');
expectError(@() bartmachine.crossValidate(X, y, [], options{:}, 'NumFolds', 4, 'Folds', folds - 1), 'folds must be');  % fold labels are from 1
% a struct array is a list of points: the same points as the grid give the same predictions, and points need not be a grid
points = struct('K', {3, 1}, 'NumTrees', {10, 5});
listed = bartmachine.crossValidate(X, y, points, options{:}, 'NumFolds', 4, 'Folds', folds);
assert(isequal(listed.Points, points) && isequal(listed.Predictions, cv.Predictions(:, [6 1])));
paired = bartmachine.crossValidate(X, y, struct('Nu', {3, 10}, 'Q', {0.9, 0.75}), options{:}, 'NumFolds', 4, 'Folds', folds);
assert(isequal(size(paired.Predictions), [80 2]) && paired.Points(2).Nu == 10 && paired.Points(2).Q == 0.75);
expectError(@() bartmachine.crossValidate(X, y, struct('Thin', {1, 2})), 'cannot be in the grid');
end

function permutations()
[X, y, options] = small();
t = bartmachine.permutationTest(X, y, options{:}, 'Columns', 'x1', 'NumPermutations', 19);
assert(t.PValue == 0.05 && numel(t.PermutedFits) == 19 && t.Fit > max(t.PermutedFits));
t = bartmachine.permutationTest(X, y, options{:}, 'Columns', [2 3], 'NumPermutations', 9);
assert(t.PValue > 0.1);
t = bartmachine.permutationTest(X, y, options{:}, 'NumPermutations', 9);
assert(t.PValue == 0.1);
expectError(@() bartmachine.permutationTest(X, y, 'Columns', 'x7'), 'there is no column');
end

function variableSelection()
[X, y, options] = small();
chosen = bartmachine.selectVariables(X, y, 'NumReplicates', 3, 'NumPermutations', 30, 'NumTrees', 10, 'NumThreads', options{end}, ...
                                     'Model', {'NumBurnIn', 20, 'NumSamples', 40, 'NumChains', 2, 'Seed', 3});
assert(isequal(chosen.Features, {'x1', 'x2', 'x3'}) && numel(chosen.InclusionProportions) == 3);
assert(any(strcmp(chosen.Local, 'x1')) && any(strcmp(chosen.GlobalMax, 'x1')) && any(strcmp(chosen.GlobalSe, 'x1')));
expectError(@() bartmachine.selectVariables(X, y, 'Seed', 1), 'in ''Model''');
end

function errors()
[X, y, ~] = small();
model = fitted();
invalid = 'bartmachine:invalid';
expectError(@() bartmachine.fit(X, y, 'NumTrees', 0), 'num_trees must be at least 1', invalid);
expectError(@() bartmachine.fit(X, y, 'NumTrees', 2.5), 'num_trees must be an integer', invalid);
expectError(@() bartmachine.fit(X, y, 'Seed', 2^40), 'seed must be an integer', invalid);
expectError(@() bartmachine.fit(X, y, 'FactorOrders', -1), 'factor_orders', invalid);
expectError(@() bartmachine.fit(X, y, 'SSqY', 'ols'), 's_sq_y', invalid);
expectError(@() bartmachine.fit(X, y, 'Trees', 5), 'there is no option Trees', invalid);
expectError(@() bartmachine.fit(X, y, 'NumTrees', 'many'), 'NumTrees must be one number', 'bartmachine:type');
expectError(@() bartmachine.fit(X, y, 'NumTrees'), 'pairs');
expectError(@() bartmachine.fit(X, y, struct('NumTrees', 5)), 'pairs');
expectError(@() bartmachine.fit(X, y(2:end)), '80 rows and the response 79', invalid);
expectError(@() bartmachine.fit(struct('a', [1; 2], 'b', 1), [1; 2]), 'different lengths', invalid);
expectError(@() bartmachine.fit({1, 2}, [1; 2]), 'matrix with a row per observation');
expectError(@() bartmachine.fit(struct('a', {{1; 2}}), [1; 2]), 'must be a vector of numbers or of texts', 'bartmachine:type');
expectError(@() bartmachine.fit(X, [NaN; y(2:end)]), 'response has missing or infinite', invalid);
missing = X;
missing(1, 1) = NaN;
expectError(@() bartmachine.fit(missing, y), 'set use_missing_data', invalid);
expectError(@() model.predict(missing), 'without use_missing_data', invalid);
expectError(@() model.predict(X(:, 1:2)), '2 columns and the model was built with 3', invalid);
expectError(@() model.predict(struct('x1', 1, 'x3', 1)), 'no column "x2"', invalid);
expectError(@() model.predict(struct('x1', 1, 'x2', {{'a'}}, 'x3', 1)), 'must not be a factor', invalid);
expectError(@() model.predict(zeros(0, 3)), 'data are empty', invalid);
expectError(@() model.credibleIntervals(X, 'ConfLevel', 95), 'conf_level', invalid);
expectError(@() model.predict(X, 'NumTrees', 5), 'cannot be given here');
expectError(@() bartmachine.fromBytes(uint8('something else')), 'not a file', invalid);
bytes = model.toBytes();
expectError(@() bartmachine.fromBytes(bytes(1:end - 9)), 'damaged', invalid);
expectError(@() bartmachine.fromBytes('text'), 'must be uint8', 'bartmachine:type');
expectError(@() bartmachine.load('there is no such file'), 'cannot read', 'bartmachine:file');
end

function progressStopsAFit()
[X, y, options] = small();
global bartmachineTestShares %#ok<GVMIS>
bartmachineTestShares = [];
bartmachine.fit(X, y, options{:}, 'NumSamples', 200000, 'Progress', @recordShare);
shares = bartmachineTestShares;
assert(~isempty(shares) && issorted(shares) && shares(1) >= 0 && shares(end) <= 1);
long = [options, {'NumSamples', 2e7}];
expectError(@() bartmachine.fit(X, y, long{:}, 'Progress', @(share) false), 'stopped by the progress function', 'bartmachine:interrupted');
expectError(@() bartmachine.fit(X, y, long{:}, 'Progress', @(share) error('my:id', 'of the user')), 'progress function failed.*of the user', ...
            'bartmachine:progress');
expectError(@() bartmachine.fit(X, y, 'Progress', 5), 'function handle');
model = bartmachine.fit(X, y, options{:}, 'Progress', @(share) true);  % the engine works after a stopped fit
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
expectError(@() same.sigsqs(), '.');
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
cv = bartmachine.crossValidate(X, yy, struct(), options{:}, 'NumFolds', 3);
e = bartmachine.regressionErrors(yy, cv.Predictions(:, 1));
assert(isequal([e.L1_err, e.L2_err, e.rmse, e.PseudoRsq], bartmachine.internal.bartmex('regression_errors', yy(:), cv.Predictions(:, 1))));
end

function averageOfModels()  % not averagePrediction: Octave would take it for bartmachine.averagePrediction
% bartmachine.averagePrediction: R's predict() of a bartMachineArr, by the engine
[X, y, options] = small();
first = bartmachine.fit(X, y, options{:});
second = bartmachine.fit(X, y, options{:}, 'Seed', 99);
one = first.predict(X);
assert(isequal(bartmachine.averagePrediction({first, first}, X), one));
assert(isequal(bartmachine.averagePrediction({first}, X), one));
both = bartmachine.averagePrediction({first, second}, X, 'NumThreads', 1);
assert(isequal(both, bartmachine.internal.bartmex('average', [first.Id, second.Id], bartmachine.internal.toColumns(X, first.Info), 2)));
assert(~isequal(both, one) && max(abs(both - (one + second.predict(X)) / 2)) < 1e-12);
assert(isequal(bartmachine.averagePrediction([first, second], X), both));   % an array of models, as a cell
other = bartmachine.fit(X(:, 1:2), y, options{:});
expectError(@() bartmachine.averagePrediction({first, other}, X), '.');
classifier = bartmachine.fit(X, y > median(y), options{:});
expectError(@() bartmachine.averagePrediction({first, classifier}, X), '.');
expectError(@() bartmachine.averagePrediction({}, X), 'one or more models');
end
