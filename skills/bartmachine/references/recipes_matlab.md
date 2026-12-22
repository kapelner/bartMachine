# bartMachine recipes in MATLAB and Octave (the `bartmachine` toolbox, 2.3.0)

The toolbox runs the engine of R's bartMachine: for the same data, options and seed it gives R's numbers bit for bit, and its model files are
those of R's `bart_machine_save()`. Names follow `bindings/LANGUAGES.md`: R's names in PascalCase as pairs of a name and a value (`'NumTrees'`,
`'NumBurnIn'`, `'ConfLevel'`; `'num_trees'` works too), `'ProbRule'` for `prob_rule_class`, `'NumThreads'` instead of
`set_bart_machine_num_cores()`. Data are a matrix, a struct of columns or, in MATLAB, a table. Every block below is run, in order, as one script
by `scripts/dev/run test-lang matlab`, in Octave by default; with a table in place of the struct the code is the same.

## 0. Setup and example data

```matlab
rand('state', 1); randn('state', 1);              % in new MATLAB code: rng(1)
n = 200;
letters = {'a'; 'b'; 'c'};
X = struct('x1', rand(n, 1), 'x2', rand(n, 1), 'x3', rand(n, 1), 'g', {letters(ceil(3 * rand(n, 1)))});   % texts become factors, as in R
y = 10 * sin(pi * X.x1 .* X.x2) + 20 * (X.x3 - 0.5) .^ 2 + randn(n, 1);
train = 1:150;
test = 151:n;
rows = @(S, i) structfun(@(column) column(i), S, 'UniformOutput', false);    % the rows i of a struct of columns
Xtr = rows(X, train);
Xte = rows(X, test);
```

## 1. Regression: fit, predict, intervals

```matlab
model = bartmachine.fit(Xtr, y(train), 'Seed', 1, 'NumThreads', 2);          % defaults: 50 trees, 250 burn-in, 1000 samples
disp(model)                                                                  % R's print(), line for line
yhat = predict(model, Xte);
ci = credibleIntervals(model, Xte, 'ConfLevel', 0.95);                       % rows x 2: the interval of f(x)
pint = predictionIntervals(model, Xte, 'ConfLevel', 0.95);                   % rows x 2: the interval of a new y
assert(isequal(size(ci), [numel(test) 2]) && all(pint(:, 1) <= ci(:, 1)) && all(ci(:, 2) <= pint(:, 2)))
e = bartmachine.regressionErrors(y(test), yhat);
fprintf('test RMSE %.3f\n', e.rmse);
```

## 2. Classification

```matlab
labels = {'low'; 'high'};
labels = labels(1 + (X.x1 + 0.2 * randn(n, 1) > 0.5));
classifier = bartmachine.fit(Xtr, labels(train), 'PositiveClass', 'high', 'Seed', 1);   % predict gives the probability of this class
p = predict(classifier, Xte);
assert(all(p >= 0 & p <= 1) && all(ismember(predictClass(classifier, Xte, 'ProbRule', 0.5), {'high', 'low'})))
% more than two classes: a multiclass model, rows x classes of probabilities
three = {'low'; 'mid'; 'high'};
three = three(min(3, 1 + floor(3 * X.x1)));
multi = bartmachine.fit(Xtr, three(train), 'Seed', 1, 'NumTrees', 20);
assert(all(abs(sum(predict(multi, Xte), 2) - 1) < 1e-9))
```

## 3. Tuning by cross-validation

```matlab
cv = bartmachine.crossValidate(Xtr, y(train), struct('NumTrees', [20 50], 'K', [2 3]), 'NumFolds', 5, 'Seed', 1);
disp(cv.rmse)                                                                % R's k_fold_cv errors, one per point of the grid
disp(cv.Points(cv.Best))
```

R's `bartMachineCV()` also builds the model with the best setting, and can search between the values instead of trying them all:

```matlab
[tuned, search] = bartmachine.fitCv(Xtr, y(train), 'NumTreesCvs', [20 50], 'KCvs', [2 3], 'NuQCvs', [3 0.9], 'NumFolds', 3, 'Seed', 1);
disp(search.CvStats)                                                         % the settings tried, best first
assert(tuned.NumTrees == search.CvStats.num_trees(1))                        % tuned is a model of all rows, like any other
[~, search] = bartmachine.fitCv(Xtr, y(train), 'NumTreesCvs', [20 50], 'KCvs', [2 5], 'NumFolds', 3, 'Search', 'random', 'SearchBudget', 4, 'Seed', 1);
disp(search.CvTrials.oos_error')                                             % also 'halving' and 'bayesopt'
```

## 4. Which predictors matter

```matlab
importance = bartmachine.varImportance(Xtr, y(train), 'NumReplicates', 5, 'Seed', 1);      % R's investigate_var_importance
disp(importance.Mean)
selected = bartmachine.selectVariables(Xtr, y(train), 'NumReplicates', 5, 'NumPermutations', 20, 'Model', {'Seed', 1});
fprintf('selected (local rule): %s\n', strjoin(selected.Local, ', '));
t = bartmachine.permutationTest(Xtr, y(train), 'Columns', 'x3', 'NumPermutations', 20, 'Seed', 1);   % R's cov_importance_test
fprintf('p-value for x3: %.3f\n', t.PValue);
```

Which of the three rules to trust, by cross-validation; the share of trees (not splits) that use a feature; the sparse prior's split probabilities:

```matlab
byCv = bartmachine.selectVariablesCv(Xtr, y(train), 'NumFolds', 3, 'NumReplicates', 2, 'NumPermutations', 20, 'Model', {'Seed', 1});
fprintf('%s: %s\n', byCv.BestMethod, strjoin(byCv.ImportantVars, ', '));      % R's var_selection_by_permute_cv
disp(inclusionProportions(model, 'CountTrees', true))
disp(splitProbabilities(model))
```

## 5. Convergence

```matlab
chains = bartmachine.fit(Xtr, y(train), 'Seed', 1, 'NumChains', 4);
c = convergence(chains);                                                     % R-hat and effective sample sizes
if c.Rhat > 1.05, disp('not converged: raise NumBurnIn and NumSamples'), end
disp(convergenceDiagnostics(chains, Xtr))                                    % R's text; a model of three or more classes has it too
```

## 6. Partial dependence

```matlab
values = [0.1 0.3 0.5 0.7 0.9];
draws = partialDependence(model, Xtr, 'x1', values);                         % values x posterior draws
sorted = sort(draws, 2);
band = sorted(:, round([0.025 0.975] * size(sorted, 2)));
assert(size(draws, 1) == numel(values) && all(band(:, 1) <= mean(draws, 2)))
```

## 7. R's messages and warnings

```matlab
bartmachine.fit(Xtr, y(train), 'Seed', 1, 'NumTrees', 10, 'Verbose', true);  % prints what R prints before the sampler starts
unseen = Xte;
unseen.g(:) = {'d'};                                                         % a level that the training data did not have
lastwarn('');
predict(model, unseen, 'Verbose', true);                                     % a warning, with the identifier bartmachine:newData
assert(~isempty(strfind(lastwarn(), 'g_d')))
```

## 8. Saving and loading (the file R and every other language reads)

```matlab
path = [tempname() '.bart'];
save(model, path)                                                            % in R: bart_machine_load(path)
loaded = bartmachine.load(path);
assert(isequal(predict(loaded, Xte), yhat))
delete(path)
```

## 9. Causal effects of a binary treatment

```matlab
z = double(rand(n, 1) < 1 ./ (1 + exp(-3 * (X.x1 - 0.5))));                  % treatment, more likely when x1 is large
observed = y + z .* (1 + 2 * X.x2);                                          % effect 1 + 2 x2, average 2
causal = bartmachine.fitCausal(X, z, observed, 'Seed', 1, 'NumTrees', 50);
disp(estimates(causal))                                                      % ATE, ATT, ATC: estimate, sd, lower, upper, n
effects = predict(causal, Xte);
assert(numel(effects.cate_mean) == numel(test))
```

## 10. Survival, competing risks and recurrent events

```matlab
time = ceil(-log(rand(n, 1)) ./ exp(-2 + X.x1) * 10);
censored = 4 + ceil(55 * rand(n, 1));
observedTime = min(time, censored);
event = double(time <= censored);
survival = bartmachine.fitSurvival(X, observedTime, event, 'NumTimePoints', 15, 'Seed', 1, 'NumTrees', 50);
curves = predict(survival, rows(X, test(1:3)));                              % survival_mean (times x rows), rmst_mean, median_estimate, ...
high = Xte.x1 > 0.5;
ratio = hazardRatio(survival, rows(Xte, high), rows(Xte, ~high));
cause = event .* (1 + (X.x2 <= 0.5));
risks = bartmachine.fitCompetingRisks(X, observedTime, cause, 'NumTimePoints', 15, 'Seed', 1, 'NumTrees', 50);
endTime = 9 + ceil(20 * rand(n, 1));
eventTimes = arrayfun(@(i) find(rand(1, endTime(i)) < 0.05 + 0.2 * X.x1(i)), (1:n)', 'UniformOutput', false);
recurrent = bartmachine.fitRecurrent(X, eventTimes, endTime, 'Seed', 1, 'NumTrees', 50);
expected = predict(recurrent, Xte, eventTimes(test), endTime(test));         % new rows need their histories
```

## 11. Zeros and positive values: hurdle models

```matlab
amount = (rand(n, 1) < 1 ./ (1 + exp(-2 * (2 * X.x1 - 1)))) .* exp(1 + X.x2 + 0.5 * randn(n, 1));
hurdle = bartmachine.fitHurdle(Xtr, amount(train), 'Seed', 1, 'NumTrees', 50);
h = predict(hurdle, Xte);                                                    % E(y | x) with intervals, prob_zero, the positive mean
assert(all(h.prob_zero >= 0 & h.prob_zero <= 1))
```
