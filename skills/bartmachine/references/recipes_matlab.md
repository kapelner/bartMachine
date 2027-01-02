# bartMachine recipes in MATLAB and Octave (the `bartmachine` toolbox, 2.4.0)

The toolbox runs the engine of R's bartMachine: for the same data, options and seed it gives R's numbers bit for bit, and its model files are
those of R's `bart_machine_save()`. Names follow `bindings/LANGUAGES.md`: R's names in PascalCase as pairs of a name and a value (`'NumTrees'`,
`'NumBurnIn'`, `'ConfLevel'`; `'num_trees'` works too), `'ProbRuleClass'` for `prob_rule_class`, `'NumThreads'` instead of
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
model = bartmachine.bartMachine(Xtr, y(train), 'Seed', 1, 'NumThreads', 2);          % defaults: 50 trees, 250 burn-in, 1000 samples
disp(model)                                                                  % R's print(), line for line
yhat = predict(model, Xte);
ci = calcCredibleIntervals(model, Xte, 'ConfLevel', 0.95);                       % rows x 2: the interval of f(x)
pint = calcPredictionIntervals(model, Xte, 'ConfLevel', 0.95);                   % rows x 2: the interval of a new y
assert(isequal(size(ci), [numel(test) 2]) && all(pint(:, 1) <= ci(:, 1)) && all(ci(:, 2) <= pint(:, 2)))
e = bartmachine.regressionErrors(y(test), yhat);
fprintf('test RMSE %.3f\n', e.rmse);
```

## 2. Classification

```matlab
labels = {'low'; 'high'};
labels = labels(1 + (X.x1 + 0.2 * randn(n, 1) > 0.5));
classifier = bartmachine.bartMachine(Xtr, labels(train), 'PositiveClass', 'high', 'Seed', 1);   % predict gives the probability of this class
p = predict(classifier, Xte);
assert(all(p >= 0 & p <= 1) && all(ismember(predictClass(classifier, Xte, 'ProbRuleClass', 0.5), {'high', 'low'})))
% more than two classes: a multiclass model, rows x classes of probabilities; its multiclass method logit is multinomial logistic regression
three = {'low'; 'mid'; 'high'};
three = three(min(3, 1 + floor(3 * X.x1)));
multi = bartmachine.bartMachine(Xtr, three(train), 'Seed', 1, 'NumTrees', 20);
assert(all(abs(sum(predict(multi, Xte), 2) - 1) < 1e-9))
importance = investigateVarImportance(multi);                                           % importance.Mean: the shares of the splits, averaged over the forests
pd = pdPlot(multi, Xtr, 'x1', [0.1 0.5 0.9], 'Plot', false);     % pd.Averages: values x draws x classes; without 'Plot', false it also draws them
tested = bartmachine.covImportanceTest(Xtr, three(train), 'Covariates', 'x1', 'NumPermutations', 9, 'Seed', 1, 'NumTrees', 20);   % tested.PValue
assert(abs(sum(importance.Mean) - 1) < 1e-9 && size(pd.Averages, 3) == 3 && tested.PValue <= 1)
```

## 3. Tuning by cross-validation

```matlab
cv = bartmachine.kFoldCv(Xtr, y(train), struct('NumTrees', [20 50], 'K', [2 3]), 'KFolds', 5, 'Seed', 1);
disp(cv.rmse)                                                                % R's k_fold_cv errors, one per point of the grid
disp(cv.Points(cv.Best))
```

R's `bartMachineCV()` also builds the model with the best setting, and can search between the values instead of trying them all:

```matlab
[tuned, search] = bartmachine.bartMachineCV(Xtr, y(train), 'NumTreesCvs', [20 50], 'KCvs', [2 3], 'NuQCvs', [3 0.9], 'KFolds', 3, 'Seed', 1);
disp(search.CvStats)                                                         % the settings tried, best first
assert(tuned.NumTrees == search.CvStats.num_trees(1))                        % tuned is a model of all rows, like any other
[~, search] = bartmachine.bartMachineCV(Xtr, y(train), 'NumTreesCvs', [20 50], 'KCvs', [2 5], 'KFolds', 3, 'Search', 'random', 'SearchBudget', 4, 'Seed', 1);
disp(search.CvTrials.oos_error')                                             % also 'halving' and 'bayesopt'
% choose by the whole predictive distribution, not by the mean alone: is the noise constant (heteroskedastic), and should k be drawn with the trees (sample_k)?
[~, search] = bartmachine.bartMachineCV(Xtr, y(train), 'NumTreesCvs', 20, 'KCvs', 2, 'NuQCvs', [3 0.9], 'SampleKCvs', [false true], ...
    'HeteroskedasticCvs', [false true], 'LossFunction', 'log_density', 'KFolds', 3, 'Seed', 1);
disp(search.CvStats)                                                         % for prediction intervals: its RMSE can be worse
```

## 4. Which predictors matter

Three questions. What do the trees split on most: `investigateVarImportance`, shares and no test, in which a factor's share is spread over its dummies. Which few predictors stand out from noise:
`varSelectionByPermute`, a strict rule, so that *not selected does not mean unimportant*. Does this column matter, given the others: `covImportanceTest`, which permutes a factor as a whole. Use the last before
you drop a column or say that it has no effect, and compare the held-out error without it.

```matlab
importance = bartmachine.investigateVarImportance(Xtr, y(train), 'NumReplicates', 5, 'Seed', 1);      % R's investigate_var_importance
disp(importance.Mean)
selected = bartmachine.varSelectionByPermute(Xtr, y(train), 'NumReplicates', 5, 'NumPermutations', 20, 'Model', {'Seed', 1});
fprintf('selected (local rule): %s\n', strjoin(selected.Local, ', '));
t = bartmachine.covImportanceTest(Xtr, y(train), 'Covariates', 'x3', 'NumPermutations', 20, 'Seed', 1);   % R's cov_importance_test
fprintf('p-value for x3: %.3f\n', t.PValue);
```

Which of the three rules to trust, by cross-validation; the share of trees (not splits) that use a feature; the sparse prior's split probabilities:

```matlab
byCv = bartmachine.varSelectionByPermuteCv(Xtr, y(train), 'KFolds', 3, 'NumReplicates', 2, 'NumPermutations', 20, 'Model', {'Seed', 1});
fprintf('%s: %s\n', byCv.BestMethod, strjoin(byCv.ImportantVars, ', '));      % R's var_selection_by_permute_cv
disp(getVarPropsOverChain(model, 'Type', 'trees'))
disp(splitProbabilities(model))
```

## 5. Convergence

```matlab
chains = bartmachine.bartMachine(Xtr, y(train), 'Seed', 1, 'NumChains', 4);
disp(summary(chains, 'NewData', Xte, 'NewY', y(test)))                       % R's summary(): the largest R-hat of f(x), often above 1.01, and the held-out error, which decides
disp(bartMachineConvergenceDiagnostics(chains, Xtr))                                    % R's text; a model of three or more classes has it too
```

The assumptions about the noise (R's `check_assumption_*()`), where a small p-value speaks against them, and the numbers of R's `summary()`, `tidy()` and `glance()`:

```matlab
check = checkAssumptionHomoskedasticity(chains, Xtr, 'NumPermutations', 19, 'Seed', 1, 'Plot', false);  disp(check.Table)     % constant variance
check = checkAssumptionIndependence(chains, 'Groups', Xtr.g, 'BartPermutations', 19, 'Seed', 1);  disp(check.Table)   % also 'Order', 'Coordinates'
check = checkAssumptionErrorNormality(chains, 'Plot', false);  disp(check.Table.p_value)   % by default this and the first draw the residuals
values = summaryValues(chains);  row = glance(chains);  used = tidy(chains);
fprintf('%g %g %s\n', values.rmse, row.r_squared, used.term{1});
```

## 6. Partial dependence

```matlab
values = [0.1 0.3 0.5 0.7 0.9];
pd = pdPlot(model, Xtr, 'x1', values, 'Plot', false);             % pd.Averages: values x posterior draws; by default it also draws them
sorted = sort(pd.Averages, 2);
band = sorted(:, round([0.025 0.975] * size(sorted, 2)));
assert(size(pd.Averages, 1) == numel(values) && all(band(:, 1) <= mean(pd.Averages, 2)))
```

## 7. R's messages and warnings

```matlab
bartmachine.bartMachine(Xtr, y(train), 'Seed', 1, 'NumTrees', 10, 'Verbose', true);  % prints what R prints before the sampler starts
unseen = Xte;
unseen.g(:) = {'d'};                                                         % a level that the training data did not have
lastwarn('');
predict(model, unseen, 'Verbose', true);                                     % a warning, with the identifier bartmachine:newData
assert(~isempty(strfind(lastwarn(), 'g_d')))
```

## 8. Saving and loading (the file R and every other language reads)

```matlab
path = [tempname() '.bart'];
bartMachineSave(model, path)                                                            % in R: bart_machine_load(path)
loaded = bartmachine.bartMachineLoad(path);
assert(isequal(predict(loaded, Xte), yhat))
delete(path)
```

## 9. Causal effects of a binary treatment

```matlab
z = double(rand(n, 1) < 1 ./ (1 + exp(-3 * (X.x1 - 0.5))));                  % treatment, more likely when x1 is large
observed = y + z .* (1 + 2 * X.x2);                                          % effect 1 + 2 x2, average 2
causal = bartmachine.bartMachineCausal(X, z, observed, 'Seed', 1, 'NumTrees', 50);
disp(estimates(causal))                                                      % ATE, ATT, ATC: estimate, sd, lower, upper, n
effects = predict(causal, Xte);
assert(numel(effects.cate_mean) == numel(test))
% many covariates of which few matter, numeric response, not a randomized trial: the sparse prior, but not for the treatment
disp(estimates(bartmachine.bartMachineCausal(X, z, observed, 'SparseCovariatesOnly', true, 'Seed', 1, 'NumTrees', 50)))
```

## 10. Survival, competing risks and recurrent events

```matlab
time = ceil(-log(rand(n, 1)) ./ exp(-2 + X.x1) * 10);
censored = 4 + ceil(55 * rand(n, 1));
observedTime = min(time, censored);
event = double(time <= censored);
survival = bartmachine.bartMachineSurvival(X, observedTime, event, 'NumTimePoints', 15, 'Seed', 1, 'NumTrees', 50);
curves = predict(survival, rows(X, test(1:3)));                              % survival_mean (times x rows), rmst_mean, median_estimate, ...
high = Xte.x1 > 0.5;
ratio = bartMachineHazardRatio(survival, rows(Xte, high), rows(Xte, ~high));
cause = event .* (1 + (X.x2 <= 0.5));
risks = bartmachine.bartMachineCompetingRisks(X, observedTime, cause, 'NumTimePoints', 15, 'Seed', 1, 'NumTrees', 50);
endTime = 9 + ceil(20 * rand(n, 1));
eventTimes = arrayfun(@(i) find(rand(1, endTime(i)) < 0.05 + 0.2 * X.x1(i)), (1:n)', 'UniformOutput', false);
recurrent = bartmachine.bartMachineRecurrent(X, eventTimes, endTime, 'Seed', 1, 'NumTrees', 50);
expected = predict(recurrent, Xte, eventTimes(test), endTime(test));         % new rows need their histories
```

## 11. Zeros and positive values: hurdle models

```matlab
amount = (rand(n, 1) < 1 ./ (1 + exp(-2 * (2 * X.x1 - 1)))) .* exp(1 + X.x2 + 0.5 * randn(n, 1));
hurdle = bartmachine.bartMachineHurdle(Xtr, amount(train), 'Seed', 1, 'NumTrees', 50);
h = predict(hurdle, Xte);                                                    % E(y | x) with intervals, prob_zero, the positive mean
assert(all(h.prob_zero >= 0 & h.prob_zero <= 1))
```

## 12. Groups, linear terms, censored and ordinal responses, noise that varies

R's `linear_covariates`, `random_intercepts`, `censored` / `y_upper` and `heteroskedastic` of `bartMachine()`, which can be combined, and its ordered factors:

`pdPlot` refuses these models, but the ordinal ones, and the functions of recipe 4 and `interactionInvestigator` don't take these options either: use models without them there.
The printed summary of a model of varying noise gives the range and the median of the noise's standard deviation over the training rows.
Whether the noise varies: compare both models by `HeteroskedasticCvs` (recipe 3) or by the coverage in recipe 15. Not for a response with many equal values, such as zeros, and the RMSE can be worse.
Its size at a row is in the draws of the standard deviation below, not in the `sigsq` of the summary.

```matlab
grouped = bartmachine.bartMachineExtended(Xtr, y(train), 'LinearCovariates', 'x2', 'RandomIntercepts', 'g', 'Seed', 1, 'NumTrees', 50);
part = getLinearPart(grouped);
fprintf('coefficient of x2: %.2f\n', mean(part.beta));                         % also random_intercepts and tau_sq
r = predict(grouped, Xte);                                                    % mean, lower, upper, prediction_lower, prediction_upper, sd_mean
assert(all(r.prediction_lower <= r.lower))
aft = bartmachine.bartMachineExtended(X, log(observedTime), 'Censored', event == 0, 'Seed', 1, 'NumTrees', 50);      % an accelerated failure time model; 'YUpper' for intervals
curves = bartMachineAftSurvival(aft, Xte, [5 10 20]);
assert(isequal(size(curves.survival_mean), [3 numel(test)]))
noisy = bartmachine.bartMachineExtended(Xtr, y(train), 'Heteroskedastic', true, 'Seed', 1, 'NumTrees', 50);      % 'VariancePriorSd', 0.75 (default 1.5) lets the noise vary less
disp(mean(bartMachineGetSdPosterior(noisy, rows(Xte, 1:3)), 2)')                % the noise's standard deviation at each row (from rows x draws)
free = bartmachine.bartMachine(Xtr, y(train), 'NonparametricErrors', true, 'Seed', 1, 'NumTrees', 50);     % errors of any distribution, the same at every x
e = getErrorDensity(free);                                                    % e.density at e.grid; the prediction intervals are of the same mixture
assert(numel(e.density) == 201)
ordered = bartmachine.bartMachineOrdinal(Xtr, three(train), 'Levels', {'low', 'mid', 'high'}, 'Seed', 1, 'NumTrees', 50);   % from the lowest to the highest
r = predict(ordered, Xte);
assert(all(abs(sum(r.class_probs, 2) - 1) < 1e-9) && size(getCutpoints(ordered), 2) == 2)
q90 = bartmachine.bartMachine(Xtr, y(train), 'Quantile', 0.9, 'Seed', 1, 'NumTrees', 50);      % the 0.9 quantile of y instead of its mean; K is 5 by default here
tested = bartPredictForTestData(q90, Xte, y(test));                           % check_loss instead of rmse; no prediction intervals:
% models of two quantiles give an interval for a new y, but check its coverage on held-out rows: with few rows it can be well below
assert(tested.check_loss > 0)
```

## 13. A Bayesian causal forest

```matlab
forest = bartmachine.bartMachineBcf(X, z, observed, 'Seed', 1, 'NumTrees', 50, 'NumEffectTrees', 20, 'NumBurnIn', 250);  % defaults: 200 and 50 trees, 500
disp(estimates(forest))                                                       % ATE, ATT, ATC: estimate, sd, lower, upper, n (R's bart_machine_bcf)
effects = bcfEffects(forest, Xte);
assert(numel(effects.cate_mean) == numel(test))
```

## 14. Counts: Poisson and negative binomial models

```matlab
years = 1 + 3 * rand(n, 1);                                    % the exposure of each row: the time, or the population, that its count is of
claims = floor(years .* exp(X.x1 + X.x2) + rand(n, 1));
counts = bartmachine.bartMachineCount(Xtr, claims(train), 'Exposure', years(train), 'Family', 'negative_binomial', 'Seed', 1, 'NumTrees', 50);
c = predict(counts, Xte, 'Exposure', 10);                      % of a new count over 10 years: mean, lower, upper, pi_lower, pi_upper, prob_zero
assert(all(c.pi_lower <= c.mean & c.mean <= c.pi_upper))
```

## 15. Checking a model before its numbers are reported

R's checks of 2.4.0. `X` is the training data, which a model does not keep; with `'NewData'` and `'NewY'` it is not needed.

A passed `checkCalibration` is an average over the rows: intervals of constant noise can be too wide where the predictions are small and too narrow where they are large, and pass. So look at the
coverage by quarter of the prediction too, with enough rows in each. If it is uneven, compare with a model of noise that varies (`'Heteroskedastic', true`, recipe 12).

```matlab
model = bartmachine.bartMachine(Xtr, y(train), 'Seed', 1, 'NumTrees', 50);
calibration = checkCalibration(model, Xtr, 'Seed', 1, 'Plot', false);        % are the predictive distributions right? small p-values: no
disp(calibration)                                                            % what R prints; plot(calibration) draws R's figure
density = logPredictiveDensity(model, 'NewData', Xte, 'NewY', y(test));      % to compare models: more is better
disp(density.Table.log_density)
simulated = checkPosteriorPredictive(model, Xtr, 'Statistics', struct('top', 'max', 'range', @(v) max(v) - min(v)), 'Seed', 1, 'Plot', false);
assert(isequal(simulated.Table.statistic, {'top'; 'range'}))
regions = checkSystematicErrorRegions(model, Xtr, 'Seed', 1, 'Plot', false);
disp(regions)                                                                % where the model errs in one direction
[~, lowestFirst] = sort(y(train) - regions.Errors(:));                       % by the predictions of the folds, which are those of the calibration (the same seed)
inside = abs(calibration.Pit(lowestFirst) - 0.5) <= 0.45;                    % the share of y inside its 90% interval, by quarter of the prediction, from the lowest:
ends = round((0:4) * numel(inside) / 4);
for q = 1:4, fprintf('%.2f ', mean(inside(ends(q) + 1:ends(q + 1)))); end, fprintf('\n');
new = checkExtrapolation(model, Xtr, Xte, 'Plot', false);                    % new rows unlike the training data
assert(numel(new.Table.flagged) == numel(test))
disp(checkCausalAssumptions(causal, X, 'Seed', 1, 'Plot', false))            % overlap, balance, sensitivity
disp(checkSurvivalPredictions(survival, X, 'Seed', 1, 'Plot', false))
```

## 16. Building in the background: progress, and stopping early

For a fit of minutes or hours: `'Wait', false` gives a build at once, threads of the engine work on it, and your program goes on. The model is the one that waiting
gives. After `bartMachineStop` it has the draws made until then, as a shorter run with the same seed; stopped in the burn-in there is none, and `bartMachineWait` fails.
The other functions that build a model have it too. Here 1,000,000 draws are asked for, and the build is stopped once there are 1,000.

```matlab
build = bartmachine.bartMachine(Xtr, y(train), 'NumSamples', 1000000, 'NumChains', 2, 'Seed', 1, 'NumThreads', 2, 'Wait', false);
p = bartMachineProgress(build, 'Convergence', false);                        % without the convergence, which takes longer
while p.NumSamplesCompleted < 1000
    pause(0.01);                                                             % or other work
    p = bartMachineProgress(build, 'Convergence', false);
end
p = bartMachineProgress(build);                                              % also TimeRemainingEstimate (minutes), Convergence (R-hat so far), Done
fprintf('%.4f done, sampling error %.4f\n', p.Progress, p.SamplingError);
bartMachineStop(build);                                                      % enough; leave it out for all draws
early = bartMachineWait(build);                                              % waits for the end, and gives the model
assert(early.NumSamples > 0 && early.NumSamples < 1000000 && numel(predict(early, Xte)) == numel(test))
```

## 17. Missing predictor values: no imputation needed

Don't impute and don't drop rows: a split sends missing values to one side, or splits on whether a value is missing. Without `'UseMissingData'` a missing value is an error, but in
`bartMachineBcf`, which has no such option and predicts missing covariates from the others by default.
`'MissingIndicators'` adds a column per predictor with missing values, for when being missing may itself say something about the response.

```matlab
Xmissing = X;
Xmissing.x1(rand(n, 1) < 0.2) = NaN;                                          % in a factor '' is missing
ofMissing = bartmachine.bartMachine(rows(Xmissing, train), y(train), 'UseMissingData', true, 'MissingIndicators', true, 'Seed', 1, 'NumTrees', 50);
disp(ofMissing.Features)                                                      % M_x1 is the indicator
assert(all(isfinite(predict(ofMissing, rows(Xmissing, test)))))               % new data may have missing values too
```

## 18. A positive response with multiplicative effects: a model of its logarithm

For prices, costs or durations, where effects and noise are percentages. `'ResponseTransform', 'log'` models `log(y)`, and predictions and intervals are of `y` itself: don't take
`exp` of them, and don't model `log(y)` yourself and take `exp` of the prediction, which is no mean of `y`. Where effects add up it predicts worse, so compare.

```matlab
price = exp(1 + 2 * X.x1 + X.x2 + 0.3 * randn(n, 1));
ofLog = bartmachine.bartMachine(Xtr, price(train), 'ResponseTransform', 'log', 'Seed', 1, 'NumTrees', 50);
r = predict(ofLog, Xte);                                                      % mean (of price, not of its logarithm), lower, upper, prediction_lower, ...
assert(all(r.mean > 0) && all(r.prediction_lower > 0))
for transform = {'log', 'none'}                                               % both errors are on the scale of price
    cv = bartmachine.kFoldCv(X, price, [], 'KFolds', 3, 'ResponseTransform', transform{1}, 'Seed', 1, 'NumTrees', 50);
    fprintf('%s: %.2f\n', transform{1}, cv.rmse);
end
r = predict(ofLog, Xte, 'SummarizePosteriorVia', 'median');   % in r.y_hat
% with 'Heteroskedastic', true as well always take the median of the draws, also in kFoldCv and bartPredictForTestData: a few extreme draws can make the mean far too large
```

## 19. Interactions, constraints on them, and whether a linear model is enough

Constraints and weights are for what you know before you see the data (an additive model, a predictor that must not interact), not for what a first fit suggested.

```matlab
pairs = bartmachine.interactionInvestigator(Xtr, y(train), 'NumReplicates', 3, 'Seed', 1);
[~, top] = max(pairs.Mean(:));                                                % Mean: features x features, the upper triangle
[i, j] = ind2sub(size(pairs.Mean), top);
fprintf('split on together most often: %s %s\n', pairs.Features{i}, pairs.Features{j});      % counts, no test; bartmachine.plot(pairs) draws them
% x1 and x2 may interact, the others only add up; a group per column gives an additive model
constrained = bartmachine.bartMachine(Xtr, y(train), 'InteractionConstraints', {{'x1', 'x2'}, {'x3'}, {'g'}}, 'Seed', 1, 'NumTrees', 50);
% prior weights of the predictors in the splits, one per column of the data; the dummies of a factor share its weight (in R: one per dummy). By default
% the data change them ('Sparse', true); 'Sparse', false keeps them as they are
weighted = bartmachine.bartMachine(Xtr, y(train), 'CovPriorVec', [3 3 1 1], 'Sparse', false, 'Seed', 1, 'NumTrees', 50);
a = bartPredictForTestData(constrained, Xte, y(test));
b = bartPredictForTestData(weighted, Xte, y(test));
fprintf('test RMSE %.2f and %.2f\n', a.rmse, b.rmse);
linear = bartmachine.linearityTest(Xtr, y(train), 'NumPermutations', 20, 'Seed', 1);
disp(linear.PValue)                                                           % small: y depends on X in a way that a linear model misses. Large: a linear model may do
assert(linear.PValue > 0 && linear.PValue <= 1)
```

## 20. Posterior draws, averages of several models, and the training rows behind a prediction

The draws answer what the intervals do not: an interval for a difference, or the probability that one row's mean is larger than another's. Don't subtract the ends of two intervals.

```matlab
draws = bartMachineGetPosterior(model, Xte);                                  % rows x draws of f(x)
difference = sort(draws(1, :) - draws(2, :));
disp(difference(round([0.025 0.975] * numel(difference))))                    % a credible interval of f(row 1) - f(row 2)
disp(mean(difference > 0))                                                    % the posterior probability that f(row 1) is the larger
several = bartmachine.bartMachineArr(Xtr, y(train), 3, 'Seed', 1, 'NumTrees', 50);      % 3 models of the same data: predictions that depend less on the seed
averaged = bartmachine.predictBartMachineArr(several, Xte);                   % for intervals use 'NumChains', 4 instead: more draws of one model
weights = getProjectionWeights(model, Xtr, rows(Xte, 1:3));                   % new rows x training rows: how much each training row counts in a prediction
[~, order] = sort(weights(1, :), 'descend');
disp(order(1:5))                                                              % the training rows that the prediction of the first row leans on most
assert(size(draws, 1) == numel(test) && numel(averaged) == numel(test) && isequal(size(weights), [3 numel(train)]))
```

## 21. Predicting on a GPU

Only for predictions (also draws and credible intervals) of many rows: below 1,000 the CPU does it, and models are always fitted on the CPU. It needs a library that is not part of the
package: `gpu/README.md` of the repository says how to build it, and the environment variable `BARTMACHINE_GPU_LIBRARY` is its path, set before the program starts. Whenever the GPU
cannot be used, the CPU predicts and no error says so: look at the status.

```matlab
bartmachine.setBartMachineGpu('auto');                                        % or 'nvidia', 'amd', 'intel', 'apple'; for all models of the session
disp(bartmachine.bartMachineGpuDevices())                                     % the GPUs found: empty without the library
yhatGpu = predict(model, Xte);
disp(bartmachine.bartMachineGpuStatus())                                      % the GPU that the last prediction used, or 'CPU' and why: no library, no GPU, too few rows ...
bartmachine.setBartMachineGpu('off');                                         % the default
assert(max(abs(yhatGpu - predict(model, Xte))) < 1e-4)
```
