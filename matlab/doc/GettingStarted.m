%% Getting started with the bartmachine toolbox
% This is the long document of the toolbox, the counterpart of the vignette of the R package bartMachine. It is a script in publishing markup:
% with its folder on the path, |publish('GettingStarted.m')| in MATLAB runs it and makes a page with its output and figures. It also runs in
% GNU Octave.
% The fits are small so that it takes well under a minute on one processor.
%
% Copyright (c) 2014 Adam Kapelner, MIT license.

%% What BART is
% Bayesian additive regression trees (BART; Chipman, George and McCulloch 2010) model a response as a sum of many small regression trees plus
% noise: y = T_1(x) + ... + T_m(x) + e, with e normal with variance sigma^2. A prior keeps every tree small, so each explains a little, and a
% Markov chain Monte Carlo sampler draws trees and sigma^2 from their posterior distribution. The result is not one fitted function but many
% draws of it. Their average is the prediction, and their spread says how sure the model is: credible intervals for the regression function and
% prediction intervals for new observations come with the fit. For a response with two classes the same trees model the probit of the
% probability of one class.
%
% The toolbox puts the C++ engine of the R package bartMachine (Kapelner and Bleich 2016) behind MATLAB functions. The engine is the same in
% every language it is offered in: the same data, options and seed give the same model, bit for bit, in R, Python, JavaScript, Ruby, MATLAB and
% the others.

%% Installing
% The full toolbox of a GitHub release has the MEX file of each platform inside: once it is installed there is nothing to compile. Otherwise put
% the folder that holds |+bartmachine| on the path, and compile the MEX file once with |make|, which needs a C++17 compiler
% (|mex -setup C++| in MATLAB; Octave uses the one it was built with):
%
%   addpath('/path/to/bartMachine/matlab')
%   make
%
% In a checkout of the repository the engine's sources are copied first: |python3 bindings/vendor.py matlab/engine|.

fprintf('toolbox %s, engine %s\n', bartmachine.version(), bartmachine.engineVersion());

%% Data
% Data are a numeric matrix with a row per observation, whose columns are then called x1, x2, ..., or a table (MATLAB), or a struct with a field
% per column (MATLAB and Octave). Columns of texts (cellstr, string, categorical) are factors. NaN, <undefined>, <missing> and '' are missing
% values.
%
% The data of this guide are Friedman's (1991): five predictors matter, in a way that no linear model finds, and five do not.

state = 1;  % a small random generator, so that the guide is the same in MATLAB, in Octave and in every run
n = 300;
U = zeros(n, 12);
for i = 1:numel(U)
    state = mod(state * 1103515245 + 12345, 2^31);
    U(i) = (state + 0.5) / 2^31;
end
X = U(:, 1:10);
noise = sqrt(-2 * log(U(:, 11))) .* cos(2 * pi * U(:, 12));
f = 10 * sin(pi * X(:, 1) .* X(:, 2)) + 20 * (X(:, 3) - 0.5) .^ 2 + 10 * X(:, 4) + 5 * X(:, 5);
y = f + noise;
train = (1:200)';
test = (201:300)';

%% A regression
% |'Seed'| and |'NumChains'| together make the model reproducible: the same on every machine and for any number of threads. Without
% |'NumChains'| there is one chain per thread, so the model would depend on the machine.

model = bartmachine.bartMachine(X(train, :), y(train), 'Seed', 1, 'NumChains', 4, 'NumThreads', 2);
disp(model)   % R's print(model): its summary, from the engine (also summary(model))

%%
% The options and their defaults, which are the engine's; |help bartmachine.bartMachine| explains each. Names are taken without regard to case.

disp(bartmachine.defaultOptions())

%%
% |predict| gives the posterior mean. New data have the columns of the training data by name, in any order, or, as a matrix, in the same order.

yHat = predict(model, X(test, :));
heldOut = bartmachine.regressionErrors(y(test), yHat);   % also L1_err, L2_err and PseudoRsq, as R computes them
fprintf('RMSE on the held-out rows: %.2f (the noise has standard deviation 1)\n', heldOut.rmse);

%% Intervals
% A credible interval is for the regression function f(x), a prediction interval for a new response at x, which also has the noise. The
% prediction intervals are the exact quantiles of the posterior predictive distribution.

credible = calcCredibleIntervals(model, X(test, :), 'ConfLevel', 0.95);
prediction = calcPredictionIntervals(model, X(test, :), 'ConfLevel', 0.95);
disp('first rows: f, its credible interval, y, its prediction interval');
disp(round(100 * [f(test(1:4)), credible(1:4, :), y(test(1:4)), prediction(1:4, :)]) / 100);
fprintf('credible intervals that hold f: %.0f%%, prediction intervals that hold y: %.0f%%\n', ...
        100 * mean(credible(:, 1) <= f(test) & f(test) <= credible(:, 2)), 100 * mean(prediction(:, 1) <= y(test) & y(test) <= prediction(:, 2)));

%%
% The draws themselves are there too, a row per observation, for any other summary:

draws = bartMachineGetPosterior(model, X(test, :));
fprintf('%d x %d draws; P(f > 15) at the first row: %.3f\n', size(draws, 1), size(draws, 2), mean(draws(1, :) > 15));

%%

plotYVsYhat(model, X(test, :), y(test), 'Intervals', 'prediction', 'InSample', false);

%% Has the sampler converged?
% |convergence| gives the split R-hat of Vehtari et al. (2021) and the effective sample sizes of the draws of sigma^2. An R-hat close to 1
% (below 1.01 is the usual rule, and no more than 1.05) says that the chains agree.
%
% A larger value, as here, says that the chains still differ in their sigma^2 after the burn-in. This diagnostic flags many BART fits whose
% predictions are good all the same, as this one's are, so do not choose the burn-in by it alone: compare the error on held-out data for a few
% values of |'NumBurnIn'|, or use |'NumWarmStart', 10|, which starts the chains from good trees.

disp(convergence(model))

%%
% |bartMachineConvergenceDiagnostics| is R's |bart_machine_convergence_diagnostics|: R-hat, the effective sample sizes and Geweke's z of sigma^2, the
% number of leaves and f(x) at 50 rows of the training data, which it needs as a model does not keep them. |disp| shows R's text.

diagnostics = bartMachineConvergenceDiagnostics(model, X(train, :), 'NumThreads', 2);
disp(diagnostics)

%%
% The four plots are those of R's |plot_convergence_diagnostics|: sigma^2 by iteration (burn-in and chains are marked), the share of the
% proposals that were accepted, and the sizes and depths of the trees.

plotConvergenceDiagnostics(model);

%%
% The assumptions about the errors, normality and equal variance, are checked with the residuals:

normality = checkAssumptionErrorNormality(model);
variance = checkAssumptionHomoskedasticity(model, X(train, :), 'Tests', {'breusch_pagan', 'white'});

%%

plotSigsqsHistogram(model);

%% Classification
% A response with two labels makes a classification. A cellstr, string, categorical or logical response is labels; numbers are with
% |'Classification', true|. |predict| gives the probability of the second label in sorted order unless |'PositiveClass'| names the other.

labels = repmat({'low'}, n, 1);
labels(y > median(y)) = {'high'};
classifier = bartmachine.bartMachine(X(train, :), labels(train), 'PositiveClass', 'high', 'Seed', 1, 'NumChains', 4, 'NumThreads', 2);
disp(classifier.Classes)
p = predict(classifier, X(test, :));
disp(round(1000 * p(1:4)') / 1000)
classErrors = bartmachine.classificationErrors(strcmp(labels(test), 'high'), p);   % 'high': the class of the probabilities
fprintf('accuracy: %.2f, Brier score: %.4f, log loss: %.4f\n', 1 - classErrors.misclassification_error, classErrors.brier_score, classErrors.log_loss);

%% Missing values and factors
% A column of texts is a factor: the trees split on an indicator per level. Missing values are an error unless |'UseMissingData', true|. With
% it, every split also learns to which side the missing values go, so no imputation is needed (Kapelner and Bleich 2015), and with
% |'MissingIndicators', true| the trees can also split on whether a value is missing.

letters = {'a'; 'b'; 'c'};
data = struct('x1', X(:, 1), 'x2', X(:, 2), 'x3', X(:, 3), 'x4', X(:, 4), 'x5', X(:, 5), 'group', {letters(1 + floor(3 * X(:, 6)))});
data.x4(X(:, 7) < 0.15) = NaN;
data.group(X(:, 8) < 0.05) = {''};
yGroups = y + 3 * strcmp(data.group, 'c');
rowsOf = @(s, rows) struct('x1', s.x1(rows), 'x2', s.x2(rows), 'x3', s.x3(rows), 'x4', s.x4(rows), 'x5', s.x5(rows), 'group', {s.group(rows)});
withMissing = bartmachine.bartMachine(rowsOf(data, train), yGroups(train), 'UseMissingData', true, 'MissingIndicators', true, 'Seed', 1, ...
                              'NumChains', 4, 'NumThreads', 2);
disp(withMissing.Features)

%%
% New data may have missing values anywhere, and levels that the model has not seen. Such a level is none of the model's levels, which is not
% the same as a missing value.

newRows = struct('x1', [0.5; 0.5], 'x2', [0.5; 0.5], 'x3', [0.5; 0.5], 'x4', [NaN; 0.5], 'x5', [0.5; NaN], 'group', {{'c'; 'new level'}});
disp(predict(withMissing, newRows)')

%% Which predictors matter
% The inclusion proportion of a feature is its share of all splits. It is a description, not a test.

disp(round(1000 * getVarPropsOverChain(model)) / 1000)

%%
% |bartmachine.investigateVarImportance| averages the shares over several models with few trees, where the features have to compete for the splits, and
% gives their spread (R: |investigate_var_importance|).

small = {'NumBurnIn', 100, 'NumSamples', 200, 'NumChains', 2, 'Seed', 1, 'NumThreads', 2};
importance = bartmachine.investigateVarImportance(X(train, :), y(train), small{:}, 'NumReplicates', 5, 'NumTrees', 20);
bartmachine.plot(importance);

%%
% A permutation test asks whether columns matter given the others: their rows are permuted together, the model is built again, and the fit of
% the real model is compared with the fits of the permuted ones (R: |cov_importance_test|).

tested = {4, 6:10};
for i = 1:2
    result = bartmachine.covImportanceTest(X(train, :), y(train), small{:}, 'NumTrees', 20, 'Covariates', tested{i}, 'NumPermutations', 39);
    fprintf('columns %-12s pseudo R^2 %.3f, p-value %.3f\n', mat2str(tested{i}), result.Fit, result.PValue);
end
bartmachine.plot(result);

%%
% |'StopAlpha'| stops a test early once its p-value cannot fall below it (R's |stop_alpha|). |bartmachine.linearityTest| (R's
% |linearity_test|) asks whether y depends on X beyond a linear model: BART of the residuals of least squares, tested against models of
% those residuals with random signs (sign flips, not permutations, so heteroskedastic noise does not look like non-linearity).
% Friedman's function is not linear.

linear = bartmachine.linearityTest(X(train, :), y(train), small{:}, 'NumTrees', 20, 'NumPermutations', 19, 'StopAlpha', 0.05);
fprintf('linearity test: p-value %.3f after %d permutations\n', linear.PValue, numel(linear.PermutedFits));

%%
% Variable selection (Bleich et al. 2014) compares each feature's share of the splits with its shares when the response is permuted, by three
% rules of increasing strictness: local, global SE and global max. The options of the models are given together as |'Model'|, because
% |'NumTrees'| and |'Alpha'| belong to the selection here.

chosen = bartmachine.varSelectionByPermute(X(train, :), y(train), 'NumReplicates', 5, 'NumPermutations', 40, 'NumTrees', 20, 'Alpha', 0.05, ...
                                     'NumThreads', 2, 'Model', {'NumBurnIn', 100, 'NumSamples', 200, 'NumChains', 2, 'Seed', 1});
fprintf('local:      %s\nglobal SE:  %s\nglobal max: %s\n', strjoin(chosen.Local, ' '), strjoin(chosen.GlobalSe, ' '), strjoin(chosen.GlobalMax, ' '));
bartmachine.plot(chosen);

%%
% |bartmachine.interactionInvestigator| counts how often two features are split on in the same tree, one below the other
% (R: |interaction_investigator|). In Friedman's function only x1 and x2 interact.

pairs = bartmachine.interactionInvestigator(X(train, :), y(train), small{:}, 'NumReplicates', 5, 'NumTrees', 20);
[~, most] = max(pairs.Mean(:));
[i, j] = ind2sub(size(pairs.Mean), most);
fprintf('the pair that interacts most: %s and %s\n', pairs.Features{i}, pairs.Features{j});
bartmachine.plot(pairs, 'NumVarPlot', 8);

%% Partial dependence
% The partial dependence of the prediction on a feature is its average over the data if the feature had a given value in every row. With the
% draws it has a credible interval. R's |pd_plot| evaluates it at quantiles of the feature:

sorted = sort(X(train, 3));
values = sorted(round(1 + [0.05 0.1:0.1:0.9 0.95] * (numel(sorted) - 1)));
pd = pdPlot(model, X(train, :), 'x3', values);
fprintf('%d values x %d draws\n', size(pd.Averages, 1), size(pd.Averages, 2));
disp(round(10 * [values, mean(pd.Averages, 2)]') / 10)

%% Cross-validation
% |bartmachine.kFoldCv| gives out-of-fold predictions for every combination of hyperparameters of a grid (K, Q, Nu, Alpha and NumTrees),
% with the errors of R's |k_fold_cv|:

cv = bartmachine.kFoldCv(X(train, :), y(train), struct('K', [1 2 3 5], 'NumTrees', [20 50]), small{:}, 'KFolds', 5);
[~, order] = sort(cv.rmse);
for g = order(1:4)
    fprintf('K = %g, NumTrees = %3d: RMSE %.3f\n', cv.Points(g).K, cv.Points(g).NumTrees, cv.rmse(g));
end

%%
% |bartmachine.bartMachineCV| (R: |bartMachineCV|) also builds the model of all rows with the best setting. |'Search'| looks between the smallest and
% the largest of the values instead of trying every combination, here with the work of 6 settings, and |'Verbose'| prints R's lines:

[tuned, search] = bartmachine.bartMachineCV(X(train, :), y(train), 'NumTreesCvs', [20 50], 'KCvs', [1 5], 'NuQCvs', [3 0.9], 'Search', 'bayesopt', ...
                                    'SearchBudget', 6, small{:}, 'Verbose', true);
disp(search.CvStats)

%%
% |bartmachine.rmseByNumTrees| compares numbers of trees on rows that are held out at random (R: |rmse_by_num_trees|):

byTrees = bartmachine.rmseByNumTrees(X(train, :), y(train), [5 10 20 50 100], small{:}, 'NumReplicates', 3);
disp([byTrees.TreeCounts; round(100 * mean(byTrees.Rmses, 1)) / 100])
bartmachine.plot(byTrees);

%% Saving models, and sharing them with other languages
% |bartMachineSave| writes a model in the engine's own format, which the packages for all languages read: a model built in MATLAB predicts the same
% numbers in Python, JavaScript, Ruby and the others. The file holds the trees, what is needed to predict and the labels of the
% classes, as texts, but not the training data. In MATLAB, models can also be stored in MAT-files with the built-in |save|, which keeps labels that are
% numbers as they are.

path = [tempname() '.bart'];
bartMachineSave(model, path);
loaded = bartmachine.bartMachineLoad(path);
info = dir(path);
fprintf('%d bytes; same predictions: %d\n', info.bytes, isequal(predict(loaded, X(test, :)), yHat));
again = bartmachine.fromBytes(toBytes(classifier));
disp(again.Classes)
delete(path);

%%
% A loaded model predicts and gives intervals, split counts and the draws of sigma^2. It has no record of its sampler, so the convergence
% plots need the model that was fitted. A model is a handle: |delete(model)| gives its memory back.

%%
% |toBytes(model)| and |bartMachineSave(model, path)| write version 2 of the format, with compact trees (3 for a classification, with the labels of its classes); |toBytes(model, 1)| and
% |bartMachineSave(model, path, 'Version', 1)| write the layout of bartMachine 2.2, for programs that read only that. Both load.

v1 = toBytes(model, 1);
fprintf('%d bytes in version 1, %d in version 2; same predictions: %d\n', numel(v1), numel(toBytes(model)), ...
        isequal(predict(bartmachine.fromBytes(v1), X(test, :)), yHat));

%% More than two classes
% A response with three or more classes makes a |bartmachine.MulticlassModel|, as R's |bartMachine| does with a factor of more than two
% levels (or call |bartmachine.bartMachineMulticlass|). |'MulticlassMethod'| is |'probit_independent'| (the default, as in R: a probit model per class,
% normalized), |'sequential'| (binary models one after the other, in |'ClassOrder'|) |'probit'| (the multinomial probit, with a
% |'ReferenceClass'|) or |'logit'| (multinomial logistic regression, Murray 2021). The file holds the labels of the classes, so a loaded model has them.

sums = X(:, 1) + X(:, 2);
sizes = repmat({'medium'}, n, 1);
sizes(sums < 0.8) = {'small'};
sizes(sums >= 1.2) = {'large'};
multi = bartmachine.bartMachine(X(train, :), sizes(train), 'NumTrees', 20, 'Seed', 1, 'NumChains', 2, 'NumThreads', 2);
disp(multi)
disp(multi.Classes)
p = predict(multi, X(test(1:3), :));
disp(round(100 * p) / 100)
disp(predictClass(multi, X(test(1:3), :))')
e = multi.errors(sizes(test), predict(multi, X(test, :)));  % the method: the guide has a variable errors
fprintf('misclassified out of sample: %.3f, Brier score: %.3f\n', e.misclassified, e.brier);

%% Causal effects, survival, recurrent events, hurdle models and counts
% Six models of bartMachine 2.3.0 are built on these fits, as R's |bart_machine_causal|, |bart_machine_survival|,
% |bart_machine_competing_risks|, |bart_machine_recurrent|, |bart_machine_hurdle| and |bart_machine_count|: |bartmachine.bartMachineCausal|, |bartMachineSurvival|,
% |bartMachineCompetingRisks|, |bartMachineRecurrent|, |bartMachineHurdle| and |bartMachineCount|. Each takes the covariates as |bartmachine.bartMachine| does, its responses, every option of
% |bartMachine| (for each of its forests) and options of its own, and returns a |bartmachine.WrapperModel|. Its results are structs with a field per
% name of the engine, which are R's names. Saved models are files of version 3 of the format, which R's |bart_machine_load| reads too, and
% |bartmachine.bartMachineLoad| returns the right class for a file of any kind.

age = 20 + 50 * U(:, 6);
dose = U(:, 7);
W = struct('age', age, 'dose', dose);
treated = double(U(:, 8) < 1 ./ (1 + exp(-(dose - 0.5) * 3)));
outcome = age / 20 + treated .* (1 + dose) + 0.5 * noise;
settings = {'NumTrees', 20, 'NumBurnIn', 100, 'NumSamples', 200, 'NumChains', 2, 'Seed', 1, 'NumThreads', 2};
first = struct('age', age(1:3), 'dose', dose(1:3));

causal = bartmachine.bartMachineCausal(W, treated, outcome, settings{:});
disp(causal)
s = summaryValues(causal);
fprintf('%s %6.3f (%.3f, %.3f), n = %d\n', 'ATE', s.estimates(1, 1), s.estimates(1, 3), s.estimates(1, 4), s.num_averaged(1));
effects = predict(causal, first);
disp(effects.cate_mean')

%%
% Survival on a grid of times (Sparapani et al. 2016): the curves of new rows, the median survival time (|Inf| where a curve stays above 1/2),
% the restricted mean survival time, and hazard ratios between two sets of rows.

time = round(-log(U(:, 9)) ./ exp(dose) * 1000) / 1000 + 0.01;
event = double(U(:, 10) < 0.7);
survival = bartmachine.bartMachineSurvival(W, time, event, 'NumTimePoints', 10, settings{:});
curves = predict(survival, first);
fprintf('survival of row 1: %s\n', sprintf('%.3f ', curves.survival_mean(:, 1)));
fprintf('RMST: %s\n', sprintf('%.3f ', curves.rmst_mean));
high = W;
high.dose(:) = 0.9;
low = W;
low.dose(:) = 0.1;
ratio = bartMachineHazardRatio(survival, high, low);
fprintf('hazard ratio of dose 0.9 to 0.1 over the grid: %.3f\n', ratio.mean(end));

%%
% A hurdle model is a probit model of a zero and a regression of the positive values. Recurrent events take, per row, a vector of event times
% in a cell and the end of follow-up (|bartmachine.bartMachineRecurrent(W, eventTimes, endTime)|).

amount = (U(:, 11) < dose) .* exp(age / 50 + 0.3 * noise);
hurdle = bartmachine.bartMachineHurdle(W, amount, settings{:});
h = predict(hurdle, first);
disp([h.mean, h.lower, h.upper, h.prob_zero])
path = [tempname() '.bart'];
bartMachineSave(hurdle, path);
again = bartmachine.bartMachineLoad(path);
delete(path);
h2 = predict(again, first);
fprintf('%s, same predictions: %d\n', class(again), isequal(h2.mean, h.mean));

%%
% Counts, Poisson or |'negative_binomial'|, with log-linear BART (Murray 2021): the rate per unit of |'Exposure'|, and the prediction interval of a new count
% over 10 units.

years = 1 + 3 * U(:, 12);
claims = floor(years .* exp(age / 50));
counts = bartmachine.bartMachineCount(W, claims, 'Exposure', years, settings{:});
c = predict(counts, first, 'Exposure', 10);
disp([c.mean, c.pi_lower, c.pi_upper, c.prob_zero])

%% Speed and threads
% The chains run in parallel, one per thread, and so do predictions and the functions that build many models. |'NumThreads'| is the number of
% processors by default. Ctrl+C stops a long call. A |'Progress'| function gets the share of the work that is done, and stops it by returning
% false:

tic;
bartmachine.bartMachine(X(train, :), y(train), 'Seed', 1, 'NumChains', 4, 'NumThreads', 2);
fprintf('%.2f s for 200 rows, 10 columns, 50 trees, 4 chains of 250 + 250 iterations on 2 threads\n', toc);
try
    bartmachine.bartMachine(X(train, :), y(train), 'NumSamples', 1e6, 'Progress', @(share) share < 0.0001);
catch problem
    fprintf('stopped: %s\n', problem.identifier);
end

%%
% More chains than threads take longer, since every chain repeats the burn-in; fewer leave processors idle. With thousands of rows, prefer
% several chains of fewer draws each to one long chain.

%% How to cite
% Please cite the article that describes the method and its implementation:
%
% Kapelner, A. and Bleich, J. (2016). bartMachine: Machine Learning with Bayesian Additive Regression Trees. _Journal of Statistical
% Software_, 70(4), 1-40. <https://doi.org/10.18637/jss.v070.i04>
%
% and, for the method, Chipman, H. A., George, E. I. and McCulloch, R. E. (2010). BART: Bayesian Additive Regression Trees. _The Annals of
% Applied Statistics_, 4(1), 266-298. For missing data: Kapelner and Bleich (2015), _Canadian Journal of Statistics_ 43(2). For variable
% selection: Bleich, Kapelner, George and Jensen (2014), _The Annals of Applied Statistics_ 8(3).
