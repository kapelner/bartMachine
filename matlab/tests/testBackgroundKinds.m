function tests = testBackgroundKinds()
%TESTBACKGROUNDKINDS 'Wait', false of the models that have several forests or fits, and of cross-validations (testBackground.m has the others).
tests = {@sameModels, @stoppedModels, @stoppedCausal, @stoppedTooEarly, @progressOfSeveral, @clearing, @mistakes, @convergence, @sameCv, @numberOfDraws, @stoppedCv, @mistakesOfCv};
end

function n = long(), n = 2000000; end   % far more samples than any test waits for

function d = data()
[X, y, options] = small();
u = mod((1:80)' .^ 2 * [0.6180339887498949 0.4142135623730951 0.7320508075688772], 1);
d = struct('X', X, 'y', y);
d.options = [options, {'NumTrees', 8}];
d.classes = 1 + (y + u(:, 1) > 1.7) + (y + u(:, 1) > 3);
texts = {'a'; 'b'; 'c'};
d.texts = texts(d.classes);
two = {'low'; 'high'};
d.binary = two(1 + (y > 2));
d.varying = y + 4 * (u(:, 2) - 0.5) .* (0.1 + 2.9 * (X(:, 2) > 0.5));
d.treatment = double(u(:, 3) < 0.3 + 0.4 * X(:, 2));
d.times = 1 + floor(4 * u(:, 2));
d.event = double(u(:, 1) < 0.7);
d.cause = floor(3 * u(:, 1));
d.histories = cell(80, 1);
for i = 1:80
    if d.times(i) > 2, d.histories{i} = [1 2]; else, d.histories{i} = []; end
end
d.counts = floor(5 * X(:, 1) .* u(:, 3));
end

function [names, fits] = kinds()
% The fits by name: functions of a cell with more options, as every fit has the same first ones
d = data();
o = d.options;
names = {'sequential', 'probit_independent', 'probit', 'logit', 'survival', 'competing_risks', 'recurrent', 'hurdle', 'count', 'causal_without_scores'};
fits = cell(1, 10);
for i = 1:4, fits{i} = @(more) bartmachine.bartMachine(d.X, d.texts, o{:}, 'MulticlassMethod', names{i}, more{:}); end
fits{5} = @(more) bartmachine.bartMachineSurvival(d.X, d.times, d.event, o{:}, more{:});
fits{6} = @(more) bartmachine.bartMachineCompetingRisks(d.X, d.times, d.cause, o{:}, more{:});
fits{7} = @(more) bartmachine.bartMachineRecurrent(d.X, d.histories, d.times, o{:}, more{:});
positive = (d.y + 0.2) .* (d.classes > 1);
fits{8} = @(more) bartmachine.bartMachineHurdle(d.X, positive, o{:}, more{:});
fits{9} = @(more) bartmachine.bartMachineCount(d.X, d.counts, o{:}, 'Family', 'negative_binomial', more{:});
fits{10} = @(more) bartmachine.bartMachineCausal(d.X, d.treatment, d.y, o{:}, 'Propensity', false, more{:});
end

function [names, fits] = causal()
d = data();
o = d.options;
names = {'causal', 'bcf'};
fits = {@(more) bartmachine.bartMachineCausal(d.X, d.treatment, d.y, o{:}, more{:}), @(more) bartmachine.bartMachineBcf(d.X, d.treatment, d.y, o{:}, 'NumEffectTrees', 5, more{:})};
end

function [names, fits] = all()
[names, fits] = kinds();
[more, others] = causal();
names = [names, more];
fits = [fits, others];
end

function fit = one(name)
[names, fits] = all();
fit = fits{strcmp(names, name)};
end

function waitUntil(build, reached)
start = tic;
while ~reached(bartMachineProgress(build, 'Convergence', false)) && toc(start) < 60
    pause(0.01);
end
end

function varargout = stopAfterSamples(build)
waitUntil(build, @(p) p.NumSamplesCompleted >= 5);
bartMachineStop(build);
varargout = cell(1, max(nargout, 1));
[varargout{:}] = bartMachineWait(build);
end

function same = isSame(a, b)
same = strcmp(class(a), class(b)) && isequal(toBytes(a), toBytes(b)) && isequaln(fitResults(a), fitResults(b));
end

function sameModels()
[names, fits] = all();
for i = 1:numel(fits)
    for chains = 1:2
        more = {'NumSamples', 31, 'NumChains', chains};
        build = fits{i}([more, {'Wait', false}]);
        assert(isa(build, 'bartmachine.BartMachineBuild'), names{i});
        model = bartMachineWait(build);
        assert(isSame(model, fits{i}(more)), names{i});
        again = bartMachineWait(build);
        assert(again.Id == model.Id);
        p = bartMachineProgress(build);
        assert(p.Progress == 1 && p.NumSamplesCompleted == 31 && p.Done && ~p.Stopped, names{i});
        assert(isempty(p.Convergence) && isnan(p.SamplingError) && isnan(p.CrossValidated), names{i});
    end
end
end

function stoppedModels()
[names, fits] = kinds();
for i = 1:numel(fits)
    for chains = 1:2
        build = fits{i}({'NumSamples', long(), 'NumChains', chains, 'Wait', false});
        model = stopAfterSamples(build);
        assert(model.NumSamples >= 2 && model.NumSamples < long(), names{i});
        same = false;  % a chain that had not begun is left out where the forests are updated in turn
        for c = 1:chains
            same = same || isSame(model, fits{i}({'NumSamples', model.NumSamples, 'NumChains', c}));
        end
        assert(same, names{i});
        p = bartMachineProgress(build);
        assert(p.Stopped, names{i});
    end
end
end

function stoppedCausal()
[names, fits] = causal();
samples = [20000 long()];  % the propensity model of a Bayesian causal forest is short, that of the other model as long as its outcome model
for i = 1:2
    model = stopAfterSamples(fits{i}({'NumSamples', samples(i), 'NumChains', 1, 'Wait', false}));
    assert(model.NumSamples >= 5, names{i});
    fitted = fitResults(model);
    shorter = fits{i}({'NumSamples', model.NumSamples, 'NumChains', 1, 'Propensity', fitted.propensity});
    assert(isequaln(fitted, fitResults(shorter)), names{i});
end
end

function stoppedTooEarly()
[~, fits] = kinds();
for i = 1:numel(fits)
    build = fits{i}({'NumSamples', 10, 'NumBurnIn', long(), 'Wait', false});
    bartMachineStop(build);
    expectError(@() bartMachineWait(build), 'burn-in', 'bartmachine:failed');
    p = bartMachineProgress(build);
    assert(~p.Failed);
end
[~, fits] = causal();
messages = {'propensity scores', 'propensity scores|burn-in'};  % the scores of a Bayesian causal forest are there soon: it can be in its burn-in already
for i = 1:2
    build = fits{i}({'NumSamples', long(), 'NumBurnIn', long(), 'NumChains', 1, 'Wait', false});
    bartMachineStop(build);
    expectError(@() bartMachineWait(build), messages{i}, 'bartmachine:failed');
end
build = fits{2}({'NumSamples', 10, 'NumBurnIn', long(), 'NumChains', 1, 'Wait', false});  % the scores are there, but the outcome model is in its burn-in
waitUntil(build, @(p) p.Iterations(1, 2) > 0);
bartMachineStop(build);
expectError(@() bartMachineWait(build), 'burn-in', 'bartmachine:failed');
end

function progressOfSeveral()
fit = one('competing_risks');
build = fit({'NumSamples', long(), 'NumChains', 2, 'Wait', false});
waitUntil(build, @(p) p.NumSamplesCompleted > 0);
p = bartMachineProgress(build);
assert(isequal(p.Models, {'event_1', 'event_2'}) && isequal(size(p.Iterations), [2 2]) && numel(p.NumIterations) == 2);
assert(p.Progress > 0 && p.Progress < 1 && p.TimeRemainingEstimate > 0);
assert(~isempty(strfind(evalc('bartMachineProgress(build, ''Verbose'', true);'), '% of the work')));
assert(~isempty(strfind(evalc('disp(build)'), 'background')));
delete(build);
fit = one('causal');
build = fit({'NumSamples', long(), 'NumChains', 1, 'Wait', false});
waitUntil(build, @(p) p.Iterations(1, 1) > 100);
p = bartMachineProgress(build);
assert(isequal(p.Models, {'propensity', 'outcome'}) && p.NumSamplesCompleted == 0 && p.Progress > 0 && p.Progress < 0.5);
delete(build);
fit = one('sequential');
p = bartMachineProgress(fit({'NumSamples', 10, 'Wait', false}));
assert(isequal(p.Models, {'a vs later', 'b vs later'}));
fit = one('hurdle');
p = bartMachineProgress(fit({'NumSamples', 10, 'Wait', false}));
assert(isequal(p.Models, {'zero', 'positive'}));
fit = one('probit');
p = bartMachineProgress(fit({'NumSamples', 10, 'NumChains', 2, 'Wait', false}));
assert(isempty(p.Models) && isequal(size(p.Iterations), [1 2]) && isscalar(p.NumIterations));
end

function clearing()
[~, fits] = all();
for i = 1:numel(fits)
    build = fits{i}({'NumSamples', long(), 'Wait', false});
    delete(build);
end
end

function mistakes()
d = data();
expectError(@() bartmachine.bartMachineHurdle(d.X, [zeros(78, 1); 1; 2], 'Wait', false), 'at least 5 positive', 'bartmachine:invalid');  % which the engine finds
[~, fits] = all();
for i = 1:numel(fits)
    expectError(@() fits{i}({'Wait', 'no'}), 'Wait must be', 'bartmachine:type');
    expectError(@() fits{i}({'Wait', false, 'Progress', @(share) true}), 'Progress', 'bartmachine:invalid');
    expectError(@() fits{i}({'NumTrees', 0, 'Wait', false}), 'num_trees', 'bartmachine:invalid');
end
end

function convergence()
d = data();
more = {'NumSamples', 60, 'Wait', false};
build = bartmachine.bartMachine(d.X, d.varying, d.options{:}, more{:});
model = bartMachineWait(build);
p = bartMachineProgress(build);
c = p.Convergence;
assert(isequal(c.Diagnostics.quantity, {'f(x)'; 'sigma^2'}) && isempty(c.Reason) && c.Every == 1);
assert(isequal([c.NumRows, c.NumChains, c.NumDrawsPerChain], [50 2 30]));
s = summaryValues(model);
assert(c.Diagnostics.rhat(1) == s.rhat);
assert(p.SamplingError > 0);
text = evalc('bartMachineProgress(build, ''Verbose'', true);');
assert(~isempty(strfind(text, 'Split R-hat (ESS): f(x) ')) && ~isempty(strfind(text, '; 2 chains of 30 draws.')));
assert(~isempty(strfind(text, 'Sampling error of the mean prediction: 0.')) && ~isempty(strfind(text, ' of the variance of y (2 chains).')));
p = bartMachineProgress(build, 'Convergence', false);
assert(isempty(p.Convergence) && isnan(p.SamplingError));
build = bartmachine.bartMachine(d.X, d.y, d.options{:}, more{:}, 'NumBurnIn', long());
p = bartMachineProgress(build);
assert(strcmp(p.Convergence.Reason, 'too few draws after the burn-in') && isnan(p.SamplingError));
assert(~isempty(strfind(evalc('disp(build)'), 'Split R-hat: not known (too few draws after the burn-in).')));
delete(build);
build = bartmachine.bartMachineOrdinal(d.X, d.classes, 'Levels', [1 2 3], d.options{:}, more{:});
bartMachineWait(build);
p = bartMachineProgress(build);
assert(isequal(p.Convergence.Diagnostics.quantity, {'f(x)'}) && isnan(p.SamplingError) && isempty(strfind(evalc('disp(build)'), 'Sampling error')));
end

function varargout = cv(y, varargin)
d = data();
varargout = cell(1, max(nargout, 1));
[varargout{:}] = bartmachine.bartMachineCV(d.X, y, d.options{:}, 'NumChains', 1, 'NumSamples', 30, 'NumTreesCvs', [4 8], 'KCvs', [1 2], 'KFolds', 2, varargin{:});
end

function sameCv()
d = data();
prior = {'HeteroskedasticCvs', [false true]};
cases = {d.y, {}; d.y, {'ShareModels', false, 'NumCutsCvs', [0 5], 'SparseCvs', [true false]}; d.y, {'SampleKCvs', [false true], 'NumChains', 2}; ...
         d.y, {'Search', 'random', 'SearchBudget', 3, 'AlphaCvs', [0.5 0.95]}; d.y, {'Search', 'halving', 'SearchBudget', 3}; d.y, {'Search', 'bayesopt', 'SearchBudget', 4}; ...
         d.y, {'CvChainShare', 0.5}; d.y, {'LossFunction', 'log_density'}; d.binary, {}; d.binary, {'LossFunction', 'misclassification'}; d.varying, prior; d.y, prior; ...
         d.varying, {'Heteroskedastic', true, 'VariancePriorSd', 0.4}; exp(d.y / 5), {'ResponseTransform', 'log'}; exp(d.varying / 5), [{'ResponseTransform', 'log'}, prior]; ...
         d.classes, {'Levels', [1 2 3]}; d.classes, {'Levels', [1 2 3], 'Search', 'random', 'SearchBudget', 3}; d.texts, {}; ...
         d.texts, {'MulticlassMethod', 'sequential', 'LossFunction', 'log'}};
for i = 1:size(cases, 1)
    build = cv(cases{i, 1}, cases{i, 2}{:}, 'Wait', false);
    [model, stats] = bartMachineWait(build);
    [waited, expected] = cv(cases{i, 1}, cases{i, 2}{:});
    where = sprintf('case %d', i);
    assert(strcmp(class(model), class(waited)) && isequal(toBytes(model), toBytes(waited)) && isequal(model.Classes, waited.Classes), where);
    assert(isequaln(stats, expected), where);
    p = bartMachineProgress(build);
    assert(p.Progress == 1 && p.CrossValidated == 1 && p.NumSamplesCompleted == 30 && isempty(p.Convergence), where);
end
end

function numberOfDraws()
% the default number of draws is 1500 if K is drawn, else 1000
d = data();
more = {d.X, d.binary, 'NumTreesCvs', 4, 'KCvs', 2, 'SampleKCvs', [true false], 'KFolds', 2, 'NumBurnIn', 20, 'NumChains', 1, 'Seed', 3, 'NumThreads', 2};
build = bartmachine.bartMachineCV(more{:}, 'Wait', false);
model = bartMachineWait(build);
assert(isequal(toBytes(model), toBytes(bartmachine.bartMachineCV(more{:}))));
p = bartMachineProgress(build);
assert(p.NumSamples == model.NumSamples && p.NumSamplesCompleted == model.NumSamples && p.Progress == 1);
end

function stoppedCv()
d = data();
text = evalc('build = cv(d.y, ''NumSamples'', long(), ''Wait'', false, ''Verbose'', true);');
assert(strcmp(text, sprintf('bartMachine cross-validates in the background...\n')));
p = bartMachineProgress(build);
assert(p.CrossValidated < 1 && p.NumSamplesCompleted == 0);
bartMachineStop(build);
expectError(@() bartMachineWait(build), 'during the cross-validation', 'bartmachine:failed');
% few and short chains in the folds, so that the last model is the long one
short = {'NumSamples', 400000, 'CvChainShare', 0.0001, 'Wait', false};
[model, stats] = stopAfterSamples(cv(d.y, short{:}));
isLastModel(d, d.y, model, stats, 12, @bartmachine.bartMachine, {});
noise = {'Heteroskedastic', true, 'NumVarianceTrees', 5};
[model, stats] = stopAfterSamples(cv(d.varying, short{:}, noise{:}));
isLastModel(d, d.varying, model, stats, 4, @bartmachine.bartMachineExtended, noise);
end

function isLastModel(d, y, model, stats, settings, f, more)
s = stats.CvStats;
assert(model.NumSamples >= 5 && model.NumSamples < 400000 && numel(s.k) == settings);
shorter = f(d.X, y, d.options{:}, 'NumChains', 1, 'NumTrees', s.num_trees(1), 'K', s.k(1), 'Nu', s.nu(1), 'Q', s.q(1), 'Alpha', s.alpha(1), 'NumSamples', model.NumSamples, more{:});
assert(isequal(toBytes(model), toBytes(shorter)));
end

function mistakesOfCv()
d = data();
expectError(@() cv(d.y, 'KCvs', -1, 'Wait', false), '.', 'bartmachine:invalid');
expectError(@() cv(d.texts, 'Search', 'random', 'Wait', false), 'grid only', 'bartmachine:invalid');
expectError(@() cv(d.y, 'Wait', 'no'), 'Wait must be', 'bartmachine:type');
expectError(@() cv(d.binary, 'LossFunction', 'log_density', 'Wait', false), '.', 'bartmachine:invalid');
expectError(@() cv(d.y, 'Wait', false, 'Progress', @(share) true), 'Progress', 'bartmachine:invalid');
end
