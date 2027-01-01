function tests = testBackground()
%TESTBACKGROUND Models that are built in the background: 'Wait', false and bartmachine.BartMachineBuild.
tests = {@sameModel, @sameExtended, @sameOrdinal, @stopped, @stoppedHeteroskedastic, @progress, @watched, @watchedOnce, @inTheBurnIn, @clearing, @refusals};
end

function n = long(), n = 2000000; end   % far more samples than any test waits for

function untilSamples(build)
start = tic;
p = bartMachineProgress(build, 'Convergence', false);
while p.NumSamplesCompleted < 5 && toc(start) < 60
    pause(0.01);
    p = bartMachineProgress(build, 'Convergence', false);
end
end

function isSame(make, class)
build = make({'Wait', false});
assert(isa(build, 'bartmachine.BartMachineBuild'));
model = bartMachineWait(build);
waited = make({});
assert(isa(model, class) && isa(waited, class));
assert(isequal(toBytes(model), toBytes(waited)));
assert(isequal(model.Classes, waited.Classes));
again = bartMachineWait(build);
assert(again.Id == model.Id);
p = bartMachineProgress(build);
assert(p.Done && ~p.Stopped && ~p.Failed && p.Progress == 1 && p.NumSamplesCompleted == 40 && isnan(p.TimeRemainingEstimate));
end

function sameModel()
[X, y, options] = small();
isSame(@(o) bartmachine.bartMachine(X, y, options{:}, o{:}), 'bartmachine.BartModel');
isSame(@(o) bartmachine.bartMachine(X, y, options{:}, 'Thin', 2, o{:}), 'bartmachine.BartModel');
labels = {'low', 'high'};
isSame(@(o) bartmachine.bartMachine(X, labels(1 + (y > 2))', options{:}, o{:}), 'bartmachine.BartModel');
end

function sameExtended()
[X, y, options] = small();
class = 'bartmachine.ExtendedModel';
isSame(@(o) bartmachine.bartMachine(X, y, options{:}, 'Quantile', 0.8, o{:}), class);
isSame(@(o) bartmachine.bartMachine(X, y + 1, options{:}, 'ResponseTransform', 'log', o{:}), class);
isSame(@(o) bartmachine.bartMachine(X, y, options{:}, 'NonparametricErrors', true, o{:}), class);
isSame(@(o) bartmachine.bartMachineExtended(X, y, options{:}, 'Heteroskedastic', true, o{:}), class);
isSame(@(o) bartmachine.bartMachineExtended(X, y, options{:}, 'LinearCovariates', 'x2', o{:}), class);
isSame(@(o) bartmachine.bartMachineExtended(X, y, options{:}, 'Censored', y > 3, o{:}), class);
end

function sameOrdinal()
[X, y, options] = small();
isSame(@(o) bartmachine.bartMachineOrdinal(X, 1 + (y > 1.3) + (y > 2.6), 'Levels', [1 2 3], options{:}, o{:}), 'bartmachine.ExtendedModel');
end

function stopsLike(fit)
build = fit(long(), {'Wait', false});
untilSamples(build);
p = bartMachineProgress(build);
assert(~p.Done && ~p.Stopped && p.Progress > 0 && p.Progress < 1 && p.TimeRemainingEstimate > 0 && numel(p.Iterations) == 1 && p.NumSamples == long());
bartMachineStop(build);
model = bartMachineWait(build);
assert(model.NumSamples >= 5 && model.NumSamples < long());
assert(isequal(toBytes(model), toBytes(fit(model.NumSamples, {}))));
p = bartMachineProgress(build);
assert(p.Stopped && p.Done);
end

function stopped()
[X, y, options] = small();
stopsLike(@(n, o) bartmachine.bartMachine(X, y, options{:}, 'NumChains', 1, 'NumSamples', n, o{:}));
stopsLike(@(n, o) bartmachine.bartMachine(X, y, options{:}, 'NumChains', 1, 'Thin', 3, 'NumSamples', n, o{:}));
end

function stoppedHeteroskedastic()
[X, y, options] = small();
stopsLike(@(n, o) bartmachine.bartMachineExtended(X, y, options{:}, 'NumChains', 1, 'Heteroskedastic', true, 'NumSamples', n, o{:}));
end

function progress()
[X, y, options] = small();
build = bartmachine.bartMachine(X, y, options{:}, 'NumSamples', long(), 'Wait', false);
untilSamples(build);
assert(~isempty(strfind(evalc('disp(build)'), 'bart_machine_wait() returns the model')));
assert(~isempty(strfind(evalc('bartMachineProgress(build, ''Verbose'', true);'), 'draws after the burn-in')));
assert(isempty(evalc('p = bartMachineProgress(build);')));
assert(strncmp(evalc('bartMachineStop(build, ''Verbose'', true);'), 'Stopping', 8));
bartMachineWait(build);
assert(strncmp(evalc('bartMachineStop(build, ''Verbose'', true);'), 'Nothing to stop', 15));
end

function isSameWatched(make, quantity)
set(0, 'DefaultFigureVisible', 'off');
build = make({'Wait', false});
before = numel(findall(0, 'Type', 'figure'));
p = bartMachineWatch(build, 'TimeDelayInSeconds', 0.1);  % the build may have ended before the first look
assert(p.Done && ~p.Failed && p.NumSamplesCompleted == 300);
assert(numel(findall(0, 'Type', 'figure')) == before + 1);  % one window
ax = findobj(gcf(), 'Type', 'axes');
titles = '';
for i = 1:numel(ax)
    t = get(get(ax(i), 'Title'), 'String');
    if iscell(t), t = strjoin(t(:)', ' '); end
    titles = [titles, ' ', reshape(char(t)', 1, [])]; %#ok<AGROW>
end
if strcmp(quantity, 'sigsq'), name = 'Sigsq by MCMC Iteration'; else, name = 'Number of Leaves by MCMC Iteration'; end
assert(~isempty(strfind(titles, name)));
assert(isequal(reshape(p.Draws.chain, [], 1), [ones(p.NumIterations + 1, 1); 2 * ones(p.NumIterations + 1, 1)]));
assert(isequal(reshape(p.Draws.iteration, [], 1), repmat((0:p.NumIterations)', 2, 1)));
if isstruct(p.Draws), names = fieldnames(p.Draws); else, names = p.Draws.Properties.VariableNames; end
assert(any(strcmp(names, 'sigsq')) == strcmp(quantity, 'sigsq') && all(p.Draws.num_leaves >= 1));
assert(isequal(toBytes(bartMachineWait(build)), toBytes(make({}))));
p = bartMachineWatch(build);  % after the end: one look, whatever the delay
assert(p.Done);
close all;
end

function watched()
[X, y, options] = small();
options = [options, {'NumSamples', 300, 'NumChains', 2}];
labels = {'low', 'high'};
isSameWatched(@(o) bartmachine.bartMachine(X, y, options{:}, o{:}), 'sigsq');
isSameWatched(@(o) bartmachine.bartMachine(X, labels(1 + (y > 2))', options{:}, o{:}), 'num_leaves');
isSameWatched(@(o) bartmachine.bartMachineExtended(X, y, options{:}, 'Heteroskedastic', true, o{:}), 'num_leaves');
isSameWatched(@(o) bartmachine.bartMachineOrdinal(X, 1 + (y > 1.3) + (y > 2.6), 'Levels', [1 2 3], options{:}, o{:}), 'num_leaves');
end

function watchedOnce()
set(0, 'DefaultFigureVisible', 'off');
[X, y, options] = small();
build = bartmachine.bartMachine(X, y, options{:}, 'NumSamples', long(), 'Wait', false);
untilSamples(build);
p = bartMachineWatch(build, 'Once', true);
assert(~p.Done && max(p.Draws.iteration) >= 20 && ~isempty(p.Convergence));
assert(~isfield(bartMachineProgress(build), 'Draws'));
assert(~isempty(strfind(evalc('bartMachineWatch(build, ''Once'', true, ''Verbose'', true);'), 'draws after the burn-in')));
p = bartMachineProgress(build);
assert(~p.Done && ~p.Stopped);
delete(build);
% not the long one: after a stop the convergence is that of all its draws, which takes long
build = bartmachine.bartMachine(X, y, options{:}, 'Wait', false);
model = bartMachineWait(build);
p = bartMachineWatch(build, 'Once', true);
record = samplerRecord(model);
assert(isequal(reshape(p.Draws.sigsq, [], 1), record.Sigsqs(:)));
wrong = {0, 0.05, -1, NaN, Inf, 'x'};
for i = 1:numel(wrong)
    expectError(@() bartMachineWatch(build, 'TimeDelayInSeconds', wrong{i}), 'TimeDelayInSeconds', 'bartmachine:invalid');
end
groups = {'a', 'b', 'c'};
several = bartmachine.bartMachine(X, groups(1 + mod(0:79, 3))', options{:}, 'Wait', false);  % several forests
expectError(@() bartMachineWatch(several, 'Once', true), 'There is nothing to plot: this kind of model does not show its draws while it is built.', 'bartmachine:invalid');
close all;
end

function inTheBurnIn()
[X, y, options] = small();
build = bartmachine.bartMachine(X, y, options{:}, 'NumBurnIn', long(), 'Wait', false);
bartMachineStop(build);
expectError(@() bartMachineWait(build), 'burn-in', 'bartmachine:failed');
end

function clearing()
[X, y, options] = small();
for i = 1:5
    build = bartmachine.bartMachine(X, y, options{:}, 'NumSamples', long(), 'Wait', false);
    delete(build);
end
end

function refusals()
[X, y, options] = small();
groups = {'a', 'b', 'c'};
expectError(@() bartmachine.bartMachine(X, y, options{:}, 'Wait', false, 'Progress', @(share) true), 'Progress', 'bartmachine:invalid');
expectError(@() bartmachine.bartMachine(X, y, options{:}, 'Wait', 'no'), 'Wait must be', 'bartmachine:type');
expectError(@() bartmachine.kFoldCv(X, y, struct(), options{:}, 'Wait', false), 'Wait', 'bartmachine:invalid');
expectError(@() bartmachine.bartMachine(X, y, options{:}, 'NumTrees', 0, 'Wait', false), 'num_trees', 'bartmachine:invalid');
model = bartmachine.bartMachine(X, groups(1 + mod(0:79, 3))', options{:}, 'Wait', true);
assert(isa(model, 'bartmachine.MulticlassModel'));
end
