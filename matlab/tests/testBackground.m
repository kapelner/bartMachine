function tests = testBackground()
%TESTBACKGROUND Models that are built in the background: 'Wait', false and bartmachine.BartMachineBuild.
tests = {@sameModel, @sameExtended, @sameOrdinal, @stopped, @stoppedHeteroskedastic, @progress, @inTheBurnIn, @clearing, @refusals};
end

function n = long(), n = 2000000; end   % far more samples than any test waits for

function untilSamples(build)
start = tic;
p = bartMachineProgress(build);
while p.NumSamplesCompleted < 5 && toc(start) < 60
    pause(0.01);
    p = bartMachineProgress(build);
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
expectError(@() bartmachine.bartMachine(X, groups(1 + mod(0:79, 3))', options{:}, 'Wait', false), 'unordered classes', 'bartmachine:invalid');
expectError(@() bartmachine.bartMachine(X, y, options{:}, 'Wait', false, 'Progress', @(share) true), 'Progress', 'bartmachine:invalid');
expectError(@() bartmachine.bartMachine(X, y, options{:}, 'Wait', 'no'), 'Wait must be', 'bartmachine:type');
expectError(@() bartmachine.bartMachineCV(X, y, options{:}, 'Wait', false), 'Wait', 'bartmachine:invalid');
expectError(@() bartmachine.bartMachine(X, y, options{:}, 'NumTrees', 0, 'Wait', false), 'num_trees', 'bartmachine:invalid');
model = bartmachine.bartMachine(X, groups(1 + mod(0:79, 3))', options{:}, 'Wait', true);
assert(isa(model, 'bartmachine.MulticlassModel'));
end
