function tests = testMulticlass()
%TESTMULTICLASS Multiclass models against bindings/reference/multiclass: fitted, the bytes of <method>.bart and the "fit." lines; loaded, every
%other number of <method>_predictions.txt, exactly.
tests = {@sequentialFits, @probitIndependentFits, @probitFits, @sequentialLoads, @probitIndependentLoads, @probitLoads, @whatAModelHolds, ...
         @fitMakesAMulticlassModel, @refusals, @progressAndStopping};
end

function sequentialFits(), fitted('sequential'); end
function probitIndependentFits(), fitted('probit_independent'); end
function probitFits(), fitted('probit'); end
function sequentialLoads(), loaded('sequential'); end
function probitIndependentLoads(), loaded('probit_independent'); end
function probitLoads(), loaded('probit'); end

function r = ref()
persistent cached
if isempty(cached)
    folder = referenceFolder('multiclass');
    d = readColumns(fullfile(folder, 'data.csv'));
    num = @(name) cellfun(@(t) sscanf(t, '%f'), d.(name));
    cached.folder = folder;
    cached.X = struct('x1', num('x1'), 'x2', num('x2'), 'g', {d.g});
    cached.y = d.y;
    % options.txt: name=value lines; lines with a colon are notes (the classes, and the settings of a method)
    lines = regexp(strtrim(fileread(fullfile(folder, 'options.txt'))), '\r?\n', 'split');
    cached.common = {};
    cached.notes = struct();
    for i = 1:numel(lines)
        if any(lines{i} == ':')
            colon = find(lines{i} == ':', 1);
            cached.notes.(strtrim(lines{i}(1:colon - 1))) = strtrim(lines{i}(colon + 1:end));
        else
            pair = regexp(lines{i}, '=', 'split');
            cached.common = [cached.common, {pair{1}, str2double(pair{2})}];
        end
    end
end
r = cached;
end

function o = methodOptions(method)
r = ref();
o = {};
if isfield(r.notes, method)
    [name, rest] = strtok(r.notes.(method), ' ');
    labels = strtrim(regexp(strtrim(rest), ',', 'split'));
    if strcmp(name, 'class_order'), o = {'ClassOrder', labels}; else, o = {'ReferenceClass', labels{1}}; end
end
end

function model = fitMethod(method, threads, varargin)
r = ref();
o = [{'MulticlassMethod', method}, methodOptions(method), r.common, {'NumThreads', threads}, varargin];
model = bartmachine.bartMachineMulticlass(r.X, r.y, o{:});
end

function X = first(X)
names = fieldnames(X);
for i = 1:numel(names), X.(names{i}) = X.(names{i})(1:10); end
end

function v = byLabel(lines, label)
v = lines(strcmp({lines.Label}, label)).Values;
end

function fitted(method)
r = ref();
file = fopen(fullfile(r.folder, [method '.bart']), 'r');
expected = fread(file, Inf, '*uint8')';
fclose(file);
want = readLines(fullfile(r.folder, [method '_predictions.txt']));
for threads = [1 4]
    model = fitMethod(method, threads);
    assert(isequal(model.toBytes(), expected), 'fitting %s with %d threads does not give the bytes of the reference', method, threads);
    results = model.fitResults();
    for key = {'p_hat_train', 'counts', 'misclassified', 'brier', 'log_loss'}
        assert(isequal(results.(key{1})(:), byLabel(want, ['fit.' key{1}])), '%s differs', key{1});
    end
end
mask = @(text) regexprep(text, 'built in [0-9.]+ (secs|mins)', 'built in TIME');
printed = fileread(fullfile(r.folder, ['summary_' method '_fit.txt']));
assert(strcmp(mask(model.summary()), mask(printed)), 'the summary of %s is not R''s', method);
assert(strcmp(evalc('disp(model)'), model.summary()), 'disp does not show the summary');
end

function loaded(method)
r = ref();
model = bartmachine.bartMachineLoad(fullfile(r.folder, [method '.bart']));
assert(isa(model, 'bartmachine.MulticlassModel') && strcmp(model.Method, method) && strcmp(model.Kind, ['multiclass_' method]));
assert(isequal(model.Classes, {'hi', 'lo', 'mid'}));
assert(isempty(fieldnames(model.fitResults())));
assert(strcmp(model.summary(), fileread(fullfile(r.folder, ['summary_' method '_loaded.txt']))), 'the summary of the loaded %s is not R''s', method);
want = readLines(fullfile(r.folder, [method '_predictions.txt']));
for threads = [1 4]
    assert(isequal(reshape(model.predict(first(r.X), 'NumThreads', threads), [], 1), byLabel(want, 'probabilities.mean')));
    assert(isequal(reshape(model.bartMachineGetPosterior(first(r.X), 'NumThreads', threads), [], 1), byLabel(want, 'probabilities.draws')));
    assert(isequal(reshape(model.calcCredibleIntervals(first(r.X), 'ConfLevel', 0.95, 'NumThreads', threads), [], 1), byLabel(want, 'credible_intervals')));
end
end

function whatAModelHolds()
r = ref();
model = fitMethod('probit', 1);
assert(isequal([model.NumClasses, model.NumSamples, model.NumTrees], [3 100 10]));
assert(strcmp(model.ReferenceClass, 'lo') && isequal(size(model.covariances()), [2 2 100]));
sequential = fitMethod('sequential', 1);
assert(isequal(sequential.ClassOrder, {'lo', 'mid', 'hi'}));
labels = model.predictClass(first(r.X));
assert(all(ismember(labels, model.Classes)));
e = model.errors(r.y(1:10), model.predict(first(r.X)));
assert(sum(e.counts(:)) == 10);
end

function fitMakesAMulticlassModel()
r = ref();
model = bartmachine.bartMachine(r.X, r.y, r.common{:}, 'NumThreads', 1);
assert(isa(model, 'bartmachine.MulticlassModel') && strcmp(model.Method, 'probit_independent'));
codes = cellfun(@(v) find(strcmp(v, {'lo', 'mid', 'hi'})), r.y);
numbers = bartmachine.bartMachine(r.X, codes, 'Classification', true, r.common{:}, 'NumSamples', 20, 'NumThreads', 1);
assert(isequal(numbers.Classes, [1 2 3]));
end

function refusals()
r = ref();
two = repmat({'a'; 'b'}, numel(r.y) / 2, 1);
expectError(@() bartmachine.bartMachineMulticlass(r.X, two), 'at least 3');
expectError(@() bartmachine.bartMachineMulticlass(r.X, r.y, 'MulticlassMethod', 'sequential', 'ClassOrder', {'lo', 'nope'}), 'not a class');
expectError(@() bartmachine.bartMachineMulticlass(r.X, r.y, 'ClassOrder', {'lo', 'mid', 'hi'}, r.common{:}, 'NumThreads', 1), 'class_order is only');
expectError(@() bartmachine.bartMachineMulticlass(r.X, r.y, 'MulticlassMethod', 'softmax'), 'MulticlassMethod');
holes = r.X;
holes.x1(1) = NaN;
expectError(@() bartmachine.bartMachineMulticlass(holes, r.y, r.common{:}, 'NumThreads', 1), 'missing');
expectError(@() bartmachine.bartMachineLoad(fullfile(r.folder, 'probit.bart'), 'Classes', {'a', 'b'}), 'labels');
end

function progressAndStopping()
shares('reset');
fitMethod('sequential', 1, 'Progress', @shares);
assert(~isempty(shares('get')));
expectError(@() fitMethod('probit', 1, 'Progress', @(share) false), 'stopped', 'bartmachine:interrupted');
end
