function tests = testWrappers()
%TESTWRAPPERS The models built on the existing fits against bindings/reference/wrappers: fitted, the bytes of <kind>.bart; loaded, every number of
%<kind>_predictions.txt, exactly.
tests = {@causalFits, @survivalFits, @competingRisksFits, @recurrentFits, @hurdleFits, @causalLoads, @survivalLoads, @competingRisksLoads, ...
         @recurrentLoads, @hurdleLoads, @whatAModelHolds, @loadDispatches, @refusals, @optionsChangeTheModel, @sparseDefault, @sparseCovariatesOnly, ...
         @nameOfAnAddedColumn, @progressAndStopping};
end

function causalFits(), fitted('causal'); end
function survivalFits(), fitted('survival'); end
function competingRisksFits(), fitted('competing_risks'); end
function recurrentFits(), fitted('recurrent'); end
function hurdleFits(), fitted('hurdle'); end
function causalLoads(), loaded('causal'); end
function survivalLoads(), loaded('survival'); end
function competingRisksLoads(), loaded('competing_risks'); end
function recurrentLoads(), loaded('recurrent'); end
function hurdleLoads(), loaded('hurdle'); end

function sparseDefault()
% off by default for causal effects only; an empty value is the default
r = ref();
bytes = @(kind, sparse) toBytes(fitKind(kind, 1, 'Sparse', sparse));
defaults = bartmachine.defaultOptions();
assert(defaults.Sparse == -1);
unset = toBytes(fitKindWithoutSparse('causal'));
assert(isequal(unset, bytes('causal', false)) && isequal(unset, bytes('causal', -1)));
assert(isequal(bytes('causal', true), fileBytes(fullfile(r.folder, 'causal.bart'))) && ~isequal(unset, bytes('causal', true)));
unset = toBytes(fitKindWithoutSparse('hurdle'));
assert(isequal(unset, fileBytes(fullfile(r.folder, 'hurdle.bart'))) && isequal(unset, bytes('hurdle', true)) && ~isequal(unset, bytes('hurdle', false)));
end

function sparseCovariatesOnly()
% the sparse prior for the covariates, but not for the treatment and the propensity score
r = ref();
file = fullfile(r.folder, 'causal_sparse_x.bart');
for threads = [1 4]
    m = fitKind('causal', threads, 'SparseCovariatesOnly', true);
    assert(isequal(m.toBytes(), fileBytes(file)));
end
got = predictions(bartmachine.bartMachineLoad(file), 'causal', 1);
want = readLines(fullfile(r.folder, 'causal_sparse_x_predictions.txt'));
for i = 1:numel(want)
    values = got{2}.(strrep(want(i).Label, 'effects.', ''));
    assert(isequal(values(:), want(i).Values(:)), '%s differs', want(i).Label);
end
m = fitKind('causal', 1, 'Sparse', [], 'SparseCovariatesOnly', true);  % Sparse need not be given
assert(isequal(m.toBytes(), fileBytes(file)));
m = fitKind('causal', 1, 'SparseCovariatesOnly', false);
assert(isequal(m.toBytes(), fileBytes(fullfile(r.folder, 'causal.bart'))));
expectError(@() fitKind('causal', 1, 'Sparse', false, 'SparseCovariatesOnly', true), 'cannot be combined with sparse = FALSE');
expectError(@() fitKind('causal', 1, 'CovPriorVec', [1 1 1], 'AddedWeights', [1 1], 'SparseCovariatesOnly', true), 'of the covariates only');
end

function model = fitKindWithoutSparse(kind)
r = ref();
at = find(strcmp(r.common(1:2:end), 'sparse')) * 2 - 1;
o = r.common;
o([at, at + 1]) = [];
o = [o, {'NumThreads', 1}];
if strcmp(kind, 'causal'), model = bartmachine.bartMachineCausal(r.X, r.num.treatment, r.num.y, o{:});
else, model = bartmachine.bartMachineHurdle(r.X, r.num.y_hurdle, o{:}); end
end

function r = ref()
persistent cached
if isempty(cached)
    folder = referenceFolder('wrappers');
    d = readColumns(fullfile(folder, 'data.csv'));
    num = @(name) cellfun(@(t) sscanf(t, '%f'), d.(name));
    cached.folder = folder;
    cached.X = struct('x1', num('x1'), 'x2', num('x2'), 'g', {d.g});
    cached.num = struct('treatment', num('treatment'), 'y', num('y'), 'time', num('time'), 'event', num('event'), 'cause', num('cause'), ...
                        'end_time', num('end_time'), 'y_hurdle', num('y_hurdle'));
    % options.txt: name=value per line; a note in parentheses says which kinds a line is for
    lines = regexp(strtrim(fileread(fullfile(folder, 'options.txt'))), '\r?\n', 'split');
    cached.common = {};
    cached.events = {};
    for i = 1:numel(lines)
        [assignment, note] = strtok(strtrim(lines{i}), ' ');
        pair = regexp(assignment, '=', 'split');
        if ~isempty(strtrim(note)), cached.events = [cached.events, {pair{1}, str2double(pair{2})}];
        else, cached.common = [cached.common, {pair{1}, str2double(pair{2})}]; end
    end
    t = readColumns(fullfile(folder, 'event_times.csv'));
    subject = cellfun(@(v) sscanf(v, '%f'), t.subject);
    times = cellfun(@(v) sscanf(v, '%f'), t.time);
    n = numel(cached.num.y);
    cached.histories = arrayfun(@(i) times(subject == i), (1:n)', 'UniformOutput', false);
end
r = cached;
end

function X = rows(X, from, to)
names = fieldnames(X);
for i = 1:numel(names), X.(names{i}) = X.(names{i})(from:to); end
end

function model = fitKind(kind, threads, varargin)
r = ref();
o = [r.common, {'NumThreads', threads}, varargin];
switch kind
    case 'causal', model = bartmachine.bartMachineCausal(r.X, r.num.treatment, r.num.y, o{:});
    case 'survival', model = bartmachine.bartMachineSurvival(r.X, r.num.time, r.num.event, r.events{:}, o{:});
    case 'competing_risks', model = bartmachine.bartMachineCompetingRisks(r.X, r.num.time, r.num.cause, r.events{:}, o{:});
    case 'recurrent', model = bartmachine.bartMachineRecurrent(r.X, r.histories, r.num.end_time, o{:});
    otherwise, model = bartmachine.bartMachineHurdle(r.X, r.num.y_hurdle, o{:});
end
end

function bytes = fileBytes(path)
file = fopen(path, 'r');
bytes = fread(file, Inf, '*uint8')';
fclose(file);
end

function summaryIs(text, expected, kind)
assert(strcmp(text, expected), 'the printed summary of %s is not R''s. It is\n%s\nand R''s is\n%s', kind, text, expected);
end

function fitted(kind)
r = ref();
expected = fileBytes(fullfile(r.folder, [kind '.bart']));
for threads = [1 4]
    model = fitKind(kind, threads);
    assert(strcmp(model.Kind, kind));
    assert(isequal(model.toBytes(), expected), 'fitting %s with %d threads does not give the bytes of the reference', kind, threads);
end
summaryIs(model.summary(), fileread(fullfile(r.folder, ['summary_' kind '_fit.txt'])), kind);
assert(strcmp(evalc('disp(model)'), model.summary()), 'disp does not show the summary');
end

function out = predictions(model, kind, threads)
r = ref();
first = rows(r.X, 1, 10);
switch kind
    case 'causal', out = {'effects', model.predict(first, 'ConfLevel', 0.95, 'NumThreads', threads)};
    case {'survival', 'competing_risks'}
        out = {'curves', model.predict(first, 'ConfLevel', 0.95, 'NumThreads', threads), ...
               'hazard_ratio', model.bartMachineHazardRatio(first, rows(r.X, 11, 20), 'Event', 1, 'ConfLevel', 0.95, 'NumThreads', threads)};
    case 'recurrent', out = {'recurrent', model.predict(first, r.histories(1:10), r.num.end_time(1:10), 'ConfLevel', 0.95, 'NumThreads', threads)};
    otherwise, out = {'hurdle', model.predict(first, 'ConfLevel', 0.95, 'NumThreads', threads)};
end
end

function loaded(kind)
r = ref();
model = bartmachine.bartMachineLoad(fullfile(r.folder, [kind '.bart']));
assert(isa(model, 'bartmachine.WrapperModel') && strcmp(model.Kind, kind));
assert(isempty(fieldnames(model.fitResults())));
summaryIs(model.summary(), fileread(fullfile(r.folder, ['summary_' kind '_loaded.txt'])), ['the loaded ' kind]);
want = readLines(fullfile(r.folder, [kind '_predictions.txt']));
for threads = [1 4]
    got = predictions(model, kind, threads);
    labels = {};
    for k = 1:2:numel(got)
        names = fieldnames(got{k + 1});
        for j = 1:numel(names), labels{end + 1} = {[got{k} '.' names{j}], got{k + 1}.(names{j})}; end %#ok<AGROW>
    end
    assert(numel(labels) == numel(want), 'the results of %s have %d names and the file %d', kind, numel(labels), numel(want));
    for i = 1:numel(want)
        assert(strcmp(labels{i}{1}, want(i).Label), 'result %d is %s and the file has %s', i, labels{i}{1}, want(i).Label);
        expected = want(i).Values;
        if strcmp(want(i).Label, 'recurrent.record_subject'), expected = expected + 1; end  % the file counts the subjects from 0, MATLAB from 1
        assert(isequal(labels{i}{2}(:), expected), '%s of %s differs', want(i).Label, kind);  % exact
    end
end
end

function whatAModelHolds()
model = fitKind('causal', 1);
assert(isequal(model.Roles, {'outcome', 'propensity'}) && isequal(model.NumTrees, [10 10]) && model.NumSamples == 100);
assert(isequal({model.Columns.Name}, {'x1', 'x2', 'g'}) && isequal(model.Columns(3).Levels, {'a', 'b', 'c'}));
assert(isequal(model.Features, {'x1', 'x2', 'g_a', 'g_b', 'g_c'}) && model.ConfLevel == 0.95 && ~model.UseMissingData);
r = model.fitResults();
assert(isequal(size(r.cate_draws), [80 100]) && isfield(r, 'propensity'));
e = model.estimates();
assert(numel(e.estimate) == 3);
m = fitKind('survival', 1);
s = m.fitResults();
assert(isfield(s, 'record_y'));
assert(s.record_subject(1) == 1 && max(s.record_subject) == 80 && s.record_time(1) == 1);  % subjects and times from 1
path = [tempname() '.bart'];
model.bartMachineSave(path);
again = bartmachine.bartMachineLoad(path);
delete(path);
assert(isequal(again.toBytes(), model.toBytes()));
end

function loadDispatches()
r = ref();
for kind = {'causal', 'survival', 'competing_risks', 'recurrent', 'hurdle'}
    assert(isa(bartmachine.bartMachineLoad(fullfile(r.folder, [kind{1} '.bart'])), 'bartmachine.WrapperModel'));
end
assert(isa(bartmachine.bartMachineLoad(fullfile(referenceFolder('regression'), 'model.bart')), 'bartmachine.BartModel'));
expectError(@() bartmachine.bartMachineLoad(fullfile(r.folder, 'hurdle.bart'), 'Classes', {'a', 'b'}), 'only a classification');
end

function refusals()
r = ref();
hurdle = bartmachine.bartMachineLoad(fullfile(r.folder, 'hurdle.bart'));
expectError(@() hurdle.bartMachineHazardRatio(r.X, r.X), 'for survival');
holes = r.X;
holes.x1(1) = NaN;
expectError(@() bartmachine.bartMachineHurdle(holes, r.num.y_hurdle, r.common{:}, 'NumThreads', 1), 'missing');
expectError(@() hurdle.predict(struct('x1', NaN, 'x2', 0.5, 'g', {{'a'}})), 'missing');
expectError(@() bartmachine.bartMachineHurdle(r.X, r.num.y_hurdle, 'NumTree', 10), 'no option');
expectError(@() bartmachine.bartMachineHurdle(r.X, r.num.y_hurdle, 'FactorOrders', 2, r.common{:}, 'NumThreads', 1), 'factor_orders');
expectError(@() bartmachine.bartMachineHurdle(r.X, r.num.y_hurdle, 'ConfLevel', 1.5, r.common{:}, 'NumThreads', 1), 'conf_level');
expectError(@() bartmachine.bartMachineHurdle(r.X, r.num.y_hurdle, 'NumTimePoints', 3), 'no option');
expectError(@() bartmachine.bartMachineCausal(r.X, r.num.treatment, r.num.y, 'OverlapRule', 'max'), 'OverlapRule');
expectError(@() bartmachine.bartMachineSurvival(r.X, r.num.time, r.num.cause), 'bartMachineCompetingRisks');
expectError(@() bartmachine.bartMachineCompetingRisks(r.X, r.num.time, r.num.event), 'bartMachineSurvival');
expectError(@() bartmachine.bartMachineSurvival(r.X, r.num.time, r.num.event, 'AddedWeights', 1, r.common{:}, 'NumThreads', 1), 'added_weights');
expectError(@() bartmachine.bartMachineHurdle(r.X, r.num.y_hurdle(1:5)), 'per row');
causal = bartmachine.bartMachineLoad(fullfile(r.folder, 'causal.bart'));
expectError(@() causal.predict(rows(r.X, 1, 3), 'NewPropensity', [0.5 0.5 0.5]), 'propensity');
expectError(@() hurdle.predict(struct('x1', 0.1, 'g', {{'a'}})), 'no column');
end

function optionsChangeTheModel()
r = ref();
m = fitKind('hurdle', 1);
base = m.toBytes();
m = fitKind('hurdle', 1, 'LogTransform', false);
assert(~isequal(m.toBytes(), base));
m = fitKind('hurdle', 1, 'LogTransform', true);
assert(isequal(m.toBytes(), base));
m = fitKind('causal', 1, 'Propensity', false);
assert(isequal(m.Roles, {'outcome'}));
given = fitKind('causal', 1, 'Propensity', 0.5 * ones(80, 1), 'OverlapRule', 'chisq', 'ExcludeFlagged', true);
e = given.predict(rows(r.X, 1, 4), 'NewPropensity', 0.5 * ones(4, 1), 'ConfLevel', 0.5);
assert(isequal(size(e.cate_draws), [4 100]));
weighted = fitKind('survival', 1, 'CovPriorVec', [1 1 1], 'AddedWeights', 2);
assert(~isequal(weighted.toBytes(), fileBytes(fullfile(r.folder, 'survival.bart'))));
m = fitKind('survival', 1);
c = m.predict(rows(r.X, 1, 3), 'RmstHorizon', 0.5);
assert(c.rmst_horizon == 0.5);
m = fitKind('causal', 1, 'InteractionConstraints', {{'x1', 'x2', 'g', 'propensity_score'}, {'treatment'}});
f = m.fitResults();
assert(max(abs(f.cate_mean - f.cate_mean(1))) < 1e-12);
m = bartmachine.bartMachineLoad(fullfile(r.folder, 'hurdle.bart'));
d = m.predict(rows(r.X, 1, 3), 'KeepDraws', true, 'Seed', 11);
assert(isequal(size(d.predictive_draws), [3 100]));
end

function nameOfAnAddedColumn()
% a covariate with the name of a column that the model adds: another name in the trees, and a warning
r = ref();
few = {'NumTrees', 5, 'NumBurnIn', 10, 'NumSamples', 20, 'NumChains', 1, 'Seed', 2, 'NumThreads', 1};
histories = repmat({0.05}, 80, 1);
survival = @(X, varargin) bartmachine.bartMachineSurvival(X, r.num.time, r.num.event, few{:}, varargin{:});
cases = {'treatment', @(X, varargin) bartmachine.bartMachineCausal(X, r.num.treatment, r.num.y, few{:}, varargin{:}), @(m, X) getfield(predict(m, X), 'cate_draws'); ...
         'time', survival, @(m, X) getfield(predict(m, X), 'survival_mean'); ...
         'time_since', @(X, varargin) bartmachine.bartMachineRecurrent(X, histories, r.num.end_time, few{:}, varargin{:}), ...
         @(m, X) getfield(predict(m, X, histories(1:5), r.num.end_time(1:5)), 'expected_mean'); ...
         'propensity', @(X, varargin) bartmachine.bartMachineBcf(X, r.num.treatment, r.num.y, 'NumEffectTrees', 3, few{:}, varargin{:}), @(m, X) getfield(bcfEffects(m, X), 'cate_draws')};
for i = 1:size(cases, 1)
    [name, build, draws] = cases{i, :};
    named = struct(name, r.X.x1, 'x2', r.X.x2);
    plain = struct('x1', r.X.x1, 'x2', r.X.x2);
    lastwarn('');
    m = build(named);
    [said, id] = lastwarn();
    assert(~isempty(strfind(said, sprintf('"%s" is called "x_%s"', name, name))) && strcmp(id, 'bartmachine:renamed'), said);
    lastwarn('');
    usual = build(plain);
    loaded = bartmachine.fromBytes(m.toBytes());
    assert(isempty(lastwarn()));
    new = draws(m, rows(named, 1, 5));
    assert(isequal(new, draws(usual, rows(plain, 1, 5))) && isequal(new, draws(loaded, rows(named, 1, 5))));   % the name changes nothing but the name
    lastwarn('');
    waiting = build(named, 'Wait', false);
    assert(isempty(lastwarn()));
    background = bartMachineWait(waiting);
    assert(~isempty(strfind(lastwarn(), ['"x_' name '"'])) && isequal(background.toBytes(), m.toBytes()));
end
X = struct('time', r.X.x1, 'x2', r.X.x2);
groups = @(g) toBytes(survival(X, 'NumTrees', 20, 'InteractionConstraints', g));
assert(isequal(groups({{'time'}, [2 3]}), groups({1, [2 3]})) && ~isequal(groups({1, [2 3]}), groups({3, [2 1]})));   % the name is the covariate, 3 the time that the model adds
end

function progressAndStopping()
shares('reset');
fitKind('hurdle', 1, 'Progress', @shares);
seen = shares('get');
assert(~isempty(seen) && issorted(seen));
expectError(@() fitKind('survival', 1, 'Progress', @(share) false), 'stopped', 'bartmachine:interrupted');
end
