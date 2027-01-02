function tests = testModelChecks()
%TESTMODELCHECKS R's checks of fitted models against bindings/reference/diagnostics (what R gives: make_diagnostics_reference.R): every number (isequaln),
%text and refusal. The arguments are those of cpp_tests/test_model_checks.py.
tests = {@calibrationAndDensity, @givenFoldsAndThreads, @posteriorPredictive, @ownStatistics, @survivalPredictions, @causalAssumptions, @errorRegions, @extrapolation, ...
         @everythingWasCompared, @modelsFromFiles, @refusals, @stopped, @theObject, @figures};
end

% ---- the reference

function out = want()
% A map from <part>/<name> to the numbers
persistent all
if isempty(all)
    all = containers.Map();
    parts = {'calibration', 'causal', 'density', 'extrapolation', 'predictive', 'regions', 'survival'};
    for p = 1:numel(parts)
        for prefix = {'', 'more_'}
            lines = readLines(fullfile(referenceFolder('diagnostics'), [prefix{1} parts{p} '.txt']));
            for i = 1:numel(lines), all([parts{p} '/' lines(i).Label]) = lines(i).Values; end
        end
    end
end
out = all;
end

function out = wantText()
% A map from the names of the texts to them; those that print() writes are print/<name>
persistent all
if isempty(all)
    all = containers.Map();
    files = {'texts', 'more_texts', 'printed'};
    for f = 1:3
        source = strrep(fileread(fullfile(referenceFolder('diagnostics'), [files{f} '.txt'])), sprintf('\r'), '');
        parts = regexp([sprintf('\n') source], '\n== ', 'split');
        for i = 2:numel(parts)
            line = find(parts{i} == sprintf('\n'), 1);
            name = parts{i}(1:line - 1);
            if f == 3, name = ['print/' name]; end
            body = parts{i}(line + 1:end);
            if i < numel(parts), body = [body sprintf('\n')]; end %#ok<AGROW>
            all(name) = body;
        end
    end
end
out = all;
end

function out = used(name)
persistent names
if isempty(names), names = {}; end
if nargin > 0, names{end + 1} = name; end
out = names;
end

function same(name, found)
used(name);
all = want();
expected = all(name);
assert(isequaln(double(found(:)), expected(:)), '%s differs', name);
end

function sameColumns(name, table, columns)
% columns: names, or {name in the reference, name in the table}
for i = 1:numel(columns)
    c = columns{i};
    if ~iscell(c), c = {c, c}; end
    same([name '.' c{1}], table.(c{2}));
end
end

function sameLines(name, lines)
used(name);
all = wantText();
assert(strcmp([strjoin(reshape(lines, 1, []), sprintf('\n')) sprintf('\n')], all(name)), '%s differs', name);
end

function samePrint(name, check, varargin)
all = wantText();
name = ['print/' name];
if ~isKey(all, name), return, end
used(name);
assert(strcmp(check.text(varargin{:}), all(name)), '%s differs:\n%s', name, check.text(varargin{:}));
end

function everythingWasCompared()
% runs after the tests above
left = setdiff([keys(want()), keys(wantText())], used());
assert(isempty(left), 'not compared: %s', strjoin(left, ', '));
end

% ---- the models

function d = data()
persistent cached
if isempty(cached)
    columns = readColumns(fullfile(referenceFolder('wrappers'), 'data.csv'));
    num = @(name) cellfun(@(t) sscanf(t, '%f'), columns.(name));
    cached = struct('X', struct('x1', num('x1'), 'x2', num('x2'), 'g', {columns.g}), 'y', num('y'), 'time', num('time'), 'event', num('event'), 'treatment', num('treatment'), ...
                    'y_hurdle', num('y_hurdle'), 'end_time', num('end_time'));
    levels = {'low'; 'mid'; 'high'};
    cached.level = levels(1 + (cached.y > 0.8) + (cached.y > 1.6));
    cached.counts = round(3 * cached.y_hurdle);
    cached.upper = cached.time;
    cached.upper(cached.event == 0) = Inf;
    cached.incomplete = cached.X;
    cached.incomplete.x1(3:10:73) = NaN;
    cached.incomplete.g(5:20:65) = {''};
end
d = cached;
end

function o = settings()
threads = str2double(getenv('BARTMACHINE_THREADS'));  % what scripts/dev/compute_slot.sh allows on a shared machine
if isnan(threads), threads = 2; end
o = {'NumTrees', 10, 'NumBurnIn', 50, 'NumSamples', 100, 'NumChains', 1, 'Seed', 11, 'NumThreads', threads};
end

function m = model(name)
persistent all
if isempty(all), all = struct(); end
if isfield(all, name), m = all.(name); return, end
d = data();
o = settings();
levels = {'low', 'mid', 'high'};
linear = {'LinearCovariates', 'x2'};
spread = {'Heteroskedastic', true, 'NumVarianceTrees', 5};
extended = @(y, varargin) bartmachine.bartMachineExtended(d.X, y, varargin{:}, o{:});
switch name
    case 'regression', m = bartmachine.bartMachine(d.X, d.y, o{:});
    case 'heteroskedastic', m = extended(d.y, spread{:});
    case 'nonparametric', m = extended(d.y, 'NonparametricErrors', true);
    case 'log', m = bartmachine.bartMachine(d.X, d.time, 'ResponseTransform', 'log', o{:});
    case 'mixed', m = extended(d.y, linear{:}, 'RandomIntercepts', 'g');
    case 'censored', m = extended(d.time, 'Censored', d.event == 0);
    case 'poisson', m = bartmachine.bartMachineCount(d.X, d.counts, o{:});
    case 'negative_binomial', m = bartmachine.bartMachineCount(d.X, d.counts, 'Family', 'negative_binomial', 'Exposure', 1 + d.X.x1, o{:});
    case 'hurdle', m = bartmachine.bartMachineHurdle(d.X, d.y_hurdle, o{:});
    case 'class', m = bartmachine.bartMachine(d.X, d.event, 'Classification', true, o{:});
    case 'ordinal', m = bartmachine.bartMachineOrdinal(d.X, d.level, 'Levels', levels, o{:});
    case {'multiclass', 'sequential', 'probit', 'logit'}
        % the classes in the order of R's factor, low, mid, high: the toolbox sorts them
        method = {'MulticlassMethod', name};
        if strcmp(name, 'multiclass'), method = {'MulticlassMethod', 'probit_independent'}; end
        if strcmp(name, 'probit'), method = [method, {'NumMc', 50}]; end
        [~, codes] = ismember(d.level, levels);
        [columns, codes, ~, ~, engine, how] = bartmachine.internal.multiclassProblem(d.X, codes, [method, o], struct());
        m = bartmachine.MulticlassModel(bartmachine.internal.bartmex('mfit', columns, codes, levels, engine, how), levels);
    case 'class_parts', m = extended(d.event, 'Classification', true, linear{:}, 'RandomIntercepts', 'g');
    case 'ordinal_parts', m = bartmachine.bartMachineOrdinal(d.X, d.level, 'Levels', levels, linear{:}, o{:});
    case 'log_parts', m = extended(d.time, 'ResponseTransform', 'log', spread{:}, linear{:});
    case 'incomplete', m = bartmachine.bartMachine(d.incomplete, d.y, 'UseMissingData', true, 'MissingIndicators', true, o{:});
    case 'quantile', m = extended(d.y, 'Quantile', 0.3);
    case 'settings', m = bartmachine.bartMachine(d.X, d.y, 'SSqY', 'var', 'NumTrees', 5, o{3:6}, 'NumChains', 2, o{9:end});
    case 'survival', m = bartmachine.bartMachineSurvival(d.X, d.time, d.event, o{:});
    case 'causal', m = bartmachine.bartMachineCausal(d.X, d.treatment, d.y, o{:});
end
all.(name) = m;
end

function X = trainingOf(name)
d = data();
X = d.X;
if strcmp(name, 'incomplete'), X = d.incomplete; end
end

function given = newOf(name)
% New data: the training rows with the responses in reverse order
d = data();
switch name
    case {'log', 'log_parts', 'censored'}, y = d.time;
    case {'poisson', 'negative_binomial'}, y = d.counts;
    case 'hurdle', y = d.y_hurdle;
    case {'class', 'class_parts'}, y = d.event;
    case {'ordinal', 'multiclass'}, y = d.level;
    otherwise, y = d.y;
end
given = {'NewData', trainingOf(name), 'NewY', flipud(y)};
if any(strcmp(name, {'poisson', 'negative_binomial'})), given = [given, {'NewExposure', 1 + d.X.x2}]; end
if strcmp(name, 'censored'), given = [given, {'NewYUpper', flipud(d.upper)}]; end
end

function o = quiet()
o = {'Plot', false, 'Seed', 3};
end

function f = folds()
f = repmat([7 2 9 2], 1, 20);
end

% ---- calibration and density

function sameCalibration(name, check)
at = ['calibration/' name];
sameColumns(at, check.Table, {'statistic', 'df', 'p_value'});
assert(all(check.Table.n == 80));
if isKey(want(), [at '.folds'])
    same([at '.folds'], check.Folds);
else
    assert(isempty(check.Folds));
end
if ~isempty(check.Pit)
    assert(isequal(check.Table.test, {'location'; 'spread'; 'skewness'; 'omnibus'; 'coverage'}));
    same([at '.pit'], check.Pit);
    same([at '.density'], check.Histogram.density);
    some = [10 25 50 75 90 95 99];
    for bound = {'lower', 'upper'}
        same([at '.density_' bound{1}], unique(check.Histogram.(bound{1})));
        ends = check.Coverage.(bound{1});
        same([at '.coverage_' bound{1}], ends(some));
    end
    same([at '.coverage'], check.Coverage.coverage(some));
    for column = {'from', 'to', 'n', 'coverage', 'lower', 'upper'}
        same([at '.group_' column{1}], check.CoverageByPrediction.(column{1}));
    end
else
    [~, levels] = ismember(check.Bins.level, check.Levels);
    same([at '.bin_level'], levels - 1);
    sameColumns(at, check.Bins, {'predicted', 'observed', 'lower', 'upper', {'bin_n', 'n'}});
    same([at '.calibration_error'], check.CalibrationError);
    same([at '.p_hat'], check.PHat);
    assert(isequal(size(check.PHat), [80, numel(check.Levels)]));
end
samePrint(['calibration.' name], check);
end

function sameDensity(name, check)
sameColumns(['density/' name], check.Table, {'log_density', 'se', 'mean'});
same(['density/' name '.pointwise'], check.Pointwise);
samePrint(['density.' name], check);
end

function calibrationAndDensity()
names = keys(want());
o = quiet();
for i = 1:numel(names)
    found = regexp(names{i}, '^density/(.*)\.pointwise$', 'tokens', 'once');
    if isempty(found), continue, end
    name = found{1};
    if strcmp(name, 'soft')   % no language has soft splits
        for k = find(~cellfun(@isempty, strfind(names, '/soft.'))), used(names{k}); end %#ok<STRCL1>
        continue
    end
    if strcmp(name, 'settings')
        sameDensity(name, logPredictiveDensity(model(name), trainingOf(name), 'KFolds', Inf, 'Seed', 3));
        continue
    end
    base = regexprep(name, '_new$', '');
    if strcmp(base, name), given = {trainingOf(base), 'KFolds', 3}; else, given = newOf(base); end   % new data need no training data
    sameCalibration(name, checkCalibration(model(base), given{:}, 'NumBins', 5, o{:}));
    sameDensity(name, logPredictiveDensity(model(base), given{:}, 'Seed', 3));
end
end

function givenFoldsAndThreads()
d = data();
o = [{'NumBins', 5, 'FoldsVec', folds()}, quiet()];
check = checkCalibration(model('regression'), d.X, o{:});
sameCalibration('given_folds', check);
one = checkCalibration(model('regression'), d.X, o{:}, 'NumThreads', 1);
assert(isequaln(one.Raw, check.Raw));
o = [{'NumBins', 5, 'NumGroups', 3, 'CoverageLevel', 0.8, 'KFolds', 3}, quiet()];
sameCalibration('given_groups', checkCalibration(model('regression'), d.X, o{:}));
end

% ---- posterior predictive

function samePredictive(name, check)
sameColumns(['predictive/' name], check.Table, {'observed', 'mean', 'lower', 'upper', 'p_value'});
same(['predictive/' name '.replicated'], check.Replicated);
end

function posteriorPredictive()
d = data();
all = {'mean', 'variance', 'skewness', 'min', 'max', 'share_zeros'};
o = quiet();
for name = {'regression', 'heteroskedastic', 'nonparametric', 'log', 'mixed', 'poisson', 'negative_binomial', 'hurdle'}
    for how = {'in_sample', 'out_of_fold'}
        check = checkPosteriorPredictive(model(name{1}), d.X, 'Statistics', all, 'Predictions', how{1}, 'KFolds', 3, 'NumDraws', 40, o{:});
        suffix = '';
        if strcmp(how{1}, 'out_of_fold'), suffix = '_folds'; end
        samePredictive([name{1} suffix], check);
        assert(isequal(check.Table.statistic, all') && isequal(check.Table.num_draws, 40 * ones(6, 1)) && isequal(size(check.Replicated), [40 6]));
    end
end
for name = {'log_parts', 'poisson'}
    check = checkPosteriorPredictive(model(name{1}), d.X, o{:});
    as = name{1};
    if strcmp(as, 'poisson'), as = 'poisson_default'; end
    samePredictive(as, check);
    sameLines(['predictive.' as], check.Table.statistic);
    samePrint(['predictive.' as], check);
end
end

function ownStatistics()
d = data();
m = model('poisson');
above = @(y) sum(y > 2) / numel(y);
o = [quiet(), {'NumDraws', 40, 'ConfLevel', 0.8}];
check = checkPosteriorPredictive(m, d.X, 'Statistics', {{'above', above}, 'max', @(y) sum(y .^ 2), {'max', 'min'}, 'max'}, o{:});
samePredictive('functions', check);
sameLines('predictive.functions', check.Table.statistic);
samePrint('predictive.functions', check);
named = checkPosteriorPredictive(m, d.X, 'Statistics', struct('above', above, 'top', 'max'), o{:});
assert(isequal(named.Table.statistic, {'above'; 'top'}) && isequal(named.Replicated, check.Replicated(:, 1:2)));
one = checkPosteriorPredictive(m, d.X, 'Statistics', @max, o{:});
assert(isequal(one.Replicated, check.Replicated(:, 2)));
bad = @(f) checkPosteriorPredictive(m, d.X, 'Statistics', struct('above', f), o{:});
expectError(@() bad(@(y) y), 'The statistic "above" must return one number for a vector of responses\.$', 'bartmachine:invalid');
expectError(@() bad(@(y) NaN), 'not defined for the data or for a simulated set: above\.', 'bartmachine:invalid');
expectError(@() bad(@failing), 'my own', 'mine:own');
expectError(@() checkPosteriorPredictive(m, d.X, 'Predictions', 'both', o{:}), 'Predictions must be one of');
expectError(@() checkPosteriorPredictive(m, d.X, 'Statistics', 7, o{:}), 'names of statistics or function handles', 'bartmachine:type');
end

function value = failing(~)
% a statistic with an error of its own (an anonymous function of error() has no output, which MATLAB says first)
value = NaN;
error('mine:own', 'my own');
end

% ---- survival

function survivalPredictions()
d = data();
o = settings();
discrete = model('survival');
grid = bartmachine.bartMachineSurvival(d.X, d.time, d.event, 'NumTimePoints', 8, o{:});
all = want();
logTime = all('survival/aft.response');   % log() of another platform can differ from that of the reference by a last bit
used('survival/aft.response');
aft = bartmachine.bartMachineExtended(d.X, logTime, 'Censored', d.event == 0, o{:});
ofTime = model('censored');
new = {'NewData', d.X, 'NewTime', flipud(d.time), 'NewEvent', flipud(d.event) == 1};
cases = {'discrete', discrete, {d.X, 'KFolds', 3}; 'grid', grid, {d.X, 'KFolds', 3, 'Times', [0.5 1 2]}; 'aft', aft, {d.X, 'KFolds', 3}; ...
         'new', discrete, [new, {'NumGroups', 2}]; 'aft_new', aft, new; 'time', ofTime, {d.X, 'KFolds', 3, 'LogScale', false}; ...
         'time_new', ofTime, [new, {'LogScale', false, 'Times', [0.5 1], 'NumGroups', 1}]; ...
         'settings', discrete, {d.X, 'ConfLevel', 0.8, 'NumGroups', 5, 'FoldsVec', folds()}};
for i = 1:size(cases, 1)
    [name, m, given] = cases{i, :};
    check = checkSurvivalPredictions(m, given{:}, 'Plot', false, 'Seed', 3);
    at = ['survival/' name];
    sameColumns(at, check.Summary, {'estimate', 'lower', 'upper'});
    sameColumns(at, check.RiskGroups, {'n', 'observed', 'expected', 'statistic', 'p_value'});
    sameColumns(at, check.Brier, {'time', 'brier', 'brier_km', 'scaled_brier'});
    sameColumns(at, check.Curves, {'predicted', {'km', 'observed'}, {'km_lower', 'lower'}, {'km_upper', 'upper'}, 'at_risk'});
    if strcmp(name, 'grid'), same([at '.survival'], check.Survival); end
    samePrint(['survival.' name], check);
    samePrint(['survival.' name '.digits5'], check, 'Digits', 5);
end
refused = @(varargin) checkSurvivalPredictions(discrete, d.X, varargin{:}, 'Plot', false);
expectError(@() refused('NewTime', ones(80, 1)), 'Give new_data, new_time and new_event together\.', 'bartmachine:invalid');
expectError(@() refused(new{1:4}, 'NewEvent', zeros(80, 1)), 'There are no events, so there is nothing to compare');
expectError(@() refused(new{1:4}, 'NewEvent', 2 * ones(80, 1)), 'new_event must be 1 \(or TRUE\) for an event');
expectError(@() checkSurvivalPredictions(model('regression'), d.X), 'needs a model of bart_machine_survival\(\)');
expectError(@() checkCalibration(discrete, d.X), 'check_calibration\(\) does not support survival models: see check_survival_predictions\(\)\.');
end

% ---- causal effects

function causalAssumptions()
d = data();
o = settings();
scores = 0.3 + 0.4 * d.X.x1;
effect = model('causal');
causal = @(y, varargin) bartmachine.bartMachineCausal(d.X, d.treatment, y, varargin{:}, o{:});
bcf = bartmachine.bartMachineBcf(d.X, d.treatment, d.y, 'NumEffectTrees', 5, o{:});
without = causal(d.y, 'Propensity', false, 'ConfLevel', 0.9);
cases = {'folds', effect, {'KFolds', 3}; 'model', effect, {'Propensity', 'model', 'Estimand', 'ATT'}; 'given', effect, {'Propensity', scores, 'Estimand', 'ATC'}; ...
         'binary', causal(d.event, 'Binary', true), {'KFolds', 3}; 'bcf', bcf, {'KFolds', 3}; 'scores', causal(d.y, 'Propensity', scores), {'KFolds', 3}; ...
         'none', without, {'KFolds', 3}};
names = keys(want());
for i = 1:size(cases, 1)
    [name, m, given] = cases{i, :};
    check = checkCausalAssumptions(m, d.X, given{:}, 'Plot', false, 'Seed', 3);
    prefix = ['causal/' name '.'];
    for key = names(strncmp(names, prefix, numel(prefix)))
        parts = strsplit(key{1}(numel(prefix) + 1:end), '.');
        property = bartmachine.internal.pascalNames(parts(1));
        found = check.(property{1});
        if numel(parts) == 2, found = found.(parts{2}); end
        same(key{1}, found);
    end
    samePrint(['causal.' name], check);
    samePrint(['causal.' name '.digits5'], check, 'Digits', 5);
end
refused = @(m, varargin) checkCausalAssumptions(m, d.X, varargin{:}, 'Plot', false);
expectError(@() refused(without, 'Propensity', 'model'), 'propensity = FALSE');
expectError(@() refused(effect, 'Propensity', zeros(80, 1)), 'above 0 and below 1');
expectError(@() refused(effect, 'Propensity', 0.5), 'a score, not missing, for each of the 80 training rows');
expectError(@() refused(model('poisson')), 'this object has the class "bartMachineCount"');
expectError(@() checkCalibration(bcf, d.X), 'this object has the class "bartMachineBCF"');
expectError(@() refused(effect, 'Estimand', 'ATX'), 'Estimand must be one of');
expectError(@() refused(effect, 'Propensity', 'mode'), 'Propensity must be ''model''');
end

% ---- error regions and extrapolation

function errorRegions()
d = data();
elsewhere = struct('time', d.time, 'end_time', d.end_time);
cases = {'regression', 'regression', {}; 'class', 'class', {}; 'poisson', 'poisson', {}; 'hurdle', 'hurdle', {}; 'mixed', 'mixed', {}; 'incomplete', 'incomplete', {}; ...
         'deep', 'regression', {'NewData', d.X, 'NewY', flipud(d.y), 'MaxDepth', 3, 'MinSize', 5}; 'elsewhere', 'regression', {'SearchIn', elsewhere}};
for name = {'negative_binomial', 'hurdle', 'class', 'censored'}
    given = newOf(name{1});
    if strcmp(name{1}, 'censored'), given = given(1:4); end
    cases(end + 1, :) = {[name{1} '_new'], name{1}, given}; %#ok<AGROW>
end
for i = 1:size(cases, 1)
    [name, base, given] = cases{i, :};
    if isempty(given) || strcmp(name, 'elsewhere'), given = [{trainingOf(base)}, given]; end %#ok<AGROW>
    check = checkSystematicErrorRegions(model(base), given{:}, 'NumSignFlips', 39, 'KFolds', 3, 'Plot', false, 'Seed', 3);
    at = ['regions/' name];
    sameColumns(at, check.Table, {'n', 'mean_error', 'lower', 'upper', 'statistic', 'p_value', 'share_of_mse'});
    same([at '.errors'], check.Errors);
    same([at '.region_of_record'], check.RegionOfRecord);
    sameLines(['regions.' name], check.Table.region);
    samePrint(['regions.' name], check);
end
end

function extrapolation()
d = data();
far = struct('x1', [-1; 0.2; 0.5; 3; 0.7], 'x2', [0.5; 0.5; 9; -9; 0.1], 'g', {d.X.g(1:5)});
first = struct('x1', d.incomplete.x1(1:5), 'x2', d.X.x2(1:5), 'g', {d.incomplete.g(1:5)});
for name = {'regression', 'multiclass', 'mixed', 'heteroskedastic', 'class_parts', 'ordinal', 'quantile', 'incomplete'}
    new = far;
    if strcmp(name{1}, 'incomplete'), new = first; end
    check = checkExtrapolation(model(name{1}), trainingOf(name{1}), new, 'Plot', false);
    at = ['extrapolation/' name{1}];
    sameColumns(at, check.Table, {'dissimilarity', 'flagged', 'nearest'});
    same([at '.training'], check.Training);
    same([at '.threshold'], check.Threshold);
    same([at '.weights'], check.Weights);
    assert(numel(check.Features) == numel(check.Weights));
    sameLines(['extrapolation.' name{1}], check.Table.outside);
    samePrint(['extrapolation.' name{1}], check);
end
end

% ---- models from files, refusals, stopping, the object, the figures

function modelsFromFiles()
d = data();
all = want();
for name = {'regression', 'mixed', 'log', 'class', 'ordinal', 'multiclass', 'poisson', 'hurdle'}
    m = model(name{1});
    again = bartmachine.fromBytes(m.toBytes());
    expectError(@() checkCalibration(again, d.X), 'check_calibration\(\) needs the training data', 'bartmachine:invalid');
    given = newOf(name{1});
    key = ['calibration/' name{1} '_new.statistic'];
    if ~isKey(all, key), continue, end
    check = checkCalibration(again, given{:}, 'NumBins', 5, 'Plot', false, 'Seed', 3);  % the PIT of counts is random within their steps
    same(key, check.Table.statistic);
end
[survival, causal, poisson, regression] = deal(model('survival'), model('causal'), model('poisson'), model('regression'));
again = @(m) bartmachine.fromBytes(m.toBytes());
expectError(@() checkSurvivalPredictions(again(survival), d.X), 'needs the training data');
expectError(@() checkCausalAssumptions(again(causal), d.X), 'needs the training data');
expectError(@() checkPosteriorPredictive(again(poisson), d.X), 'needs the training data');
expectError(@() checkExtrapolation(again(regression), d.X, d.X), 'needs the training data');
end

function refusals()
d = data();
y = flipud(d.y);
new = {'NewData', d.X, 'NewY', y};
cases = {{'NewY', y}, 'Give new_data and new_y together\.'; {'NewData', d.X, 'NewY', y(1:5)}, 'new_y must have a value, not missing, for each row of new_data\.'; ...
         [new, {'NewExposure', 1}], 'new_exposure is for count models\.'; [new, {'NewYUpper', y}], 'new_y_upper is for models built with censored or y_upper'; ...
         {'NewData', d.incomplete, 'NewY', y}, 'new_data has rows with missing values'; ...
         {'KFolds', 81}, 'k_folds must be at least 2 and at most the number of rows'; {'KFolds', NaN}, 'k_folds must be at least 2'; ...
         {'FoldsVec', 4 * ones(1, 80)}, 'folds_vec must have at least two folds\.'; {'FoldsVec', [1 2]}, 'folds_vec must have the fold of each of the 80 training rows'; ...
         {'ConfLevel', 1}, 'conf_level'; {'NumBins', 1}, 'num_bins'};
for i = 1:size(cases, 1)
    expectError(@() checkCalibration(model('regression'), d.X, cases{i, 1}{:}, 'Plot', false), cases{i, 2}, 'bartmachine:invalid');
end
expectError(@() checkCalibration(model('regression')), 'give the table the model was fitted to');
newY = @(name, y) checkCalibration(model(name), 'NewData', d.X, 'NewY', y, 'Plot', false);
expectError(@() newY('log', zeros(80, 1)), 'new_y must be positive: the model is one of log\(y\)\.');
expectError(@() newY('poisson', 0.5 * ones(80, 1)), 'new_y must have whole numbers: the model is of counts\.');
expectError(@() newY('multiclass', repmat({'top'}, 80, 1)), 'new_y has levels the model was not trained on: top\.');
expectError(@() newY('class', 7 * ones(80, 1)), 'new_y has levels the model was not trained on: 7\.');
expectError(@() newY('ordinal', [{''}; d.level(2:end)]), 'new_y must have a value, not missing');
expectError(@() newY('quantile', y), 'check_calibration\(\) does not support quantile models');
expectError(@() checkPosteriorPredictive(model('class'), d.X), 'for the probabilities of a classification model see check_calibration\(\)\.');
expectError(@() checkPosteriorPredictive(model('censored'), d.X), 'does not support censored responses');
expectError(@() checkPosteriorPredictive(model('regression'), d.X, 'Statistics', 'median'), 'statistics must have names of statistics \(mean, variance');
expectError(@() checkSystematicErrorRegions(model('ordinal'), d.X), 'binary classification models, not for ordinal ones');
expectError(@() checkSystematicErrorRegions(model('censored'), d.X), 'does not support censored responses');
expectError(@() checkSystematicErrorRegions(model('regression'), d.X, 'SearchIn', struct('a', ones(5, 1))), 'search_in must have a row for each of the 80 records; it has 5\.');
expectError(@() checkExtrapolation(model('poisson'), d.X, d.X), 'for models of bartMachine\(\)');
end

function stopped()
d = data();
for name = {'regression', 'mixed', 'ordinal', 'multiclass', 'poisson', 'hurdle'}
    expectError(@() checkCalibration(model(name{1}), d.X, 'Progress', @(share) false), 'stopped', 'bartmachine:interrupted');
end
expectError(@() checkCausalAssumptions(model('causal'), d.X, 'Progress', @(share) false), 'stopped', 'bartmachine:interrupted');
end

function theObject()
d = data();
check = logPredictiveDensity(model('regression'), d.X, 'KFolds', 3, 'Seed', 3);
assert(strcmp(check.Check, 'log_predictive_density') && isempty(check.ConfLevel));
assert(strcmp(evalc('disp(check)'), check.text()));
expectError(@() plot(check), 'has no plot');
calibration = checkCalibration(model('regression'), d.X, 'Plot', false);
expectError(@() plot(calibration, 'balance'), 'has one plot');
end

function figures()
d = data();
o = {'KFolds', 3, 'Seed', 3};
before = get(0, 'DefaultFigureVisible');
set(0, 'DefaultFigureVisible', 'off');
restore = onCleanup(@() set(0, 'DefaultFigureVisible', before)); %#ok<NASGU>
drawn = cell(1, 7);
[~, drawn{1}, ax] = checkCalibration(model('ordinal'), d.X, o{:});
assert(numel(ax) == 3);
[~, drawn{2}, ax] = checkCalibration(model('regression'), d.X, o{:});
assert(numel(ax) == 3);
[~, drawn{3}] = checkPosteriorPredictive(model('poisson'), d.X, 'Seed', 3);
[~, drawn{4}] = checkSurvivalPredictions(model('survival'), d.X, o{:});
[causal, drawn{5}] = checkCausalAssumptions(model('causal'), d.X, 'Propensity', 'model', 'Seed', 3);
[~, drawn{6}] = checkSystematicErrorRegions(model('mixed'), d.X, o{:});
[~, drawn{7}] = checkExtrapolation(model('mixed'), d.X, d.X);
assert(isequal(cellfun(@numel, drawn), [1 1 1 2 3 1 1]));
[fig, ax] = plot(causal, 'balance');
assert(numel(fig) == 1);
% the labels of the discrete axis, from below
labels = get(ax, 'YTickLabel');
assert(numel(labels) > 1 && max(abs(get(ax, 'YLim') - [0.4, numel(labels) + 0.6])) < 1e-12);
folder = getenv('BARTMACHINE_FIGURES');   % where to save them, to be looked at
all = [drawn{:}, fig];
if ~isempty(folder)
    for i = 1:numel(all), print(all(i), fullfile(folder, sprintf('check%02d.png', i)), '-dpng', '-r80'); end
end
for f = all, close(f); end
end
