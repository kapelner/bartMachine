function run_corpus(corpus, resultsFile, first)
%RUN_CORPUS The crash corpus in Octave or MATLAB: runs the cases and writes what the package makes of them (../README.md has the format).
%   run_corpus(CORPUS_DIR, RESULTS_FILE, FIRST_CASE), with matlab/ on the path
if nargin < 3, first = 0; end
warning('off', 'all');
out = fopen(resultsFile, 'a', 'n', 'UTF-8');
lines = readLines(fullfile(corpus, 'cases.txt'));
starts = find(strncmp(lines, sprintf('case\t'), 5));
ends = [starts(2:end) - 1, numel(lines)];
analyses = cellfun(@fieldsOf, readLines(fullfile(corpus, 'analyses.txt')), 'UniformOutput', false);
analysed = cellfun(@(f) f{1}, analyses, 'UniformOutput', false);
loaded = '';
for i = 1:numel(starts)
    head = fieldsOf(lines{starts(i)});
    if str2double(head{2}) < first, continue, end
    c = readCase(lines(starts(i):ends(i)));
    if ~strcmp(loaded, c.dataset)
        data = readLines(fullfile(corpus, 'data', [c.dataset '.txt']));
        [X, ~] = readTable(data, 2);
        loaded = c.dataset;
    end
    runCase(out, c, X, analyses(strcmp(analysed, c.id)));
end
say(out, 'finished');
fclose(out);
end

function runCase(out, c, X, analyses)
say(out, 'case', c.id, c.dataset, c.model);
[ok, m] = attempt(out, 'fit', @() fitCase(c, X, 2));
if ok
    say(out, 'fit', 'ok');
    attempt(out, 'training', @() writePredictions(out, 'training', c, m, c.training));
    attempt(out, 'odd', @() writePredictions(out, 'odd', c, m, c.odd));
    if ~isfield(c.arguments, 'factor_orders')  % no language can write a model with them
        [ok, other] = attempt(out, 'saved', @() saved(out, 'saved', m));
        if ok, attempt(out, 'loaded', @() writePredictions(out, 'loaded', c, other, c.training)); end
        [ok, again] = attempt(out, 'threads', @() fitCase(c, X, 1));
        if ok, attempt(out, 'threads', @() saved(out, 'threads', again)); end
    end
    for i = 1:numel(analyses)
        what = ['fn:' analyses{i}{2}];
        attempt(out, what, @() writeResults(out, what, analysis(c, m, X, analyses{i}{2}, analyses{i}(3:end))));
    end
    if numel(columnNames(X)) > 1
        [ok, ~] = attempt(out, 'lacking', @() predictions(c, m, withoutFirst(c.training)));
        if ok, say(out, 'lacking', 'ok'); end
    end
    [ok, ~] = attempt(out, 'text', @() summary(m));
    if ok, say(out, 'text', 'ok'); end
end
say(out, 'end');
end

function say(out, varargin)
fields = cellfun(@(f) regexprep(f, '[\t\n\r]', ' '), varargin, 'UniformOutput', false);
fprintf(out, '%s\n', strjoin(fields, sprintf('\t')));
if exist('OCTAVE_VERSION', 'builtin'), fflush(out); end   % a crash must not lose what came before it; MATLAB does not buffer
end

function [ok, value] = attempt(out, what, action)
ok = false;
value = [];
try
    value = action();
    ok = true;
catch e   % the package's own errors have identifiers that start with bartmachine (one about an unknown argument is the runner's); a crash ends the process
    if strncmp(e.identifier, 'bartmachine:', 12) && ~strcmp(e.identifier, 'bartmachine:internal') && ~strncmp(e.message, 'there is no option', 18)
        say(out, what, 'refused', e.message);
    else
        say(out, what, 'error', [e.identifier ': ' e.message]);
    end
end
end

function m = fitCase(c, X, numThreads)
[given, options] = argumentsOf(c, numThreads);
f = str2func(['bartmachine.' functionName(c.function)]);
m = f(X, given{:}, options{:});
end

function [given, options] = argumentsOf(c, numThreads)
% The response and the like, and the options: a column of a name and a value for each
a = c.arguments;
if isfield(a, 'nu_cvs')
    a.nu_q_cvs = [a.nu_cvs(:), a.q_cvs(:)];
    a.k_folds = 2;
    a.folds_vec = a.folds_vec + 1;   % from 1 here
    a = rmfield(a, {'nu_cvs', 'q_cvs'});
end
switch c.function
    case {'bart_machine_causal', 'bart_machine_bcf'}, names = {'treatment', 'y'};
    case {'bart_machine_survival', 'bart_machine_competing_risks'}, names = {'time', 'event'};
    case 'bart_machine_recurrent', names = {'event_times', 'end_time'};
    otherwise, names = {'y'};
end
given = cellfun(@(name) a.(name), names, 'UniformOutput', false);
a = rmfield(a, names);
if strcmp(c.function, 'bart_machine') && ~isempty(c.levels), a.positive_class = c.levels{1}; end   % R predicts the probability of the first level
if strcmp(c.function, 'bart_machine_ordinal'), a.levels = c.levels; end
a.num_threads = numThreads;
options = [fieldnames(a)'; struct2cell(a)'];   % names are taken without regard to case and underscores
end

function name = functionName(name)
% bart_machine_competing_risks: bartMachineCompetingRisks
if strcmp(name, 'bart_machine_cv'), name = 'bartMachineCV'; return, end
parts = strsplit(name, '_');
for i = 2:numel(parts), parts{i}(1) = upper(parts{i}(1)); end
name = [parts{:}];
end

function r = predictions(c, m, X)
% A row per result: its name and its numbers, row by row
switch c.function
    case {'bart_machine', 'bart_machine_cv'}
        ci = calcCredibleIntervals(m, X);
        r = {'mean', predict(m, X); 'lower', ci(:, 1); 'upper', ci(:, 2)};
        if ~m.Classification
            pi = calcPredictionIntervals(m, X);
            r = [r; {'prediction_lower', pi(:, 1); 'prediction_upper', pi(:, 2)}];
        end
        return
    case 'bart_machine_multiclass'
        r = {'mean', reshape(predict(m, X).', [], 1)};
        return
    case 'bart_machine_extended', p = predict(m, X); wanted = {'mean', 'lower', 'upper', 'prediction_lower', 'prediction_upper'};
    case 'bart_machine_ordinal', p = predict(m, X); wanted = {'class_probs'};
    case 'bart_machine_count', p = predict(m, X, 'Exposure', 1); wanted = {'mean', 'lower', 'upper', 'pi_lower', 'pi_upper', 'prob_zero'};
    case 'bart_machine_hurdle', p = predict(m, X); wanted = {'mean', 'lower', 'upper', 'pi_lower', 'pi_upper'};
    case 'bart_machine_survival', p = predict(m, X); wanted = {'survival_mean', 'survival_lower', 'survival_upper'};
    case 'bart_machine_competing_risks', p = predict(m, X); wanted = {'survival_mean', 'incidence_mean'};
    case 'bart_machine_recurrent', p = predict(m, X, c.arguments.event_times(c.rows), c.arguments.end_time(c.rows)); wanted = {'expected_mean'};
    case 'bart_machine_causal', p = predict(m, X); wanted = {'cate_mean', 'mu_0', 'mu_1'};
    case 'bart_machine_bcf', p = bcfEffects(m, X); wanted = {'cate_mean', 'cate_lower', 'cate_upper'};
end
r = cell(0, 2);
for name = wanted
    if ~isfield(p, name{1}), continue, end
    v = p.(name{1});
    if ~any(strcmp(c.function, {'bart_machine_survival', 'bart_machine_competing_risks'})), v = v.'; end   % those are times x rows (x events) already
    r = [r; {name{1}, v(:)}]; %#ok<AGROW>
end
end

function r = analysis(c, m, X, name, values)
% A row per result of an analysis function: its name and its numbers, a matrix column by column. On one thread, as R's: refits of a classification have a chain per thread
[given, options] = argumentsOf(c, 1);
y = given{1};
one = {'NumThreads', 1};
seed = [one, {'Seed', 1}];
folds = [seed, {'KFolds', 2}];
plain = {'Plot', false};
switch name
    case 'get_var_counts_over_chain'
        r = {'splits', getVarCountsOverChain(m); 'trees', getVarCountsOverChain(m, 'Type', 'trees')};
    case 'get_var_props_over_chain'
        r = {'splits', getVarPropsOverChain(m); 'trees', getVarPropsOverChain(m, 'Type', 'trees')};
    case 'get_sigsqs'
        r = {'sigsqs', getSigsqs(m)};
    case 'bart_machine_convergence_diagnostics'
        d = bartMachineConvergenceDiagnostics(m, X, 'NumRows', 5, one{:});
        r = picked(d.Results, {'rhat', 'ess_bulk', 'ess_tail', 'geweke_z_max', 'max_rhat'});
    case 'check_assumption_homoskedasticity'
        t = checkAssumptionHomoskedasticity(m, X, 'NumPermutations', 3, 'NumTrees', 5, seed{:}, plain{:});
        r = [picked(t.Table, {'statistic', 'p_value'}); {'residuals', t.Residuals}];
    case 'check_assumption_independence'
        t = checkAssumptionIndependence(m, 'Order', numel(y):-1:1, 'NumPermutations', 9, 'BartPermutations', 3, 'NumTrees', 5, seed{:});
        r = picked(t.Table, {'statistic', 'p_value'});
    case 'check_assumption_error_normality'
        t = checkAssumptionErrorNormality(m, plain{:});
        r = picked(t.Table, {'statistic', 'p_value'});
    case 'check_calibration'
        t = checkCalibration(m, X, 'NumBins', 5, folds{:}, plain{:});
        r = [picked(t.Table, {'statistic', 'p_value'}); {'folds', t.Folds; 'pit', t.Pit; 'p_hat', t.PHat}];
        r = r(~cellfun(@isempty, r(:, 2)), :);   % of a regression, or of classes
    case 'log_predictive_density'
        t = logPredictiveDensity(m, X, folds{:});
        r = [picked(t.Table, {'log_density', 'se', 'mean'}); {'pointwise', t.Pointwise}];
    case 'check_posterior_predictive'
        t = checkPosteriorPredictive(m, X, 'Statistics', {'mean', 'variance', 'min', 'max'}, 'NumDraws', 20, seed{:}, plain{:});
        r = [picked(t.Table, {'observed', 'mean', 'lower', 'upper', 'p_value'}); {'replicated', t.Replicated}];
    case 'check_systematic_error_regions'
        t = checkSystematicErrorRegions(m, X, 'NumSignFlips', 9, folds{:}, plain{:});
        r = [picked(t.Table, {'n', 'mean_error', 'lower', 'upper', 'statistic', 'p_value', 'share_of_mse'}); {'errors', t.Errors}];
    case 'check_extrapolation'
        t = checkExtrapolation(m, X, c.odd, one{:}, plain{:});
        r = [picked(t.Table, {'dissimilarity', 'flagged'}); {'threshold', t.Threshold}];
    case 'cov_importance_test'
        t = bartmachine.covImportanceTest(X, y, options{:}, 'Covariates', values(1), 'NumPermutations', 3);
        r = {'fit', t.Fit; 'permuted_fits', t.PermutedFits; 'p_value', t.PValue};
    case 'linearity_test'
        t = bartmachine.linearityTest(X, y, options{:}, 'NumPermutations', 3);
        r = {'fit', t.Fit; 'permuted_fits', t.PermutedFits; 'p_value', t.PValue};
    case 'k_fold_cv'
        t = bartmachine.kFoldCv(X, y, [], options{:}, 'KFolds', 2);
        r = [{'predictions', t.Predictions; 'folds', double(t.Folds) - 1}; picked(t, {'rmse', 'L1_err', 'brier_score', 'log_loss'})];   % folds from 1 here
    case 'investigate_var_importance'
        t = bartmachine.investigateVarImportance(X, y, options{:}, 'NumReplicates', 2, 'NumTrees', 5);
        r = {'mean', t.Mean};
    case 'interaction_investigator'
        t = bartmachine.interactionInvestigator(X, y, options{:}, 'NumReplicates', 2, 'NumTrees', 5);
        r = {'mean', t.Mean};
    case 'var_selection_by_permute'
        t = bartmachine.varSelectionByPermute(X, y, 'NumReplicates', 2, 'NumPermutations', 3, 'NumTrees', 5, 'Model', options(:)', one{:});
        r = {'inclusion', t.InclusionProportions};
    case 'rmse_by_num_trees'
        options = options(:, ~strcmp(options(1, :), 'num_trees'));
        t = bartmachine.rmseByNumTrees(X, y, [2 5], options{:}, 'NumReplicates', 1);
        r = {'rmses', t.Rmses};
    case 'pd_plot'
        t = pdPlot(m, X, values{1}, str2double(values(2:end)), one{:}, plain{:});
        r = {'averages', t.Averages};
    case 'get_projection_weights'
        r = {'weights', getProjectionWeights(m, X, c.training, one{:})};
    case 'tidy.bartMachine'
        r = picked(tidy(m), {'inclusion_proportion', 'count'});
    case 'glance.bartMachine'
        r = picked(glance(m), {'nobs', 'num_predictors', 'num_trees', 'num_samples', 'num_chains', 'rhat', 'sigma', 'rmse', 'r_squared', 'misclassification_error'});
        r(:, 1) = strrep(r(:, 1), 'r_squared', 'r.squared');
    case 'bartMachineArr'
        r = {'mean', bartmachine.predictBartMachineArr(bartmachine.bartMachineArr(X, y, 2, options{:}), c.training, one{:})};
    otherwise
        error('runner:unknown', 'the runner does not know the analysis %s', name);
end
end

function r = picked(t, names)
% Those of the fields of a struct, or of the columns of a table, that there are
if isstruct(t), known = fieldnames(t); else, known = t.Properties.VariableNames; end
names = names(ismember(names, known));
r = [names(:), cellfun(@(name) t.(name), names(:), 'UniformOutput', false)];
end

function done = writePredictions(out, what, c, m, X)
done = writeResults(out, what, predictions(c, m, X));
end

function done = writeResults(out, what, r)
for i = 1:size(r, 1)
    values = arrayfun(@(v) sprintf('%.17g', v), double(r{i, 2}(:))', 'UniformOutput', false);
    say(out, what, r{i, 1}, values{:});
end
done = true;
end

function m = saved(out, what, m)
path = [tempname() '.bart'];
cleanup = onCleanup(@() delete(path));
bartMachineSave(m, path);
file = fopen(path, 'r');
bytes = fread(file, Inf, '*uint8');
fclose(file);
if exist('OCTAVE_VERSION', 'builtin')
    digest = hash('sha256', char(bytes'));
else
    md = java.security.MessageDigest.getInstance('SHA-256');
    digest = lower(reshape(dec2hex(typecast(md.digest(bytes), 'uint8'), 2)', 1, []));
end
say(out, what, 'sha256', digest);
m = bartmachine.bartMachineLoad(path);
end

% ---- reading

function lines = readLines(path)
file = fopen(path, 'r', 'n', 'UTF-8');
text = fread(file, Inf, '*char')';
fclose(file);
lines = strsplit(text(1:end - 1), sprintf('\n'), 'CollapseDelimiters', false);   % without the last line end
end

function f = fieldsOf(line)
f = strsplit(line, sprintf('\t'), 'CollapseDelimiters', false);
end

function [X, at] = readTable(lines, at)
% The columns from the line after the head, until a line that is none. Octave has no table: there it is a struct with a field per column
names = {};
values = {};
while true
    f = fieldsOf(lines{at});
    if strcmp(f{1}, 'number')
        v = str2double(f(3:end)');   % NaN is a missing value
    elseif strcmp(f{1}, 'factor')
        k = str2double(f{3});
        codes = str2double(f(4 + k:end)');
        levels = [{''}, f(4:3 + k)];   % '' is the package's missing value of a column of texts
        v = reshape(levels(codes + 2), [], 1);
    else
        break
    end
    names{end + 1} = f{2}; %#ok<AGROW>
    values{end + 1} = v; %#ok<AGROW>
    at = at + 1;
end
if exist('OCTAVE_VERSION', 'builtin')
    X = cell2struct(values, names, 2);
else
    X = table(values{:}, 'VariableNames', names);
end
end

function names = columnNames(X)
if isstruct(X), names = fieldnames(X)'; else, names = X.Properties.VariableNames; end
end

function X = withoutFirst(X)
if isstruct(X)
    names = fieldnames(X);
    X = rmfield(X, names{1});
else
    X = X(:, 2:end);
end
end

function c = readCase(lines)
f = fieldsOf(lines{1});
c = struct('id', f{2}, 'dataset', f{3}, 'model', f{4}, 'function', f{5}, 'levels', {{}}, 'rows', [], 'arguments', struct());
at = 2;
while ~strcmp(lines{at}, 'end')
    f = fieldsOf(lines{at});
    at = at + 1;
    switch f{1}
        case {'training', 'odd'}
            [c.(f{1}), at] = readTable(lines, at);
        case 'rows'
            c.rows = str2double(f(2:end)) + 1;
        case {'events', 'groups'}
            n = str2double(f{3});
            of = cell(n, 1);
            for i = 1:n
                v = fieldsOf(lines{at + i - 1});
                v = v(2:end);
                v = v(~cellfun(@isempty, v));
                if strcmp(f{1}, 'events'), v = reshape(str2double(v), [], 1); end
                of{i} = v;
            end
            c.arguments.(f{2}) = of;
            at = at + n;
        case 'classes'
            k = str2double(f{3});
            c.levels = f(4:3 + k);
            c.arguments.(f{2}) = reshape(c.levels(str2double(f(4 + k:end)) + 1), [], 1);
        case {'text', 'texts'}
            c.arguments.(f{2}) = f(3:end);
            if strcmp(f{1}, 'text') && numel(f) == 3, c.arguments.(f{2}) = f{3}; end
        case {'flag', 'flags'}
            c.arguments.(f{2}) = reshape(strcmp(f(3:end), '1'), [], 1);
        otherwise
            c.arguments.(f{2}) = reshape(str2double(f(3:end)), [], 1);
    end
end
end
