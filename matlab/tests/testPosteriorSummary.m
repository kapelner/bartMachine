function tests = testPosteriorSummary()
%TESTPOSTERIORSUMMARY summarize_posterior_via against what R gives (bindings/reference/posterior_summary, make_posterior_summary_reference.R): every number (isequaln), and
%R's two warnings.
tests = {@plainModel, @modelsWithAdditions, @crossValidation, @refusals};
end

function d = data(folder)
columns = readColumns(fullfile(referenceFolder(folder), 'data.csv'));
d = struct();
names = fieldnames(columns);
for i = 1:numel(names)
    if any(strcmp(names{i}, {'g', 'group'})), d.(names{i}) = columns.(names{i}); else, d.(names{i}) = cellfun(@(t) sscanf(t, '%f'), columns.(names{i})); end
end
end

function want = wanted()
% A struct with the numbers by name, with underscores for dots
lines = regexp(strtrim(fileread(fullfile(referenceFolder('posterior_summary'), 'numbers.txt'))), '\r?\n', 'split');
want = struct();
for i = 1:numel(lines)
    parts = regexp(lines{i}, ' ', 'split');
    want.(strrep(parts{1}, '.', '_')) = cellfun(@(t) sscanf(t, '%f'), parts(2:end))';
end
end

function text = warningOfR(i)
lines = regexp(strtrim(fileread(fullfile(referenceFolder('posterior_summary'), 'warnings.txt'))), '\r?\n', 'split');
text = lines{i};
end

function same(want, field, values)
assert(isequaln(double(values(:)), want.(field)), '%s is not R''s', field);
end

function model = loaded(folder, name), model = bartmachine.bartMachineLoad(fullfile(referenceFolder(folder), name)); end

function plainModel()
d = data('regression');
X = struct('x1', d.x1, 'x2', d.x2, 'group', {d.group});
want = wanted();
model = loaded('regression', 'model.bart');
for via = {'mean', 'median', 'mode'}
    same(want, ['regression_' via{1}], model.predict(X, 'SummarizePosteriorVia', via{1}));
    t = model.bartPredictForTestData(X, flipud(d.y), 'SummarizePosteriorVia', via{1});
    for what = {'L1_err', 'L2_err', 'rmse'}, same(want, ['test_' via{1} '_' what{1}], t.(what{1})); end
end
end

function modelsWithAdditions()
d = data('wrappers');
X = struct('x1', d.x1, 'x2', d.x2, 'g', {d.g});
want = wanted();
files = {'upper', 'quantile', 'upper.bart'; 'heteroskedastic', 'extended', 'heteroskedastic.bart'; 'of_log', 'extended', 'of_log.bart'; 'unreliable', 'posterior_summary', 'unreliable.bart'};
for i = 1:size(files, 1)
    model = loaded(files{i, 2}, files{i, 3});
    for via = {'mean', 'median', 'mode'}
        lastwarn('');
        r = model.predict(X, 'SummarizePosteriorVia', via{1});   % the warning comes without 'Verbose'
        if i == 4 && strcmp(via{1}, 'mean')
            [said, id] = lastwarn();
            assert(strcmp(said, warningOfR(1)) && strcmp(id, 'bartmachine:unreliableMeans'));
            lastwarn('');
            bartMachineGetSdPosterior(model, X);   % gives no means
            assert(isempty(lastwarn()));
            same(want, 'unreliable_means', r.unreliable_means);
        else
            assert(isempty(lastwarn()));
        end
        same(want, [files{i, 1} '_' via{1}], r.y_hat);
        same(want, [files{i, 1} '_mean'], r.mean);
        if i == 1
            t = model.bartPredictForTestData(X, flipud(d.y), 'SummarizePosteriorVia', via{1});
            for what = {'check_loss', 'PseudoR1', 'share_below'}, same(want, ['test_upper_' via{1} '_' what{1}], t.(what{1})); end
        end
    end
    if i < 3, continue, end
    warning_ = ''; count = 0;   % the held-out RMSE of a model of log(y) is that of the means
    if i == 4, warning_ = warningOfR(1); count = want.unreliable_means; end
    lastwarn('');
    s = summaryValues(model, 'NewData', X, 'NewY', d.time);
    assert(strcmp(lastwarn(), warning_) && s.unreliable_means == count);
    lastwarn('');
    summary(model, 'NewData', X, 'NewY', d.time);
    assert(strcmp(lastwarn(), warning_));
end
end

function crossValidation()
d = data('wrappers');
X = struct('x1', d.x1, 'x2', d.x2, 'g', {d.g});
want = wanted();
folds = 1 + mod((0:numel(d.y) - 1)', 3);
o = {'KFolds', 3, 'FoldsVec', folds, 'NumTrees', 10, 'NumBurnIn', 50, 'NumSamples', 100, 'NumChains', 2, 'Seed', 7};
noise = {'Heteroskedastic', true, 'NumVarianceTrees', 5};
cases = {'cv', d.y, {}; 'cv_hetero', d.y, noise; 'cv_log', d.time, {'ResponseTransform', 'log'}; 'cv_unreliable', d.time, [noise {'ResponseTransform', 'log', 'VariancePriorSd', 10}]};
for i = 1:size(cases, 1)
    for via = {'mean', 'median', 'mode'}
        lastwarn('');
        cv = bartmachine.kFoldCv(X, cases{i, 2}, [], 'SummarizePosteriorVia', via{1}, cases{i, 3}{:}, o{:});
        if i == 4 && strcmp(via{1}, 'mean'), assert(strcmp(lastwarn(), warningOfR(2))); else, assert(isempty(lastwarn())); end
        same(want, [cases{i, 1} '_' via{1} '_y_hat'], cv.Predictions);
        for what = {'L1_err', 'L2_err', 'rmse', 'PseudoRsq'}, same(want, [cases{i, 1} '_' via{1} '_' what{1}], cv.(what{1})); end
    end
end
end

function refusals()
d = data('wrappers');
X = struct('x1', d.x1, 'x2', d.x2, 'g', {d.g});
no = 'is for regression: the predictions of this model are the posterior means of class probabilities';
model = loaded('extended', 'ordinal.bart');
expectError(@() model.predict(X, 'SummarizePosteriorVia', 'mode'), no);
expectError(@() bartmachine.kFoldCv(X, d.event, [], 'Classification', true, 'SummarizePosteriorVia', 'median', 'NumTrees', 5), no);
expectError(@() bartmachine.kFoldCv(X, d.y, [], 'SummarizePosteriorVia', 'average', 'NumTrees', 5), 'summarize_posterior_via must be');
end
