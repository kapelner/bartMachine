function tests = testPlots()
%TESTPLOTS The results behind the plots, and every plot drawn once
tests = {@engineReduce, @resultsBehindThePlots, @selectionCutoffs, @plotsOfAModel, @plotsOfResults, @treeIllustrations, @whatCannotBePlotted};
end

function [model, classifier] = fitted()
persistent kept
if isempty(kept)
    [X, y, options] = small();
    kept = {bartmachine.bartMachine(X, y, options{:}), bartmachine.bartMachine(X, y > mean(y), options{:})};
end
model = kept{1};
classifier = kept{2};
end

function options = fewTrees()
[~, ~, options] = small();
options = options(3:end);  % without NumTrees
end

function engineReduce()
% the engine's sums and means, with which the toolbox averages what R averages, so that the bits are R's
reduce = @bartmachine.internal.reduce;
x = [1 NaN; NaN NaN; 2 NaN];  % the second column all NaN
means = reduce(x, 1, true, true);
assert(isequal(size(means), [1 2]) && means(1) == 1.5 && isnan(means(2)));
allNan = reduce(x, 1, true);
assert(isnan(allNan(1)));
assert(isequal(reduce(x, 2, false, true), [1; 0; 2]));
assert(isequal(reduce([0.1 0.2 0.3; 1 2 3], 2, false), [0.1 + 0.2 + 0.3; 6]));
assert(reduce([1e16; 1; -1e16; 1], 1, false) == 1);  % plain doubles in index order
[X, y, ~] = small();
options = fewTrees();
importance = bartmachine.investigateVarImportance(X, y, options{:}, 'NumReplicates', 3, 'NumTrees', 5);
assert(isequal(importance.Mean, reduce(importance.Proportions, 1, true)));
end

function resultsBehindThePlots()
[X, y, ~] = small();
options = fewTrees();
model = fitted();
importance = bartmachine.investigateVarImportance(X, y, options{:}, 'NumReplicates', 3, 'NumTrees', 5);
assert(isequal(importance.Features, {'x1', 'x2', 'x3'}) && isequal(size(importance.Proportions), [3 3]));
assert(max(abs(sum(importance.Proportions, 2) - 1)) < 1e-12 && importance.Mean(1) == max(importance.Mean) && all(importance.Sd >= 0));
byTrees = bartmachine.investigateVarImportance(X, y, options{:}, 'NumReplicates', 3, 'NumTrees', 5, 'Type', 'trees');
assert(~isequal(byTrees.Proportions, importance.Proportions));
pairs = bartmachine.interactionInvestigator(X, y, options{:}, 'NumReplicates', 3, 'NumTrees', 5);
assert(isequal(size(pairs.Mean), [3 3]) && isequal(size(pairs.Sd), [3 3]) && isnan(pairs.Mean(3, 1)) && pairs.Mean(1, 1) >= 0);
rmses = bartmachine.rmseByNumTrees(X, y, [2 10], options{:}, 'NumReplicates', 2);
assert(isequal(rmses.TreeCounts, [2 10]) && isequal(size(rmses.Rmses), [2 2]) && mean(rmses.Rmses(:, 2)) < mean(rmses.Rmses(:, 1)));
again = bartmachine.rmseByNumTrees(X, y, [2 10], options{:}, 'NumReplicates', 2);
assert(isequal(again.Rmses, rmses.Rmses));
inSample = bartmachine.rmseByNumTrees(X, y, [2 10], options{:}, 'NumReplicates', 2, 'InSample', true);
assert(~isequal(inSample.Rmses, rmses.Rmses));
depths = model.treeDepths();
nodes = model.treeNumNodes();
assert(isequal(size(depths), [40 10]) && isequal(size(nodes), [40 10]) && all(nodes(:) >= 2 * depths(:) + 1));
record = model.samplerRecord();
assert(isequal([record.NumIterations, record.NumChains, record.NumBurnIn, record.Thin], [40 2 20 1]) && isequal(size(record.Sigsqs), [41 2]));
% the draw that is kept with the trees of an iteration is the one they were drawn with: that of the iteration before
assert(isequal([record.Sigsqs(21:40, 1); record.Sigsqs(21:40, 2)], model.getSigsqs()));
assert(all(record.Acceptance(1, :) == 0) && all(record.Acceptance(:) >= 0 & record.Acceptance(:) <= 1));
expectError(@() bartmachine.investigateVarImportance(X, y, 'NumReplicates', 1), 'at least 2');
expectError(@() bartmachine.rmseByNumTrees(X, y, [2 10], 'NumTrees', 5), 'third argument');
end

function chosen = selection()
persistent kept
if isempty(kept)
    [X, y, options] = small();
    kept = bartmachine.varSelectionByPermute(X, y, 'NumReplicates', 2, 'NumPermutations', 20, 'NumTrees', 5, 'NumThreads', options{end}, ...
                                       'Model', {'NumBurnIn', 20, 'NumSamples', 40, 'NumChains', 2, 'Seed', 3});
end
chosen = kept;
end

function selectionCutoffs()
chosen = selection();
share = chosen.InclusionProportions;
assert(isequal(sort(chosen.Features(share > chosen.LocalCutoffs)), sort(chosen.Local)));
assert(isequal(sort(chosen.Features(share > chosen.GlobalMaxCutoff)), sort(chosen.GlobalMax)));
assert(isequal(sort(chosen.Features(share > chosen.GlobalSeCutoffs)), sort(chosen.GlobalSe)));
end

function drawn(fig, ax, panels, what)
% A figure with so many panels, each with a title or a label and something in it
assert(ishandle(fig) && numel(ax) == panels, what);
for i = 1:numel(ax)
    texts = [cellstr(get(get(ax(i), 'Title'), 'String')); cellstr(get(get(ax(i), 'YLabel'), 'String'))];
    assert(any(~cellfun(@isempty, texts)), what);
    assert(~isempty(get(ax(i), 'Children')), what);
    limits = [get(ax(i), 'XLim'), get(ax(i), 'YLim')];
    assert(all(isfinite(limits)) && limits(2) > limits(1) && limits(4) > limits(3), what);
end
close(fig);
end

function plotsOfAModel()
set(0, 'DefaultFigureVisible', 'off');
[X, y, ~] = small();
[model, classifier] = fitted();
[fig, ax] = model.plotConvergenceDiagnostics();
drawn(fig, ax, 4, 'convergence');
[fig, ax] = classifier.plotConvergenceDiagnostics();
drawn(fig, ax, 3, 'convergence of a classification');
[fig, ax] = model.plotConvergenceDiagnostics({'tree_depths'});
drawn(fig, ax, 1, 'one convergence plot');
[~, fig, ax] = model.checkAssumptionErrorNormality();
drawn(fig, ax, 1, 'the normality of the errors');
[~, fig, ax] = model.checkAssumptionHomoskedasticity(X, 'Tests', 'white');
drawn(fig, ax, 1, 'the variance of the errors');
[~, fig, ax] = model.checkAssumptionHomoskedasticity(X, 'Tests', 'white', 'HeteroPlot', 'ys');
drawn(fig, ax, 1, 'the variance of the errors against y');
[fig, ax] = model.plotYVsYhat(X, y);
assert(~isempty(regexp(strjoin(cellstr(get(get(ax, 'Title'), 'String'))', ' '), 'Fitted', 'once')));
drawn(fig, ax, 1, 'y against its fit');
[fig, ax] = model.plotYVsYhat(X, y, 'Intervals', 'credible');
drawn(fig, ax, 1, 'credible intervals');
[fig, ax] = model.plotYVsYhat(X, y, 'Intervals', 'prediction', 'ConfLevel', 0.9, 'InSample', false);
drawn(fig, ax, 1, 'prediction intervals');
[fig, ax] = model.plotSigsqsHistogram();
drawn(fig, ax, 1, 'sigma^2');
[fig, ax] = model.plotSigsqsHistogram('PlotSigma', true, 'ConfLevel', 0.5);
drawn(fig, ax, 1, 'sigma');
[pd, fig, ax] = model.pdPlot(X, 'x1', [0.1 0.3 0.5 0.7 0.9]);
drawn(fig, ax, 1, 'partial dependence');
assert(isequal(size(pd.Averages), [5 40]) && isequal(pd.Values, [0.1; 0.3; 0.5; 0.7; 0.9]));
[same, fig, ax] = model.pdPlot(X, 'x1', [0.1 0.3 0.5 0.7 0.9], 'Plot', false);
assert(isequal(same, pd) && isempty(fig) && isempty(ax));
before = numel(get(0, 'children'));
assert(isempty(evalc('model.pdPlot(X, ''x1'', [0.1 0.9]);')) && numel(get(0, 'children')) == before + 1);  % draws and prints nothing
close(gcf());
[~, fig, ax] = classifier.pdPlot(X, 1, [0.2 0.5 0.8]);
drawn(fig, ax, 1, 'partial dependence of a classification');
end

function plotsOfResults()
set(0, 'DefaultFigureVisible', 'off');
[X, y, everything] = small();
options = fewTrees();
importance = bartmachine.investigateVarImportance(X, y, options{:}, 'NumReplicates', 3, 'NumTrees', 5);
[fig, ax] = bartmachine.plot(importance);
labels = get(ax, 'XTickLabel');
assert(numel(cellstr(labels)) == 3 && any(strcmp(cellstr(labels), 'x1')));
drawn(fig, ax, 1, 'importance');
[fig, ax] = bartmachine.plot(importance, 'NumVarPlot', 2);
assert(numel(cellstr(get(ax, 'XTickLabel'))) == 2);
drawn(fig, ax, 1, 'importance of two');
[fig, ax] = bartmachine.plot(bartmachine.interactionInvestigator(X, y, options{:}, 'NumReplicates', 3, 'NumTrees', 5), 'NumVarPlot', 3);
drawn(fig, ax, 1, 'interactions');
[fig, ax] = bartmachine.plot(bartmachine.rmseByNumTrees(X, y, [2 5 10], options{:}, 'NumReplicates', 2));
drawn(fig, ax, 1, 'rmse by number of trees');
test = bartmachine.covImportanceTest(X, y, everything{:}, 'Covariates', 'x1', 'NumPermutations', 9);
[fig, ax] = bartmachine.plot(test, 'Title', 'a title of mine');
assert(~isempty(regexp(strjoin(cellstr(get(get(ax, 'Title'), 'String'))', ' '), 'a title of mine', 'once')));
drawn(fig, ax, 1, 'permutation test');
[fig, ax] = bartmachine.plot(selection());
drawn(fig, ax, 2, 'variable selection');
end

function treeIllustrations()
% the trees drawn to files, with the sizes of R's (bindings/reference/illustrations)
ref = reference('regression');
fit = {'NumTrees', 3, 'NumBurnIn', 50, 'NumSamples', 4, 'NumChains', 1, 'Seed', 5};
lines = regexp(fileread(fullfile(referenceFolder('illustrations'), 'layouts.txt')), '\n', 'split');
ofLog = lines(strncmp(lines, sprintf('size\tsmall_log\t'), 15));
lines = lines(strncmp(lines, sprintf('size\tsmall\t'), 11));
sizes = cellfun(@(line) sscanf(line, 'size\tsmall\t%d\t%d\t%d')', lines, 'UniformOutput', false);
sizes = vertcat(sizes{:});
assert(isequal(size(sizes), [4 3]));
folder = tempname();
mkdir(folder);
before = pwd();
cd(folder);
tidyUp = onCleanup(@() leave(before, folder));
plain = bartmachine.bartMachine(ref.X, ref.y, fit{:});
assert(isempty(pictures()));
illustrated = [];   % MATLAB does not see an assignment within evalc
said = evalc('illustrated = bartmachine.bartMachine(ref.X, ref.y, fit{:}, ''Verbose'', true, ''PrintTreeIllustrations'', true);');
last = sprintf('printing the illustrations of the trees of 4 posterior samples, which is slow...\n');
assert(strcmp(said(end - numel(last) + 1:end), last));
assert(isequal(illustrated.toBytes(), plain.toBytes()));
assert(isequal(pictures(), arrayfun(@(g) sprintf('BART_sample_%05d.png', g), 1:4, 'UniformOutput', false)));
for g = 1:4
    pixels = imread(sprintf('BART_sample_%05d.png', g));
    assert(isequal([size(pixels, 1) size(pixels, 2)], [sizes(g, 3) sizes(g, 2)]));
end
delete('BART_sample_*.png');
[X, y, ~] = small();
few = {'NumBurnIn', 5, 'NumSamples', 2, 'NumChains', 1, 'Seed', 1, 'PrintTreeIllustrations', true};
thirds = 1 + (y > 1) + (y > 2.5);
bartmachine.bartMachineExtended(X, y, few{:}, 'NumTrees', 2, 'Heteroskedastic', true);
assert(numel(pictures()) == 2);
delete('BART_sample_*.png');
bartmachine.bartMachineOrdinal(X, thirds, few{:}, 'NumTrees', 2, 'Levels', [1 2 3]);
assert(numel(pictures()) == 2);
delete('BART_sample_*.png');
bartmachine.bartMachineCV(X, y, few{:}, 'NumTreesCvs', 2, 'KCvs', 2, 'KFolds', 2);
assert(numel(pictures()) == 2);
delete('BART_sample_*.png');
bartmachine.bartMachineCV(X, thirds, few{:}, 'NumTreesCvs', 2, 'KCvs', 2, 'KFolds', 2, 'Levels', [1 2 3]);
assert(numel(pictures()) == 2);
delete('BART_sample_*.png');
% with a response transform, by bartMachine and by the cross-validation: once
ofLog = cellfun(@(line) sscanf(line, 'size\tsmall_log\t%d\t%d\t%d')', ofLog, 'UniformOutput', false);
ofLog = vertcat(ofLog{:});
positive = ref.y - min(ref.y) + 1;
model = bartmachine.bartMachine(ref.X, positive, fit{:}, 'ResponseTransform', 'log', 'PrintTreeIllustrations', true);
assert(isa(model, 'bartmachine.ExtendedModel') && numel(pictures()) == 4 && size(ofLog, 1) == 4);
for g = 1:4
    pixels = imread(sprintf('BART_sample_%05d.png', g));
    assert(isequal([size(pixels, 1) size(pixels, 2)], [ofLog(g, 3) ofLog(g, 2)]));
end
delete('BART_sample_*.png');
cv = [few, {'NumTreesCvs', 2, 'KCvs', 2, 'KFolds', 2, 'ResponseTransform', 'log', 'Verbose', true}]; %#ok<NASGU>
tuned = [];
said = evalc('tuned = bartmachine.bartMachineCV(ref.X, positive, cv{:});');
assert(isa(tuned, 'bartmachine.ExtendedModel') && numel(pictures()) == 2);
assert(numel(strfind(said, 'printing the illustrations of the trees of 2 posterior samples')) == 1);
delete('BART_sample_*.png');
expectError(@() bartmachine.bartMachine(X, thirds, few{:}, 'Classification', true), 'not available');
expectError(@() bartmachine.bartMachineCV(X, thirds, few{:}, 'Classification', true), 'not available');
expectError(@() bartmachine.bartMachineHurdle(X, abs(y), few{:}), 'PrintTreeIllustrations');
expectError(@() bartmachine.bartMachineArr(X, y, 2, few{:}), 'PrintTreeIllustrations');
assert(isempty(pictures()));
end

function names = pictures()
found = dir('*.png');
names = sort({found.name});
end

function leave(before, folder)
cd(before);
delete(fullfile(folder, '*'));
rmdir(folder);
end

function whatCannotBePlotted()
set(0, 'DefaultFigureVisible', 'off');
[X, y, ~] = small();
[model, classifier] = fitted();
loaded = bartmachine.fromBytes(model.toBytes());
record = loaded.samplerRecord();
assert(record.NumIterations == 0 && isempty(record.Sigsqs) && isempty(record.Acceptance));
expectError(@() loaded.plotConvergenceDiagnostics(), '.', 'bartmachine:invalid');
[fig, ax] = loaded.plotSigsqsHistogram();  % the draws are in the file
drawn(fig, ax, 1, 'sigma^2 of a loaded model');
expectError(@() classifier.checkAssumptionErrorNormality(), 'regression');
expectError(@() classifier.checkAssumptionHomoskedasticity(X), 'regression');
expectError(@() classifier.plotYVsYhat(X, y), 'regression');
expectError(@() classifier.plotSigsqsHistogram(), 'regression');
expectError(@() model.plotConvergenceDiagnostics({'trees'}), 'no plot');
expectError(@() classifier.plotConvergenceDiagnostics({'sigsqs'}), 'no sigma');
expectError(@() model.plotYVsYhat(X, y, 'Intervals', 'both'), 'Intervals must be');
expectError(@() bartmachine.plot(struct('a', 1)), 'not a result');
end
