function tests = testDiagnostics()
%TESTDIAGNOSTICS Convergence diagnostics, the linearity test, the early stop of permutation tests, the nodes and the model matrix, against the
%references R wrote in bindings/reference (make_convergence_reference.R, make_nodes_reference.R): numbers with isequaln, texts line for line.
tests = {@regressionConvergence, @classificationConvergence, @convergenceRefusals, @regressionResidualsAndModelMatrix, ...
         @classificationResidualsAndModelMatrix, @regressionNodes, @classificationNodes, @nodeRefusals, @earlyStop, @linearity};
end

function regressionConvergence(), convergenceIsRs('regression'); end
function classificationConvergence(), convergenceIsRs('classification'); end
function regressionResidualsAndModelMatrix(), residualsAndModelMatrix('regression'); end
function classificationResidualsAndModelMatrix(), residualsAndModelMatrix('classification'); end
function regressionNodes(), nodesAreRs('regression'); end
function classificationNodes(), nodesAreRs('classification'); end

function out = valuesFile(path)
% A file of lines "<name> <numbers...>" (nan: NA) as a struct with Names (in the file's order) and Values (a cell of columns)
lines = regexp(strtrim(fileread(path)), '\r?\n', 'split');
out = struct('Names', {cell(1, numel(lines))}, 'Values', {cell(1, numel(lines))});
for i = 1:numel(lines)
    parts = regexp(strtrim(lines{i}), ' ', 'split');
    values = zeros(numel(parts) - 1, 1);
    for j = 2:numel(parts)
        if strcmp(parts{j}, 'nan'), values(j - 1) = NaN; else, values(j - 1) = sscanf(parts{j}, '%f'); end
    end
    out.Names{i} = parts{1};
    out.Values{i} = values;
end
end

function v = valueOf(file, name)
which = find(strcmp(file.Names, name), 1);
assert(~isempty(which), 'the reference has no %s', name);
v = file.Values{which};
end

function yes = same(actual, expected)
% the same numbers, column-major, NaN equal to NaN
yes = isequaln(double(actual(:)), expected(:));
end

function sameResults(d, file)
names = fieldnames(d.Results)';
assert(isequal(names, file.Names), 'the names of the results are not R''s');
for i = 1:numel(names)
    assert(same(d.Results.(names{i}), file.Values{i}), 'the result %s is not R''s', names{i});
end
end

function threads = someThreads()
threads = str2double(getenv('BARTMACHINE_THREADS'));
if isnan(threads), threads = 2; end
end

function convergenceIsRs(kind)
ref = reference(kind);
folder = fileparts(ref.path);
at = @(name) fullfile(folder, name);
model = bartmachine.fit(ref.X, ref.y, ref.options{:}, 'NumThreads', someThreads());
d = model.convergenceDiagnostics(ref.X, 'NumThreads', someThreads());
assert(isa(d, 'bartmachine.ConvergenceDiagnostics'));
sameResults(d, valuesFile(at('convergence_fit_values.txt')));
expected = fileread(at('convergence_fit.txt'));
assert(strcmp(d.text(), expected) && strcmp(text(d, 'MaxRowsShown', 10), expected), 'the text is not R''s');
assert(strcmp(evalc('disp(d)'), expected), 'disp does not show the text');
fromFile = bartmachine.load(ref.path);
loaded = fromFile.convergenceDiagnostics();
sameResults(loaded, valuesFile(at('convergence_loaded_values.txt')));
assert(strcmp(loaded.text(), fileread(at('convergence_loaded.txt'))));
if ~ref.classification
    rows = model.convergenceDiagnostics(ref.X, 'Rows', [5 1 60 22 37], 'RhatThreshold', 1.05, 'GewekeFrac1', 0.2, 'GewekeFrac2', 0.4, ...
                                        'GewekeZThreshold', 1, 'NumThreads', 1);
    sameResults(rows, valuesFile(at('convergence_rows_values.txt')));
    % rows from 1 in and out, as the reference (R) has them: 60 is the last row
    given = rows.Results.row(~isnan(rows.Results.row));
    assert(isequal(sort(given(:))', [1 5 22 37 60]) && isequal(sort(rows.Results.rows(:))', [1 5 22 37 60]) && min(rows.Results.chains_f) == 1);
    assert(strcmp(rows.text('MaxRowsShown', 1), fileread(at('convergence_rows.txt'))));
    uneven = bartmachine.fit(ref.X, ref.y, ref.options{:}, 'NumChains', 3, 'Thin', 2, 'DispersedStarts', true, 'NumThreads', 2);
    d = uneven.convergenceDiagnostics(ref.X, 'NumRows', 7, 'NumThreads', 1);
    sameResults(d, valuesFile(at('convergence_uneven_values.txt')));
    assert(strcmp(d.text(), fileread(at('convergence_uneven.txt'))));
end
end

function convergenceRefusals()
ref = reference('regression');
loaded = bartmachine.load(ref.path);
expectError(@() loaded.convergenceDiagnostics('Rows', 1), 'training data', 'bartmachine:invalid');
expectError(@() loaded.convergenceDiagnostics('GewekeFrac1', 0.6), '.', 'bartmachine:invalid');
expectError(@() loaded.convergenceDiagnostics('RhatThreshold', 0.99), '.', 'bartmachine:invalid');
expectError(@() loaded.convergenceDiagnostics('NoSuchOption', 1), 'there is no option');
d = loaded.convergenceDiagnostics();
expectError(@() d.text('MaxRowsShown', -1), 'max_rows_shown');
end

function residualsAndModelMatrix(kind)
ref = reference(kind);
expected = valuesFile(fullfile(referenceFolder('nodes'), [kind '.txt']));
residuals = bartmachine.olsResiduals(ref.X, ref.y);
assert(iscolumn(residuals) && same(residuals, valueOf(expected, 'ols_residuals')));
[M, features] = bartmachine.modelMatrix(ref.X);
assert(isequal(features, {'x1', 'x2', 'group_blue', 'group_green', 'group_red'}) && isequal(size(M), [numel(ref.y) 5]));
assert(same(M, valueOf(expected, 'model_matrix')));
end

function X = firstRows(X, k)
names = fieldnames(X);
for i = 1:numel(names)
    X.(names{i}) = X.(names{i})(1:k);
end
end

function nodesAreRs(kind)
ref = reference(kind);
expected = valuesFile(fullfile(referenceFolder('nodes'), [kind '.txt']));
model = bartmachine.fit(ref.X, ref.y, ref.options{:}, 'KeepLeafYAvg', true, 'NumThreads', someThreads());
assert(isequal(model.toBytes(), ref.bytes), 'KeepLeafYAvg changes the model');  % the averages of the leaves are kept in memory only
assert(isequal(model.predict(ref.X), ref.predictions.mean));
n = numel(ref.y);
new = firstRows(ref.X, 9);
for threads = [1 3]
    w = model.projectionWeights(ref.X, new, 'NumThreads', threads);
    assert(isequal(size(w), [9 n]) && same(w, valueOf(expected, 'projection_weights')), 'the projection weights are not R''s');
end
shared = model.sameLeaf(ref.X, new);
assert(islogical(shared) && isequal(size(shared), [9 model.NumSamples model.NumTrees n]));
assert(same(sum(shared, 4), valueOf(expected, 'same_leaf_counts')));
assert(same(shared(:, 1:2, :, :), valueOf(expected, 'same_leaf_samples_1_2')));
% the leaves of the rows, which reach the same leaf where sameLeaf says so
leaves = model.leaves(ref.X);
assert(isa(leaves, 'int32') && isequal(size(leaves), [n model.NumSamples model.NumTrees]) && min(leaves(:)) >= 1);
assert(isequal(shared, bsxfun(@eq, leaves(1:9, :, :), permute(leaves, [4 2 3 1]))));
assert(isequal(model.sameLeaf(ref.X), bsxfun(@eq, leaves, permute(leaves, [4 2 3 1]))));
assert(isequal(model.sameLeaf(ref.X, []), model.sameLeaf(ref.X)));
fromOne = {'tree', 'node', 'left', 'split_feature'};  % numbers that MATLAB counts from 1, the engine (and R's file) from 0
for sample = [1 40]
    t = model.nodeTable(ref.X, 'Sample', sample);
    prefix = sprintf('nodes_%d.', sample);
    names = cellfun(@(name) name(numel(prefix) + 1:end), expected.Names(strncmp(expected.Names, prefix, numel(prefix))), 'UniformOutput', false);
    assert(isequal(fieldnames(t)', names));
    for i = 1:numel(names)
        want = valueOf(expected, [prefix names{i}]);
        if any(strcmp(names{i}, fromOne)), want = want + 1; end
        assert(iscolumn(t.(names{i})) && same(t.(names{i}), want), 'the column %s of sample %d is not R''s', names{i}, sample);
    end
    assert(t.tree(1) == 1 && t.node(1) == 1 && t.depth(1) == 0 && max(t.tree) == model.NumTrees);  % the root of the first tree
    % every leaf that leaves gives is a leaf of the table in its tree
    leafOf = squeeze(leaves(:, sample, :));
    for m = 1:model.NumTrees
        inTree = t.tree == m;
        assert(all(ismember(double(leafOf(:, m)), t.node(inTree & t.is_leaf == 1))));
    end
end
assert(isequaln(model.nodeTable('Sample', 1), model.nodeTable([], 'Sample', 1)));
without = model.nodeTable('Sample', 40);
assert(all(isnan(without.num_records)) && all(isnan(without.posterior_variance)));
assert(same(without.leaf_value, valueOf(expected, 'nodes_40.leaf_value')));
assert(isequaln(model.nodeTable(), model.nodeTable('Sample', 1)));
loaded = bartmachine.load(ref.path);
t = loaded.nodeTable(ref.X, 'Sample', 40);
assert(same(t.num_records, valueOf(expected, 'nodes_40.num_records')) && same(t.leaf_value, valueOf(expected, 'nodes_40.leaf_value')));
assert(same(loaded.projectionWeights(ref.X, new), valueOf(expected, 'projection_weights')));
assert(isequal(loaded.projectionWeights(ref.X), model.projectionWeights(ref.X)));
end

function nodeRefusals()
ref = reference('regression');
fitted = bartmachine.fit(ref.X, ref.y, ref.options{:}, 'NumThreads', someThreads());
expectError(@() fitted.sameLeaf(firstRows(ref.X, 10)), '.', 'bartmachine:invalid');  % not the training data (of a model fitted here)
model = bartmachine.load(ref.path);
expectError(@() model.nodeTable('Sample', model.NumSamples + 1), '.', 'bartmachine:invalid');
expectError(@() model.nodeTable('Sample', 0), '.', 'bartmachine:invalid');
expectError(@() model.nodeTable('Sample', 1.5), 'integer');
expectError(@() model.projectionWeights(ref.X, 'NumThreads'), 'pairs');
end

function earlyStop()
ref = reference('regression');
expected = valuesFile(fullfile(referenceFolder('nodes'), 'regression.txt'));
options = [ref.options, {'KeepLeafYAvg', true}];
assert(bartmachine.internal.bartmex('stop_after', 0.2, 19) == valueOf(expected, 'permutation.stop_after'));
for threads = [1 3]
    t = bartmachine.permutationTest(ref.X, ref.y, options{:}, 'Columns', 'x2', 'NumPermutations', 19, 'StopAlpha', 0.2, 'NumThreads', threads);
    assert(isequal([t.Fit t.PValue], [valueOf(expected, 'permutation.fit') valueOf(expected, 'permutation.p_value')]));
    assert(isequal(t.PermutedFits, valueOf(expected, 'permutation.permuted_fits')));
end
everything = bartmachine.permutationTest(ref.X, ref.y, options{:}, 'Columns', 'x2', 'NumPermutations', 19, 'NumThreads', 2);
assert(numel(everything.PermutedFits) == 19);
expectError(@() bartmachine.permutationTest(ref.X, ref.y, options{:}, 'Columns', 'x2', 'NumPermutations', 19, 'StopAlpha', 1.5), '.', ...
            'bartmachine:invalid');
expectError(@() bartmachine.permutationTest(ref.X, ref.y, options{:}, 'StopAlpha', 'a'), 'one number');
end

function linearity()
folder = referenceFolder('wrappers');
d = readColumns(fullfile(folder, 'data.csv'));
num = @(name) cellfun(@(t) sscanf(t, '%f'), d.(name));
X = struct('x1', num('x1'), 'x2', num('x2'), 'g', {d.g});
y = num('end_time');
expected = valuesFile(fullfile(referenceFolder('nodes'), 'linearity.txt'));
assert(same(bartmachine.olsResiduals(X, y), valueOf(expected, 'ols_residuals')));
for threads = [1 4]
    t = bartmachine.linearityTest(X, y, 'NumPermutations', 19, 'StopAlpha', 0.2, 'NumThreads', threads, 'NumTrees', 10, 'NumBurnIn', 50, ...
                                  'NumSamples', 100, 'NumChains', 2, 'Seed', 11);
    assert(numel(t.PermutedFits) < 19);
    assert(isequal([t.Fit t.PValue], [valueOf(expected, 'permutation.fit') valueOf(expected, 'permutation.p_value')]));
    assert(isequal(t.PermutedFits, valueOf(expected, 'permutation.permuted_fits')));
end
expectError(@() bartmachine.olsResiduals(X, y(1:10)), 'rows', 'bartmachine:invalid');
end
