function o = checkOptions(call, known)
% The options that the checks of the assumptions about the noise share, as the MEX file takes them. known: the names of the tests of the check
o = struct('num_permutations', double(call.NumPermutations), 'num_trees', double(call.NumTrees));
if ~isempty(call.Tests)
    tests = call.Tests;
    if ischar(tests) || isa(tests, 'string'), tests = cellstr(tests); end
    if ~iscellstr(tests), error('bartmachine:type', 'Tests must be names of tests'); end
    names = bartmachine.internal.assumptionTests();
    o.tests = zeros(1, numel(tests));
    for i = 1:numel(tests)
        bartmachine.internal.choice(tests{i}, known, 'Tests');
        o.tests(i) = find(strcmpi(tests{i}, names), 1) - 1;
    end
end
if ~isempty(call.Seed), o.seed = double(call.Seed); end
if ~isempty(call.Progress)
    if ~isa(call.Progress, 'function_handle'), error('bartmachine:type', 'Progress must be a function handle'); end
    o.progress = call.Progress;
end
end
