function failed = runTests(varargin)
%RUNTESTS Runs the tests of the bartmachine toolbox, in MATLAB or Octave.
%   RUNTESTS runs every test of the files test*.m in this folder and prints a line per test. failed = RUNTESTS(...) is the number that failed;
%   without an output argument a failure is an error, so that "matlab -batch" and "octave --eval" end with a status that says so.
%   RUNTESTS('testReference') runs one file. The MEX file must have been built (make.m).
here = fileparts(mfilename('fullpath'));
addpath(here);
root = fileparts(here);
if ~any(strcmp(strsplit(path(), pathsep()), root))   % addpath would move a folder that is on the path already, such as one put first to be tested
    addpath(root, '-end');   % last, so that an installed toolbox or package that is already on the path is the one tested
end
files = varargin;
if isempty(files)
    found = dir(fullfile(here, 'test*.m'));
    files = cellfun(@(name) name(1:end - 2), {found.name}, 'UniformOutput', false);
end
count = 0;
failed = 0;
for f = 1:numel(files)
    tests = feval(files{f});
    for t = 1:numel(tests)
        name = func2str(tests{t});
        count = count + 1;
        try
            feval(tests{t});
            fprintf('ok    %s/%s\n', files{f}, name);
        catch problem
            failed = failed + 1;
            fprintf('FAIL  %s/%s: %s\n', files{f}, name, problem.message);
            for s = 1:min(3, numel(problem.stack))
                fprintf('        at %s, line %d\n', problem.stack(s).name, problem.stack(s).line);
            end
        end
    end
end
if exist('OCTAVE_VERSION', 'builtin'), where = ['Octave ' OCTAVE_VERSION]; else, where = ['MATLAB ' version]; end
fprintf('%d tests, %d failed (%s, engine %s)\n', count, failed, where, bartmachine.engineVersion());
if nargout == 0
    if failed > 0, error('bartmachine:tests', '%d of %d tests failed', failed, count); end
    clear failed
end
end
