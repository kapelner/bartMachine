function needMex()
% Says what to do if the MEX file is there but does not load (a system older than the one it was built on, a missing library, macOS's quarantine).
% Called by the functions that a session calls first. A missing MEX file is bartmex.m's case.
try
    bartmachine.internal.bartmex('version');
catch problem
    if isempty(regexp(problem.message, 'Invalid MEX-file|failed to load', 'once')), rethrow(problem); end
    root = fileparts(fileparts(fileparts(mfilename('fullpath'))));
    hint = '';
    if ismac
        hint = sprintf(' If macOS blocked the file because it was downloaded, run this in a terminal instead: xattr -dr com.apple.quarantine "%s"', root);
    end
    error('bartmachine:mex', ['The MEX file of bartmachine does not load on this system. Compile it here: cd(''%s''); make. That needs a C++17 ' ...
        'compiler ("mex -setup C++" in MATLAB).%s\nThe reason: %s'], root, hint, problem.message);
end
end
