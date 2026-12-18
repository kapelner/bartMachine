function n = defaultThreads()
% The number of threads of a call that names none: the processors
if exist('OCTAVE_VERSION', 'builtin')
    n = nproc();
else
    n = maxNumCompThreads();
end
end
