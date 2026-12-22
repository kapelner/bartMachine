function make(varargin)
%MAKE Compiles the MEX file of the bartmachine toolbox, in MATLAB or Octave.
%   MAKE compiles src/bartmex.cpp and the engine in engine/ into +bartmachine/+internal. A C++17 compiler is needed: see "mex -setup C++" in MATLAB;
%   Octave uses the one it was built with. In a checkout of the repository the engine is copied first with
%       python3 ../bindings/vendor.py engine
%   MAKE('noopenmp') leaves OpenMP out: everything then runs on one thread, with the same results.
%   MAKE('static') links GCC's C++ runtime statically (Linux), for a MEX file that other machines and older releases of MATLAB load: MATLAB brings
%   its own libstdc++, which can be older than the compiler's (.github/workflows/release-matlab.yml builds so).
%   MAKE('nointerrupt') does without MATLAB's undocumented utIsInterruptPending, so that Ctrl+C stops a call only when it is over.
here = fileparts(mfilename('fullpath'));
engine = fullfile(here, 'engine');
if ~exist(fullfile(engine, 'VERSION'), 'file')
    error('bartmachine:build', 'The engine is missing. In a checkout of the repository, run: python3 bindings/vendor.py matlab/engine');
end
version = strtrim(fileread(fullfile(engine, 'VERSION')));
sources = {fullfile(here, 'src', 'bartmex.cpp')};
folders = {fullfile(engine, 'cpp'), fullfile(engine, 'src')};
for f = 1:2
    files = dir(fullfile(folders{f}, '*.cpp'));
    for i = 1:numel(files)
        sources{end + 1} = fullfile(folders{f}, files(i).name); %#ok<AGROW>
    end
end
includes = {['-I' fullfile(engine, 'cpp')], ['-I' fullfile(engine, 'src')], ['-I' fullfile(engine, 'include')]};
target = fullfile(here, '+bartmachine', '+internal');
openmp = ~any(strcmp(varargin, 'noopenmp')) && ~ismac;
define = ['-DBART_VERSION_NUMBER=' version];

% as R's build (bartMachine/configure): no assertions, and without GCC's warnings about Eigen's SIMD types (-Wignored-attributes on __m128 and
% the like), which say nothing about our code
quiet = ' -DNDEBUG -DEIGEN_NO_DEBUG -Wno-ignored-attributes';

if exist('OCTAVE_VERSION', 'builtin')
    flags = ['-O3 -std=gnu++17' quiet];
    if openmp
        flags = [flags ' -fopenmp'];
        setenv('LDFLAGS', [strtrim(mkoctfile('-p', 'LDFLAGS')) ' -fopenmp']);
    end
    setenv('CXXFLAGS', [strtrim(mkoctfile('-p', 'CXXFLAGS')) ' ' flags]);
    mkoctfile('--mex', '-DBART_OCTAVE', define, includes{:}, '-o', fullfile(target, 'bartmex'), sources{:});
    if ~isempty(dir('*.o')), delete('*.o'); end   % mkoctfile may leave its objects here
else
    arguments = [{'-R2018a', define}, includes, {'-outdir', target, '-output', 'bartmex'}];
    if ispc
        % std::mutex as compiled by Visual Studio 2022 17.10 and later crashes with the older MSVCP140.dll that MATLAB up to about R2024a loads;
        % the macro is Microsoft's way back to the constructor that every version of the DLL supports
        arguments{end + 1} = '-D_DISABLE_CONSTEXPR_MUTEX_CONSTRUCTOR';
        if openmp, arguments{end + 1} = 'COMPFLAGS=$COMPFLAGS /openmp /std:c++17'; end
    else
        flags = ['-O3 -std=c++17' quiet];
        link = '';
        if openmp
            flags = [flags ' -fopenmp'];
            link = ' -fopenmp';
        end
        if any(strcmp(varargin, 'static')) && ~ismac
            link = [link ' -static-libgcc'];
            % before MATLAB's own LINKLIBS, whose -lstdc++ asks for the shared library whatever -static-libstdc++ says
            arguments{end + 1} = 'LINKLIBS=-Wl,--as-needed -Wl,-Bstatic -lstdc++ -Wl,-Bdynamic $LINKLIBS';
        end
        if ~isempty(link), arguments{end + 1} = ['LDFLAGS=$LDFLAGS' link]; end
        arguments{end + 1} = ['CXXFLAGS=$CXXFLAGS ' flags];
        arguments{end + 1} = 'CXXOPTIMFLAGS=-O3 -DNDEBUG -DEIGEN_NO_DEBUG';
    end
    if any(strcmp(varargin, 'nointerrupt'))
        mex(arguments{:}, sources{:});
    else
        try
            mex(arguments{:}, '-DBART_MATLAB_INTERRUPT', '-lut', sources{:});
        catch problem
            warning('bartmachine:build', 'Building with utIsInterruptPending failed (%s). Building without: Ctrl+C will not stop a running call.', problem.message);
            mex(arguments{:}, sources{:});
        end
    end
end
fprintf('built %s\n', fullfile(target, ['bartmex.' mexext]));
end
