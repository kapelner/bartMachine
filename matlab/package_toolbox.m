function file = package_toolbox(outputFolder)
%PACKAGE_TOOLBOX Packages the bartmachine toolbox into bartmachine-<version>.mltbx for the GitHub release (MATLAB R2023a or later).
%   FILE = PACKAGE_TOOLBOX writes build/bartmachine-<version>.mltbx; PACKAGE_TOOLBOX(FOLDER) writes it into FOLDER. The version is that of
%   +bartmachine/version.m. The engine must have been copied first (python3 ../bindings/vendor.py engine).
%
%   The toolbox holds sources only, one file for every platform, so users run make once after installing (a C++17 compiler is needed). It is
%   published only as a GitHub release of the repository (tag matlab-vX.Y.Z, .github/workflows/release-matlab.yml), to which the prebuilt MEX
%   files go as separate zips. In it: +bartmachine (no MEX file), make.m, src/, engine/, tests/, doc/GettingStarted.m,
%   Contents.m, README.md, CHANGELOG.md, TESTED.md and LICENSE. Not in it: the vignette and its helpers (they need the repository), build/.
%
%   The identifier below was generated once (2026-12-18) and must never change: it is how MATLAB knows that a new .mltbx is a new version
%   of the same toolbox.
identifier = 'a2bf801f-7820-44cb-9a64-e4b5ff4afa08';

if exist('OCTAVE_VERSION', 'builtin') || isMATLABReleaseOlderThan('R2023a')   % the first with ToolboxOptions
    error('bartmachine:package', 'Packaging a .mltbx needs MATLAB R2023a or later (matlab.addons.toolbox.ToolboxOptions).');
end
here = fileparts(mfilename('fullpath'));
if nargin < 1, outputFolder = fullfile(here, 'build'); end
if ~exist(fullfile(here, 'engine', 'VERSION'), 'file')
    error('bartmachine:package', 'The engine is missing. In a checkout of the repository, run: python3 bindings/vendor.py matlab/engine');
end
addpath(here);
toolboxVersion = bartmachine.version();
engine = strtrim(fileread(fullfile(here, 'engine', 'VERSION')));

% the files, listed one by one so that nothing built or local gets in
files = {};
for name = {'Contents.m', 'make.m', 'LICENSE', 'README.md', 'CHANGELOG.md', 'TESTED.md', fullfile('doc', 'GettingStarted.m')}
    files{end + 1} = fullfile(here, name{1}); %#ok<AGROW>
end
files = [files, listed(fullfile(here, '+bartmachine'), '*.m'), listed(fullfile(here, 'src'), '*'), listed(fullfile(here, 'engine'), '*'), ...
         listed(fullfile(here, 'tests'), '*.m')];
binary = ~cellfun(@isempty, regexp(files, '\.(mex\w*|o|obj|so|dylib|dll|a|lib)$', 'once'));
files = files(~binary);
missing = files(~cellfun(@(f) exist(f, 'file') == 2, files));
if ~isempty(missing)
    error('bartmachine:package', 'Missing: %s', strjoin(missing, ', '));
end

opts = matlab.addons.toolbox.ToolboxOptions(here, identifier);
opts.ToolboxName = "bartmachine";
opts.ToolboxVersion = toolboxVersion;
opts.Summary = "Bayesian additive regression trees (BART) for regression and classification. Run make once after installing: a C++17 compiler is needed.";
opts.Description = sprintf(['Bayesian additive regression trees (BART; Chipman, George and McCulloch 2010) for regression and classification, ' ...
    'with credible and prediction intervals, variable selection and importance, models saved in the file format shared with R, Python and the ' ...
    'other bartMachine packages. The engine (bartMachine %s, C++17) is compiled once on your machine: after installing, run make ' ...
    '(see "mex -setup C++"). Prebuilt MEX files for each platform are attached to the GitHub release.'], engine);
opts.AuthorName = "Adam Kapelner";
opts.AuthorEmail = "kapelner@qc.cuny.edu";
opts.ToolboxFiles = string(files);
opts.ToolboxMatlabPath = string(here);
opts.ToolboxGettingStartedGuide = string(fullfile(here, 'doc', 'GettingStarted.m'));
% The oldest release the CI builds the MEX files with (release-matlab.yml) and that loads them; tested locally: R2026b.
opts.MinimumMatlabRelease = "R2023b";
platforms = fieldnames(opts.SupportedPlatforms);
for i = 1:numel(platforms)
    opts.SupportedPlatforms.(platforms{i}) = ~strcmp(platforms{i}, 'MatlabOnline');   % no compiler was tried in MATLAB Online
end
if ~exist(outputFolder, 'dir'), mkdir(outputFolder); end
file = fullfile(outputFolder, sprintf('bartmachine-%s.mltbx', toolboxVersion));
opts.OutputFile = string(file);
matlab.addons.toolbox.packageToolbox(opts);
fprintf('packaged %s: toolbox %s, engine %s, %d files\n', file, toolboxVersion, engine, numel(files));
end

function files = listed(folder, pattern)
% every file under folder whose name matches pattern, with its full path
entries = dir(fullfile(folder, '**', pattern));
entries = entries(~[entries.isdir]);
files = arrayfun(@(e) fullfile(e.folder, e.name), entries, 'UniformOutput', false)';
end
