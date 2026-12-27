function file = package_toolbox(outputFolder, mexFolder, varargin)
%PACKAGE_TOOLBOX Packages the bartmachine toolbox as a .mltbx (MATLAB R2023a or later), in one of two builds.
%   FILE = PACKAGE_TOOLBOX writes build/bartmachine-<version>-sources-only.mltbx; PACKAGE_TOOLBOX(FOLDER) writes it into FOLDER. It holds no MEX or
%   other binary file, as File Exchange requires, so users run make once after installing (a C++17 compiler is needed).
%   FILE = PACKAGE_TOOLBOX(FOLDER, MEXFOLDER) writes bartmachine-<version>-full.mltbx, the download of the GitHub release: the same files and the
%   prebuilt MEX files of the four platforms, bartmex.mexa64, .mexw64, .mexmaca64 and .mexmaci64, so users compile nothing. They are looked for
%   in MEXFOLDER and the folders under it; it is an error if one is missing or there twice.
%   FILE = PACKAGE_TOOLBOX(FOLDER, MEXFOLDER, 'partial') takes the platforms that are there, at least one, to try a build locally. The file is named
%   after them, for example bartmachine-<version>-partial-glnxa64.mltbx. It is not for release.
%
%   The version is that of +bartmachine/version.m. The engine must have been copied first (python3 ../bindings/vendor.py engine). In every build:
%   +bartmachine, make.m, src/, engine/, tests/, doc/GettingStarted.m, Contents.m, README.md, CHANGELOG.md, TESTED.md and LICENSE. Not in it: the
%   vignette and its helpers (they need the repository), build/, and MEX files lying in +bartmachine/+internal (only MEXFOLDER's are taken).
%   .github/workflows/release-matlab.yml makes both builds.
%
%   The identifier below was generated once (2026-12-18) and must never change: it is how MATLAB knows that a new .mltbx is a new version
%   of the same toolbox. The builds share it because they are the same toolbox: MATLAB then never has both installed, where two identifiers would
%   leave two folders +bartmachine on the path, the first of which would silently win. To change from one build to the other of the same version,
%   uninstall first: MATLAB R2026b takes the second for the one it already has and installs nothing.
identifier = 'a2bf801f-7820-44cb-9a64-e4b5ff4afa08';

if exist('OCTAVE_VERSION', 'builtin') || isMATLABReleaseOlderThan('R2023a')   % the first with ToolboxOptions
    error('bartmachine:package', 'Packaging a .mltbx needs MATLAB R2023a or later (matlab.addons.toolbox.ToolboxOptions).');
end
here = fileparts(mfilename('fullpath'));
if nargin < 1 || isempty(outputFolder), outputFolder = fullfile(here, 'build'); end
if nargin < 2, mexFolder = ''; end
partial = isequal(varargin, {'partial'});
if ~isempty(varargin) && ~partial, error('bartmachine:package', 'The third argument can only be ''partial'''); end
if nargin >= 2 && isempty(mexFolder), error('bartmachine:package', 'The folder of the MEX files is empty'); end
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

[mexFiles, platforms] = findMexFiles(mexFolder, partial);
if isempty(mexFiles)
    build = 'sources-only';
elseif partial
    build = ['partial-' strjoin(platforms, '-')];
else
    build = 'full';
end

% packaged from a copy, so that the MEX files need not be put into this folder and what lies in it cannot get in
root = tempname;
cleanup = onCleanup(@() rmdir(root, 's'));
for i = 1:numel(files)
    files{i} = copyInto(files{i}, strrep(files{i}, here, root));
end
for i = 1:numel(mexFiles)
    files{end + 1} = copyInto(mexFiles{i}, fullfile(root, '+bartmachine', '+internal', ['bartmex' extensionOf(mexFiles{i})])); %#ok<AGROW>
end

opts = matlab.addons.toolbox.ToolboxOptions(root, identifier);
opts.ToolboxName = "bartmachine";
opts.ToolboxVersion = toolboxVersion;
about = sprintf(['Bayesian additive regression trees (BART; Chipman, George and McCulloch 2010) for regression and classification, ' ...
    'with credible and prediction intervals, variable selection and importance, models saved in the file format shared with R, Python and the ' ...
    'other bartMachine packages. The engine is that of bartMachine %s, in C++17. '], engine);
if isempty(mexFiles)
    opts.Summary = "Bayesian additive regression trees (BART) for regression and classification. Run make once after installing: a C++17 compiler is needed.";
    opts.Description = [about 'This is the sources-only build: after installing, run make once to compile the engine (see "mex -setup C++"). ' ...
        'The ready-to-run build, with the compiled MEX files for Windows, Linux and macOS inside, is on the GitHub releases page: ' ...
        'https://github.com/kapelner/bartMachine/releases (tags matlab-v...).'];
else
    opts.Summary = "Bayesian additive regression trees (BART) for regression and classification.";
    opts.Description = [about sprintf('The compiled MEX files are inside (%s): there is nothing to compile.', strjoin(platforms, ', '))];
end
opts.AuthorName = "Adam Kapelner";
opts.AuthorEmail = "kapelner@qc.cuny.edu";
opts.ToolboxFiles = string(files);
opts.ToolboxMatlabPath = string(root);
opts.ToolboxGettingStartedGuide = string(fullfile(root, 'doc', 'GettingStarted.m'));
% The oldest release the CI builds the MEX files with (release-matlab.yml) and that loads them; tested locally: R2026b.
opts.MinimumMatlabRelease = "R2023b";
systems = fieldnames(opts.SupportedPlatforms);
for i = 1:numel(systems)
    opts.SupportedPlatforms.(systems{i}) = ~strcmp(systems{i}, 'MatlabOnline');   % neither build was tried in MATLAB Online
end
if ~exist(outputFolder, 'dir'), mkdir(outputFolder); end
file = fullfile(outputFolder, sprintf('bartmachine-%s-%s.mltbx', toolboxVersion, build));
opts.OutputFile = string(file);
matlab.addons.toolbox.packageToolbox(opts);
fprintf('packaged %s: toolbox %s, engine %s, %d files, %d of them MEX files\n', file, toolboxVersion, engine, numel(files), numel(mexFiles));
end

function [files, platforms] = findMexFiles(folder, partial)
% the MEX file of every platform in folder and the folders under it; none if folder is empty
files = {};
platforms = {};
if isempty(folder), return, end
folder = char(folder);
if ~exist(folder, 'dir'), error('bartmachine:package', 'There is no folder %s', folder); end
known = {'glnxa64', 'mexa64'; 'win64', 'mexw64'; 'maca64', 'mexmaca64'; 'maci64', 'mexmaci64'};
missing = {};
for i = 1:size(known, 1)
    found = dir(fullfile(folder, '**', ['bartmex.' known{i, 2}]));
    if numel(found) > 1
        error('bartmachine:package', 'bartmex.%s is there more than once: %s', known{i, 2}, strjoin(fullfile({found.folder}, {found.name}), ', '));
    elseif isempty(found) || found.bytes == 0
        missing{end + 1} = sprintf('bartmex.%s (%s)', known{i, 2}, known{i, 1}); %#ok<AGROW>
    else
        files{end + 1} = fullfile(found.folder, found.name); %#ok<AGROW>
        platforms{end + 1} = known{i, 1}; %#ok<AGROW>
    end
end
if isempty(files) || (~isempty(missing) && ~partial)
    error('bartmachine:package', ['The full toolbox needs the MEX file of every platform; missing or empty in %s: %s. For a local build with fewer: ' ...
        'package_toolbox(outputFolder, mexFolder, ''partial'')'], folder, strjoin(missing, ', '));
end
end

function to = copyInto(from, to)
if ~exist(fileparts(to), 'dir'), mkdir(fileparts(to)); end
copyfile(from, to);
end

function extension = extensionOf(file)
[~, ~, extension] = fileparts(file);
end

function files = listed(folder, pattern)
% every file under folder whose name matches pattern, with its full path
entries = dir(fullfile(folder, '**', pattern));
entries = entries(~[entries.isdir]);
files = arrayfun(@(e) fullfile(e.folder, e.name), entries, 'UniformOutput', false)';
end
