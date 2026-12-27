function varargout = bartmex(varargin) %#ok<STOUT,INUSD>
% Runs only where the MEX file of this platform is missing: MATLAB and Octave prefer bartmex.<mexext> to this file of the same name
root = fileparts(fileparts(fileparts(mfilename('fullpath'))));
error('bartmachine:mex', ['bartmachine has no MEX file for this platform (+bartmachine/+internal/bartmex.%s). Compile it once: ' ...
    'cd(''%s''); make. That needs a C++17 compiler ("mex -setup C++" in MATLAB). The full toolbox, with the MEX files of Linux, Windows and ' ...
    'macOS inside, is at https://github.com/kapelner/bartMachine/releases (tags matlab-v...); uninstall this one before installing it.'], mexext, root);
end
