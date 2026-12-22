function t = asTable(s)
% A struct of columns as a table in MATLAB; Octave, which has none, keeps the struct
t = s;
if exist('struct2table', 'file') && ~exist('OCTAVE_VERSION', 'builtin'), t = struct2table(s); end
end
