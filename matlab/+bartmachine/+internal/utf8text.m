function out = utf8text(bytes)
% The text of UTF-8 bytes from the MEX file, or of a cell of them
if iscell(bytes)
    out = cellfun(@bartmachine.internal.utf8text, bytes, 'UniformOutput', false);
    return
end
if isempty(bytes)
    out = '';
elseif exist('OCTAVE_VERSION', 'builtin')
    out = char(bytes);  % Octave's texts are bytes
else
    out = native2unicode(bytes, 'UTF-8');
end
end
