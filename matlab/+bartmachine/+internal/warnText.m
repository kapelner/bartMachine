function warnText(id, bytes)
% Gives a text of the MEX file as a warning, as R does ('Verbose', true); an empty text is none
if ~isempty(bytes), warning(id, '%s', regexprep(bartmachine.internal.utf8text(bytes), '\n$', '')); end
end
