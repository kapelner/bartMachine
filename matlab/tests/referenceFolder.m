function folder = referenceFolder(name)
%REFERENCEFOLDER bindings/reference/<name> (BARTMACHINE_REFERENCE overrides bindings/reference)
folder = getenv('BARTMACHINE_REFERENCE');
if isempty(folder)
    folder = fullfile(fileparts(fileparts(fileparts(mfilename('fullpath')))), 'bindings', 'reference');
end
folder = fullfile(folder, name);
end
