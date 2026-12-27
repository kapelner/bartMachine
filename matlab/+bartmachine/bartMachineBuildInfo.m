function info = bartMachineBuildInfo()
%bartmachine.bartMachineBuildInfo How the engine in the MEX file was compiled (R's bart_machine_build_info()).
%   A struct with version, compiler, openmp, kernels (the vectorized version of the inner loops in use on this processor) and fast_math. Results do not
%   depend on any of them.
%
%   See also bartmachine.engineVersion.
lines = regexp(strtrim(bartmachine.internal.utf8text(bartmachine.internal.bartmex('build_info'))), '\n', 'split');
info = struct('version', bartmachine.engineVersion());
for i = 1:numel(lines)
    at = find(lines{i} == '=', 1);
    value = lines{i}(at + 1:end);
    if any(strcmp(value, {'true', 'false'})), value = strcmp(value, 'true'); end
    info.(lines{i}(1:at - 1)) = value;
end
end
