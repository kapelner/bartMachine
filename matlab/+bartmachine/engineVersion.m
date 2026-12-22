function v = engineVersion()
%bartmachine.engineVersion The version of the C++ engine, which is that of the R package it comes from.
%
%   See also bartmachine.version.
bartmachine.internal.needMex();
v = bartmachine.internal.utf8text(bartmachine.internal.bartmex('version'));
end
