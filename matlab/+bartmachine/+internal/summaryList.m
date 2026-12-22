function s = summaryList(r, varargin)
% The numbers of the list that R's summary() returns: version, the fields given, then those of the engine
s = struct('version', bartmachine.engineVersion(), varargin{:});
names = fieldnames(r);
for i = 1:numel(names), s.(names{i}) = r.(names{i}); end
if isfield(s, 'use_missing_data'), s.use_missing_data = s.use_missing_data ~= 0; end
end
