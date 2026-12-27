function [columns, numbers, engine, call, classes] = problem(X, y, arguments, ownDefaults)
% What the functions that build models share: the data, the response and the options as the MEX file takes them
callDefaults = struct('Classification', [], 'PositiveClass', [], 'NumThreads', [], 'Progress', [], 'Verbose', false);
names = fieldnames(ownDefaults);
for i = 1:numel(names)
    callDefaults.(names{i}) = ownDefaults.(names{i});
end
[columns, columnNames] = bartmachine.internal.toColumns(X, []);
[engine, call] = bartmachine.internal.parseOptions(arguments, callDefaults, columnNames);
[numbers, classes] = bartmachine.internal.toResponse(y, call.Classification, call.PositiveClass);
engine.classification = ~isempty(classes);
engine.num_threads = call.NumThreads;
if isempty(engine.num_threads), engine.num_threads = bartmachine.internal.defaultThreads(); end
if ~isempty(call.Progress)
    if ~isa(call.Progress, 'function_handle'), error('bartmachine:type', 'Progress must be a function handle'); end
    engine.progress = call.Progress;
end
call.ColumnNames = columnNames;
end
