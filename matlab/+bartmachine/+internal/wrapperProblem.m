function [columns, engine, call] = wrapperProblem(X, arguments, own, added)
% What the fits of the models built on the existing fits and of multiclass models share: the covariates, the options of the engine (with
% num_threads and progress, as the MEX file takes them) and the function's own options. own: a struct with their names and defaults ([]: the engine's).
callDefaults = struct('NumThreads', [], 'Progress', [], 'Verbose', false);
names = fieldnames(own);
for i = 1:numel(names)
    callDefaults.(names{i}) = own.(names{i});
end
[columns, columnNames] = bartmachine.internal.toColumns(X, []);
% added: the columns the model adds after the covariates, which InteractionConstraints may name (or number, after the covariates)
if nargin < 4, added = {}; end
clash = intersect(columnNames, added);
if ~isempty(clash), bartmachine.internal.fail('a covariate is called "%s", as a column that the model adds: rename it', clash{1}); end
[engine, call] = bartmachine.internal.parseOptions(arguments, callDefaults, [reshape(columnNames, 1, []), reshape(added, 1, [])]);
engine.num_threads = call.NumThreads;
if isempty(engine.num_threads), engine.num_threads = bartmachine.internal.defaultThreads(); end
if ~isempty(call.Progress)
    if ~isa(call.Progress, 'function_handle'), error('bartmachine:type', 'Progress must be a function handle'); end
    engine.progress = call.Progress;
end
end
