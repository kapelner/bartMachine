function raw = modelCheck(model, name, X, call)
% Runs a check of a fitted model of any kind (bartmachine.CheckedModel) and gives the results as the MEX file does. name: that of R's function; X: the training data, [] if not
% given; call: the options, whose names are those of the engine but for their case. What is empty is not given: the engine has R's defaults
[training, new, elsewhere] = deal([]);
if ~isempty(X), training = columnsOf(model, X); end
if isfield(call, 'NewData') && ~isempty(call.NewData), new = columnsOf(model, call.NewData); end
if isfield(call, 'SearchIn') && ~isempty(call.SearchIn), elsewhere = bartmachine.internal.toColumns(call.SearchIn, []); end
progress = [];
if isfield(call, 'Progress') && ~isempty(call.Progress)
    if ~isa(call.Progress, 'function_handle'), error('bartmachine:type', 'Progress must be a function handle'); end
    progress = call.Progress;
end
o = struct();
if isfield(call, 'NewY') && ~isempty(call.NewY), o.new_y = responses(model, call.NewY); end
if isfield(call, 'NewEvent') && ~isempty(call.NewEvent)
    o.new_event = double(call.NewEvent(:));
    o.new_event(~ismember(o.new_event, [0 1])) = -1;   % for the engine to refuse
end
numbers = struct('NewExposure', 'new_exposure', 'NewYUpper', 'new_y_upper', 'NewTime', 'new_time', 'FoldsVec', 'folds_vec', 'KFolds', 'k_folds', 'ConfLevel', 'conf_level', ...
                 'Seed', 'seed', 'NumBins', 'num_bins', 'OutOfFold', 'out_of_fold', 'NumDraws', 'num_draws', 'Times', 'times', 'NumGroups', 'num_groups', ...
                 'LogScale', 'log_scale', 'Estimand', 'estimand', 'ModelPropensity', 'model_propensity', 'Propensity', 'propensity', 'MaxDepth', 'max_depth', ...
                 'MinSize', 'min_size', 'NumSignFlips', 'num_sign_flips', 'CoverageLevel', 'coverage_level');
names = fieldnames(numbers);
for i = 1:numel(names)
    if ~isfield(call, names{i}) || isempty(call.(names{i})), continue, end
    value = call.(names{i});
    if ~((isnumeric(value) || islogical(value)) && isreal(value)), error('bartmachine:type', '%s must be numbers', names{i}); end
    o.(numbers.(names{i})) = double(full(value(:)));
end
if isfield(call, 'StatisticsOf')
    o.statistics = call.StatisticsOf;
    o.statistic_names = call.StatisticNames;
end
raw = bartmachine.internal.bartmex('model_check', name, model.Id, training, new, elsewhere, call.NumThreads, o, progress);
end

function columns = columnsOf(model, data)
    info = [];   % the engine then picks the columns by name
    if ~isa(model, 'bartmachine.ExtendedModel'), info = model.Info; end
    columns = bartmachine.internal.toColumns(data, info);
end

function y = responses(model, y)
    % numbers; of classes 1 for the one whose probability is predicted and 0 for the other, or the levels from 0; NaN is missing
    if isa(model, 'bartmachine.WrapperModel') || isa(model, 'bartmachine.BcfModel') || ...
       (~isa(model, 'bartmachine.MulticlassModel') && isempty(model.Classes) && ~model.Classification)
        if ~((isnumeric(y) || islogical(y)) && isreal(y)), error('bartmachine:type', 'NewY must be numbers'); end
        y = double(y(:));
        return
    end
    if isempty(model.Classes)
        bartmachine.internal.fail('the file of the model has no labels of its classes: give them as ''Classes'' to bartMachineLoad or fromBytes');
    end
    texts = bartmachine.internal.textColumn(y);
    if iscell(texts)
        y = texts;
        absent = cellfun(@isempty, texts);
    else
        y = y(:);
        absent = isnan(double(y));
    end
    codes = nan(numel(absent), 1);
    if iscell(model.Classes) && ~iscell(y), y = arrayfun(@bartmachine.internal.labelText, y, 'UniformOutput', false); end
    codes(~absent) = bartmachine.internal.codesOf(y(~absent), model.Classes) - 1;
    y = codes;
end
