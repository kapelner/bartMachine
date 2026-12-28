function [engine, call] = parseOptions(arguments, callDefaults, columnNames)
% Splits name-value arguments into the options of the engine (a struct with its names) and those of the calling function.
% Names are taken without regard to case and underscores: 'NumTrees', 'numTrees' and 'num_trees' are the same.
% callDefaults: a struct with the names and defaults of the function's own options. An empty value leaves an option at its default.
bartmachine.internal.needMex();
defaults = bartmachine.internal.bartmex('defaults');
engineNames = fieldnames(defaults);
callNames = fieldnames(callDefaults);
key = @(name) lower(strrep(name, '_', ''));
engineKeys = cellfun(key, engineNames, 'UniformOutput', false);
callKeys = cellfun(key, callNames, 'UniformOutput', false);
engine = struct();
call = callDefaults;
if mod(numel(arguments), 2) ~= 0, bartmachine.internal.fail('options are given as pairs of a name and a value'); end
for i = 1:2:numel(arguments)
    name = arguments{i};
    value = arguments{i + 1};
    if isa(name, 'string') && isscalar(name), name = char(name); end
    if ~ischar(name), bartmachine.internal.fail('the name of an option must be a text'); end
    own = find(strcmp(key(name), callKeys), 1);
    if ~isempty(own)
        if ~isempty(value), call.(callNames{own}) = value; end
        continue
    end
    which = find(strcmp(key(name), engineKeys), 1);
    if isempty(which)
        bartmachine.internal.fail('there is no option %s; the options of a model are %s', name, strjoin(bartmachine.internal.pascalNames(engineNames)', ', '));
    end
    option = engineNames{which};
    if isempty(value), continue, end
    switch option
        case {'s_sq_y', 'response_transform'}
            if isa(value, 'string'), value = char(value); end
            if ~ischar(value), error('bartmachine:type', '%s must be a text', name); end
        case 'error_prior'
            if ~(isstruct(value) && isscalar(value)), error('bartmachine:type', '%s must be a struct with the parts of the prior', name); end
            parts = {'nu', 'q', 'mean_scale', 'max_clusters', 'power', 'concentration'};
            given = fieldnames(value);
            prior = struct();
            for p = 1:numel(given)
                part = find(strcmp(key(given{p}), cellfun(key, parts, 'UniformOutput', false)), 1);
                if isempty(part)
                    bartmachine.internal.fail('%s has some of the parts %s; it has %s', name, strjoin(bartmachine.internal.pascalNames(parts), ', '), given{p});
                end
                number = value.(given{p});
                if ~(isnumeric(number) && isreal(number) && isscalar(number)), error('bartmachine:type', '%s of %s must be one number', given{p}, name); end
                prior.(parts{part}) = double(number);
            end
            value = prior;
        case {'mh_prob_steps', 'cov_prior_vec'}
            if ~(isnumeric(value) && isreal(value)), error('bartmachine:type', '%s must be numbers', name); end
            value = double(value(:))';
        case 'interaction_constraints'
            if ~iscell(value), error('bartmachine:type', '%s must be a cell of groups of columns', name); end
            value = cellfun(@(group) bartmachine.internal.columnNumbers(group, columnNames), value, 'UniformOutput', false);
        otherwise
            if ~((isnumeric(value) || islogical(value)) && isreal(value) && isscalar(value))
                error('bartmachine:type', '%s must be one number', name);
            end
            if islogical(defaults.(option))
                if ~(islogical(value) || value == 0 || value == 1), error('bartmachine:type', '%s must be true or false', name); end
                value = logical(value);
            else
                value = double(value);
            end
    end
    engine.(option) = value;
end
end
