function w = wrapperOptions(call, names)
% The options of bart_wrapper_options among those of a call: names maps each name of the call to its name in C. Empty values are left out (the
% engine's defaults).
w = struct();
keys = fieldnames(names);
for i = 1:numel(keys)
    value = call.(keys{i});
    if isempty(value), continue, end
    key = names.(keys{i});
    switch key
        case {'added_weights', 'propensity_scores', 'exposure', 'dispersion_prior'}
            if ~(isnumeric(value) && isreal(value)), error('bartmachine:type', '%s must be numbers', keys{i}); end
            value = double(value(:))';
        case 'event_level'
            if isa(value, 'string'), value = char(value); end
            if ~ischar(value), error('bartmachine:type', '%s must be a text', keys{i}); end
        otherwise
            if ~((isnumeric(value) || islogical(value)) && isreal(value) && isscalar(value)), error('bartmachine:type', '%s must be one number', keys{i}); end
            value = double(value);
    end
    w.(key) = value;
end
end
