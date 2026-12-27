function yes = isOrdinal(y, arguments)
% Whether the response is ordinal: 'Levels' are given, or it is an ordinal categorical with three or more of them that is not taken as something else ('Classification' or
% 'PositiveClass'). The other options of an ordinal response need that.
[levels, others, classification, positive] = deal(false);
for i = 1:2:numel(arguments) - 1
    if ~(ischar(arguments{i}) || isa(arguments{i}, 'string')) || isempty(arguments{i + 1}), continue, end
    switch lower(strrep(char(arguments{i}), '_', ''))
        case 'levels', levels = true;
        case {'ordinallink', 'linearcovariates', 'randomintercepts'}, others = true; name = char(arguments{i});
        case 'classification', classification = true;
        case 'positiveclass', positive = true;
    end
end
yes = levels || (isa(y, 'categorical') && isordinal(y) && numel(categories(y)) > 2 && ~classification && ~positive);
if levels && (classification || positive), bartmachine.internal.fail('Classification and PositiveClass are for a response of two classes, and y is ordinal'); end
if others && ~yes, bartmachine.internal.fail('%s is for an ordinal response here: give the values of y from the lowest to the highest as ''Levels''', name); end
end
