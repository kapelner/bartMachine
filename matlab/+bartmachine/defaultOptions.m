function options = defaultOptions()
%bartmachine.defaultOptions The options of a model and their defaults, as the engine has them.
%   options = bartmachine.defaultOptions() is a struct with a field per option; [] means that the option is not set. bartmachine.bartMachine explains them.
%
%   See also bartmachine.bartMachine.
bartmachine.internal.needMex();
given = bartmachine.internal.bartmex('defaults');
names = fieldnames(given);
shown = bartmachine.internal.pascalNames(names);
options = struct();
for i = 1:numel(names)
    options.(shown{i}) = given.(names{i});
end
end
