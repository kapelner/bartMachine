function o = extendedOptions(call)
% The parts that an extended model has besides its trees, under the names of the engine: what both bartmachine.bartMachineExtended and bartMachineOrdinal take
o = struct();
if ~isempty(call.LinearCovariates)
    names = call.LinearCovariates;
    if ischar(names) || isa(names, 'string'), names = cellstr(names); end
    if ~iscellstr(names), error('bartmachine:type', 'LinearCovariates must be names of columns'); end
    o.linear_covariates = names(:)';
end
if ~isempty(call.RandomIntercepts)
    name = call.RandomIntercepts;
    if isa(name, 'string'), name = char(name); end
    if ~ischar(name), error('bartmachine:type', 'RandomIntercepts must be the name of a column'); end
    o.random_intercepts = name;
end
end
