function names = pascalNames(names)
% The names of the engine's options as the toolbox shows them: num_trees is NumTrees
for i = 1:numel(names)
    parts = strsplit(names{i}, '_');
    parts = cellfun(@(p) [upper(p(1)) p(2:end)], parts, 'UniformOutput', false);
    names{i} = [parts{:}];
end
end
