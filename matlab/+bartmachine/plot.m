function [fig, ax] = plot(result, varargin)
%bartmachine.plot Draws the result of a function of the toolbox, as the R package does.
%   bartmachine.plot(result) draws what bartmachine.varImportance, bartmachine.interactions, bartmachine.rmseByNumTrees,
%   bartmachine.permutationTest or bartmachine.selectVariables returned. [fig, ax] = ... returns the figure and the axes.
%
%   Options:
%     'NumPlot'  only so many of the features, or pairs, with the largest values (all features; 50 pairs)
%     'Title'    of the plot of a permutation test
%
%   The plots of a model are its methods: plotConvergenceDiagnostics, plotYVsYhat, plotSigsqsHistogram and
%   plotPartialDependence.
%
%   See also bartmachine.BartMachine.
if ~(isstruct(result) && isscalar(result) && isfield(result, 'Plot') && isfield(result.Plot, 'Kind'))
    bartmachine.internal.fail('this is not a result of varImportance, interactions, rmseByNumTrees, permutationTest or selectVariables');
end
call = bartmachine.internal.ownOptions(varargin, struct('NumPlot', [], 'Title', []));
a = result.Plot;
switch a.Kind
    case 'var_importance'
        a.features = result.Features; a.mean = result.Mean; a.sd = result.Sd;
        a.num_plot = numel(result.Features);
    case 'multiclass_var_importance'
        a.features = result.Features; a.mean = result.Mean;
        a.num_plot = numel(result.Features);
    case 'interactions'
        a.features = result.Features; a.mean = result.Mean(:); a.sd = result.Sd(:);
        a.num_plot = 50;
    case 'rmse_by_num_trees'
        a.tree_counts = result.TreeCounts; a.rmses = result.Rmses(:); a.in_sample = result.InSample;
    case {'permutation_test', 'multiclass_permutation_test'}
        a.fit = result.Fit; a.permuted_fits = result.PermutedFits; a.p_value = result.PValue;
        if ~isempty(call.Title), a.title = call.Title; end
    case 'variable_selection'
        a.num_plot = numel(result.Features);
    otherwise
        bartmachine.internal.fail('there is no plot of %s', a.Kind);
end
if ~isempty(call.NumPlot) && isfield(a, 'num_plot'), a.num_plot = call.NumPlot; end
json = bartmachine.internal.utf8text(bartmachine.internal.bartmex('figure', a.Kind, rmfield(a, 'Kind')));
[fig, ax] = bartmachine.internal.drawFigure({json}, 1);
end
