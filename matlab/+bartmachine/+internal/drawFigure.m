function [fig, axesHandles] = drawFigure(descriptions, columns, fig)
% Draws figures of the engine with MATLAB's or Octave's graphics.
% descriptions: a cell of JSON texts, one per part (bindings/plot/README.md of the repository says what they hold); columns: how many parts side by side.
% fig: a figure to draw into again, if it is still there; without it, or with [], a new one. Returns the figure and the axes of all panels.
parts = cellfun(@jsondecode, descriptions, 'UniformOutput', false);
if nargin < 3 || isempty(fig) || ~ishghandle(fig)
    fig = figure();
else
    set(0, 'CurrentFigure', fig);  % without bringing the window to the front
    clf(fig);
end
axesHandles = [];
rows = ceil(numel(parts) / columns);
for i = 1:numel(parts)
    panels = asCell(parts{i}.panels);
    for k = 1:numel(panels)
        if numel(parts) == 1
            ax = subplot(numel(panels), 1, k);
        else
            ax = subplot(rows, columns, i);
        end
        drawPanel(ax, panels{k});
        axesHandles(end + 1) = double(ax); %#ok<AGROW>
    end
end
end

function drawPanel(ax, panel)
MM = 72 / 25.4;  % points per millimeter: the sizes of the description are ggplot2's, in mm
hold(ax, 'on');
layers = asCell(panel.layers);
if ofGnuplot(ax)   % its ribbons are not transparent: they go below the rest, in the color they would have on white
    ribbons = cellfun(@(L) strcmp(L.type, 'ribbon'), layers);
    layers = [layers(ribbons), layers(~ribbons)];
end
xRange = [Inf -Inf];
yRange = [Inf -Inf];
later = {};  % what needs the limits of the panel
for i = 1:numel(layers)
    L = layers{i};
    color = rgb(L.color);
    width = max(0.5, MM * L.size);
    style = '-';
    if L.dashed, style = '--'; end
    x = numbers(L.x); y = numbers(L.y); xEnd = numbers(L.x_end); yEnd = numbers(L.y_end);
    switch L.type
        case 'points'
            ok = isfinite(x) & isfinite(y);
            colors = repmat({L.color}, numel(x), 1);
            if ~isempty(L.colors), colors = asTexts(L.colors); end
            shapes = repmat({L.shape}, numel(x), 1);
            if ~isempty(L.shapes), shapes = asTexts(L.shapes); end
            keys = strcat(colors, '/', shapes);
            kinds = unique(keys(ok));
            for k = 1:numel(kinds)
                which = ok & strcmp(keys, kinds{k});
                first = find(which, 1);
                [marker, filled] = markerOf(shapes{first});
                c = rgb(colors{first});
                face = 'none';
                if filled, face = c; end
                line(x(which), y(which), 'LineStyle', 'none', 'Marker', marker, 'Color', c, 'MarkerFaceColor', face, 'MarkerSize', max(2, width), 'Parent', ax);
            end
            xRange = grow(xRange, x(ok)); yRange = grow(yRange, y(ok));
        case 'line'
            line(x, y, 'Color', color, 'LineWidth', width, 'LineStyle', style, 'Parent', ax);
            xRange = grow(xRange, x); yRange = grow(yRange, y);
        case 'hlines'
            yRange = grow(yRange, y);
            later{end + 1} = {'h', y, color, width, style}; %#ok<AGROW>
        case 'vlines'
            xRange = grow(xRange, x);
            later{end + 1} = {'v', x, color, width, style}; %#ok<AGROW>
        case 'abline'
            later{end + 1} = {'a', [L.intercept L.slope], color, width, style}; %#ok<AGROW>
        case 'segments'
            toEdge = ~isfinite(yEnd);
            if any(~toEdge)
                n = sum(~toEdge);
                line(reshape([x(~toEdge)'; xEnd(~toEdge)'; nan(1, n)], [], 1), reshape([y(~toEdge)'; yEnd(~toEdge)'; nan(1, n)], [], 1), ...
                     'Color', color, 'LineWidth', width, 'Parent', ax);
            end
            if any(toEdge), later{end + 1} = {'s', [x(toEdge), y(toEdge), xEnd(toEdge)], color, width, style}; end %#ok<AGROW>
            xRange = grow(xRange, [x; xEnd]); yRange = grow(yRange, [y; yEnd(~toEdge)]);
        case 'bars'
            half = L.bar_width / 2;
            edge = 'none';
            if L.outline, edge = color; end
            patch([x' - half; x' + half; x' + half; x' - half], [zeros(2, numel(y)); y'; y'], rgb(L.fill), 'EdgeColor', edge, 'LineWidth', width, 'Parent', ax);
            xRange = grow(xRange, [x - half; x + half]); yRange = grow(yRange, [0; y]);
        case 'errorbars'
            half = L.bar_width / 2;
            n = numel(x);
            gap = nan(1, n);
            xs = [x'; x'; gap; x' - half; x' + half; gap; x' - half; x' + half; gap];
            ys = [y'; yEnd'; gap; y'; y'; gap; yEnd'; yEnd'; gap];
            line(xs(:), ys(:), 'Color', color, 'LineWidth', width, 'Parent', ax);
            xRange = grow(xRange, [x - half; x + half]); yRange = grow(yRange, [y; yEnd]);
        case 'ribbon'
            ok = isfinite(x) & isfinite(y) & isfinite(yEnd);
            [fill, alpha] = deal(rgb(L.fill), L.alpha);
            if ofGnuplot(ax), [fill, alpha] = deal(1 - alpha * (1 - fill), 1); end
            patch([x(ok); flipud(x(ok))], [y(ok); flipud(yEnd(ok))], fill, 'EdgeColor', 'none', 'FaceAlpha', alpha, 'Parent', ax);
            xRange = grow(xRange, x(ok)); yRange = grow(yRange, [y(ok); yEnd(ok)]);
        case 'texts'
            ok = isfinite(x) & isfinite(y);
            words = asTexts(L.labels);
            later{end + 1} = {'t', {x(ok), y(ok), words(ok)}, color, width, style}; %#ok<AGROW>
            xRange = grow(xRange, x(ok)); yRange = grow(yRange, y(ok));
        otherwise
            error('bartmachine:internal', 'this version does not know the layer %s: update the toolbox', L.type);
    end
end
% ggplot2 leaves 5% of the range on either side of the limits, given or from the data
xLimits = limitsOf(numbers(panel.x_limits), xRange);
yLimits = limitsOf(numbers(panel.y_limits), yRange);
categories = asTexts(panel.categories);
if ~isempty(categories)
    xLimits = [0.4, numel(categories) + 0.6];
    set(ax, 'XTick', 1:numel(categories), 'XTickLabel', tickTexts(ax, categories));
    try
        set(ax, 'XTickLabelRotation', 90);
    catch
        % an Octave without the property keeps the labels level
    end
end
below = {};
if isfield(panel, 'y_categories'), below = asTexts(panel.y_categories); end
if ~isempty(below), yLimits = [0.4, numel(below) + 0.6]; end
for i = 1:numel(later)
    [kind, v, color, width, style] = later{i}{:};
    switch kind
        case 'h'
            for value = v(isfinite(v))', line(xLimits, [value value], 'Color', color, 'LineWidth', width, 'LineStyle', style, 'Parent', ax); end
        case 'v'
            for value = v(isfinite(v))', line([value value], yLimits, 'Color', color, 'LineWidth', width, 'LineStyle', style, 'Parent', ax); end
        case 'a'
            line(xLimits, v(1) + v(2) * xLimits, 'Color', color, 'LineWidth', width, 'LineStyle', style, 'Parent', ax);
        case 't'   % a little above the marks
            for r = 1:numel(v{1})
                text(v{1}(r), v{2}(r) + 0.015 * diff(yLimits), v{3}{r}, 'HorizontalAlignment', 'center', 'VerticalAlignment', 'bottom', 'FontSize', 8, 'Color', color, ...
                     'Interpreter', 'none', 'Parent', ax);
            end
        case 's'
            for r = 1:size(v, 1), line(v(r, [1 3]), [v(r, 2) yLimits(2)], 'Color', color, 'LineWidth', width, 'Parent', ax); end
    end
end
set(ax, 'XLim', xLimits, 'YLim', yLimits, 'Box', 'off', 'XGrid', 'on', 'YGrid', 'on', 'Layer', 'bottom');
if ~isempty(below)
    set(ax, 'YTick', 1:numel(below), 'YTickLabel', tickTexts(ax, below));
    if exist('OCTAVE_VERSION', 'builtin')   % MATLAB makes room for long labels itself
        longest = max(cellfun(@numel, regexp(strjoin(below(:)', '\n'), '\n', 'split')));
        at = get(ax, 'Position');
        left = min(0.5, 0.03 + 0.014 * longest);   % of the width of a figure of the usual size
        if left > at(1), set(ax, 'Position', [left, at(2), at(1) + at(3) - left, at(4)]); end
    end
elseif isfield(panel, 'y_absolute') && panel.y_absolute
    ticks = get(ax, 'YTick');   % kept, as the labels do not follow them
    set(ax, 'YTick', ticks, 'YTickLabel', arrayfun(@(v) sprintf('%g', abs(v)), ticks, 'UniformOutput', false));
end
try
    if strcmp(panel.theme, 'minimal')
        set(ax, 'Color', [1 1 1], 'GridColor', [0.75 0.75 0.75], 'GridAlpha', 1, 'TickLength', [0 0]);
    else
        set(ax, 'Color', [235 235 235] / 255, 'GridColor', [1 1 1], 'GridAlpha', 1);
    end
catch
    % an older Octave draws its own grid
end
heading = panel.title;
if ~isempty(panel.subtitle)
    if isempty(heading), heading = panel.subtitle; else, heading = sprintf('%s\n%s', heading, panel.subtitle); end
end
more = sum(heading == sprintf('\n'));
if more > 0 && exist('OCTAVE_VERSION', 'builtin')   % room for the lines after the first, which MATLAB makes itself
    at = get(ax, 'Position');
    set(ax, 'Position', [at(1:3), at(4) - 0.036 * more]);
end
t = title(ax, severalLines(ax, heading), 'Interpreter', 'none', 'FontWeight', 'normal');
try
    set(ax, 'TitleHorizontalAlignment', 'left');  % as ggplot2; MATLAB R2020b and later
catch
    try
        set(t, 'HorizontalAlignment', 'left', 'Units', 'normalized');
        position = get(t, 'Position');
        set(t, 'Position', [0, position(2:end)]);
    catch
    end
end
xlabel(ax, severalLines(ax, panel.x_label), 'Interpreter', 'none');
ylabel(ax, severalLines(ax, panel.y_label), 'Interpreter', 'none');
if isstruct(panel.legend)
    entries = asCell(panel.legend.entries);
    keys = zeros(1, numel(entries));
    labels = cell(1, numel(entries));
    for i = 1:numel(entries)
        [marker, filled] = markerOf(entries{i}.shape);
        c = rgb(entries{i}.color);
        face = 'none';
        if filled, face = c; end
        style = 'none';
        if panel.legend.lines, style = '-'; end
        if isfield(entries{i}, 'dashed') && ~isempty(entries{i}.dashed) && entries{i}.dashed, style = '--'; end
        keys(i) = double(line(NaN, NaN, 'LineStyle', style, 'Marker', marker, 'Color', c, 'MarkerFaceColor', face, 'LineWidth', 1.5, 'Parent', ax));
        labels{i} = entries{i}.label;
    end
    box = legend(ax, keys, labels, 'Location', 'eastoutside', 'Interpreter', 'none');
    if ~isempty(panel.legend.title)
        try
            title(box, panel.legend.title);
        catch
        end
    end
end
hold(ax, 'off');
end

function yes = ofGnuplot(ax)
% Whether Octave draws with gnuplot, as it does without a display
yes = false;
if exist('OCTAVE_VERSION', 'builtin'), yes = strcmp(get(ancestor(ax, 'figure'), '__graphics_toolkit__'), 'gnuplot'); end
end

function out = severalLines(ax, text)
% A title or label that may have several lines. Octave writes the line breaks as they are into its commands for gnuplot, which ends them there: gnuplot reads \n
out = regexp(text, '\n', 'split');
if ofGnuplot(ax), out = strrep(text, sprintf('\n'), '\n'); end
end

function labels = tickTexts(ax, labels)
% Labels of an axis, which may have several lines: only the TeX interpreter breaks them
if ofGnuplot(ax)   % it knows no interpreter of the labels: \\ before what its enhanced texts read as commands
    set(ax, 'TickLabelInterpreter', 'none');
    labels = strrep(regexprep(labels, '([_^{}@&~])', '\\\\$1'), sprintf('\n'), '\n');
    return
end
several = ~cellfun(@isempty, strfind(labels, sprintf('\n')));
try
    if ~any(several)
        set(ax, 'TickLabelInterpreter', 'none');
        return
    end
    set(ax, 'TickLabelInterpreter', 'tex');
    labels = regexprep(labels, '([\\_^{}])', '\\$1');
    labels = strrep(labels, sprintf('\n'), '\newline');
catch
    labels = strrep(labels, sprintf('\n'), ' ');   % an Octave without the property
end
end

function c = asCell(v)
% The elements of what jsondecode made of an array of objects: a struct array, or a cell if the objects differ
if iscell(v)
    c = v(:)';
elseif isempty(v)
    c = {};
else
    c = arrayfun(@(e) e, v(:)', 'UniformOutput', false);
end
end

function c = asTexts(v)
if ischar(v), c = {v}; elseif isempty(v), c = {}; else, c = v(:); end
end

function v = numbers(v)
% A column of numbers; null is NaN
if iscell(v)
    out = nan(numel(v), 1);
    for i = 1:numel(v)
        if isnumeric(v{i}) && isscalar(v{i}), out(i) = v{i}; end
    end
    v = out;
elseif isempty(v)
    v = zeros(0, 1);
else
    v = double(v(:));
end
end

function c = rgb(text)
c = sscanf(text(2:end), '%2x')' / 255;
end

function [marker, filled] = markerOf(shape)
switch shape
    case 'circle', marker = 'o'; filled = true;
    case 'open_circle', marker = 'o'; filled = false;
    case 'cross', marker = 'x'; filled = false;
    case 'none', marker = 'none'; filled = false;
    otherwise, marker = '*'; filled = false;
end
end

function range = grow(range, values)
values = values(isfinite(values));
if ~isempty(values), range = [min(range(1), min(values)), max(range(2), max(values))]; end
end

function limits = limitsOf(given, range)
if ~all(isfinite(range)), range = [0 1]; end
limits = range;
if numel(given) == 2
    limits(isfinite(given)) = given(isfinite(given));
end
if limits(2) <= limits(1), limits = limits(1) + [-0.5 0.5]; end
limits = limits + 0.05 * diff(limits) * [-1 1];
end
