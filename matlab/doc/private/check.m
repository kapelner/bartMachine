function check(line, name, values)
%CHECK Records a number of the vignette, which doc/check_vignette.py compares with R's, by the line of the block of R's vignette.
global VIGNETTE_NUMBERS
if isempty(VIGNETTE_NUMBERS), VIGNETTE_NUMBERS = struct(); end
key = sprintf('L%d', line);
if ~isfield(VIGNETTE_NUMBERS, key), VIGNETTE_NUMBERS.(key) = struct(); end
if iscell(values), values = values(:)'; else, values = arrayfun(@(v) sprintf('%.17g', v), double(values(:)'), 'UniformOutput', false); end   % as text: Octave's jsonencode cuts small numbers to 0
VIGNETTE_NUMBERS.(key).(name) = values;
end
