function check(line, name, values)
%CHECK Records a number of the vignette, which doc/check_vignette.py compares with R's, by the line of the block of R's vignette.
global VIGNETTE_NUMBERS
if isempty(VIGNETTE_NUMBERS), VIGNETTE_NUMBERS = struct(); end
key = sprintf('L%d', line);
if ~isfield(VIGNETTE_NUMBERS, key), VIGNETTE_NUMBERS.(key) = struct(); end
if iscell(values), values = values(:)'; else, values = double(values(:)'); end
VIGNETTE_NUMBERS.(key).(name) = values;
end
