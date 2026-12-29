function out = readLines(path)
%READLINES A file of lines "<label> <numbers...>" as a struct array with Label and Values (exact doubles; inf is Inf, nan NaN)
lines = regexp(strtrim(fileread(path)), '\r?\n', 'split');
out = struct('Label', {}, 'Values', {});
for i = 1:numel(lines)
    parts = regexp(strtrim(lines{i}), ' ', 'split');
    values = zeros(numel(parts) - 1, 1);
    for j = 2:numel(parts)
        if strcmp(parts{j}, 'inf'), values(j - 1) = Inf; elseif strcmp(parts{j}, 'nan'), values(j - 1) = NaN; else, values(j - 1) = sscanf(parts{j}, '%f'); end
    end
    out(end + 1) = struct('Label', parts{1}, 'Values', values); %#ok<AGROW>
end
end
