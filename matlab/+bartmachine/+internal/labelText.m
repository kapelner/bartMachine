function t = labelText(v)
% A class as R prints its level: 1 and not 1.0
if iscell(v), v = v{1}; end
if ischar(v)
    t = v;
elseif islogical(v)
    t = mat2str(v);
elseif isnumeric(v)
    t = sprintf('%.15g', double(v));
else
    t = char(v);  % string, categorical
end
end
