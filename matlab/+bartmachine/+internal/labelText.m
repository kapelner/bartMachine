function t = labelText(v)
% A class as R prints its level: 1 and not 1.0
if ischar(v)
    t = v;
elseif isstring(v)
    t = char(v);
elseif islogical(v)
    t = mat2str(v);
else
    t = sprintf('%.15g', double(v));
end
end
