function [data, column] = withoutField(data, name)
%WITHOUTFIELD A struct of columns without one of them, and that column.
column = data.(name);
data = rmfield(data, name);
end
