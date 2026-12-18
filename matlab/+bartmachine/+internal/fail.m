function fail(varargin)
% An error of a wrong argument: fail(format, ...)
error('bartmachine:invalid', varargin{:});
end
