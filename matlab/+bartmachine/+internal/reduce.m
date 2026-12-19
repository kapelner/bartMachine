function out = reduce(x, dim, isMean, skipNan)
%bartmachine.internal.reduce Sums or means by the engine, in plain double arithmetic and index order: R's averages bit for bit.
%   out = bartmachine.internal.reduce(x, dim, isMean, skipNan) gives the sums (isMean false) or means of the columns of the matrix x (dim 1: a row,
%   as sum(x, 1)) or of its rows (dim 2: a column, as sum(x, 2)). skipNan: NaN entries are left out of the sums and the counts ('omitnan'); with
%   none left a mean is NaN, a sum 0.
if nargin < 4, skipNan = false; end
out = bartmachine.internal.bartmex('reduce', double(x), dim == 2, logical(isMean), logical(skipNan));
end
