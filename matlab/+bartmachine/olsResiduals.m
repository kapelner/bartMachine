function r = olsResiduals(X, y)
%bartmachine.olsResiduals The residuals of the least-squares regression of y on the model matrix of X.
%   r = bartmachine.olsResiduals(X, y) is a column: y minus its least-squares fit on bartmachine.dummifyData(X) with an intercept, as R's
%   linearity_test() takes them. Rows with missing values, which the regression leaves out, have NaN.
%
%   See also bartmachine.linearityTest, bartmachine.dummifyData.
if ~(isnumeric(y) && isreal(y)), error('bartmachine:type', 'y must be numbers'); end
columns = bartmachine.internal.toColumns(X, []);
r = bartmachine.internal.bartmex('ols_residuals', columns, double(full(y(:))));
end
