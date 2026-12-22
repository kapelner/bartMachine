function result = linearityTest(X, y, varargin)
%bartmachine.linearityTest Tests whether y depends on X beyond a linear model (R's linearity_test(X = X, y = y)).
%   result = bartmachine.linearityTest(X, y) fits BART to the residuals of the least-squares regression of y on X (bartmachine.olsResiduals),
%   and the omnibus permutation test of that model (bartmachine.permutationTest, without 'Columns') says whether the covariates explain them:
%   a small result.PValue says that y is not linear in X.
%
%   Options: 'NumPermutations' (100 by default), 'StopAlpha' ([]: all permutations), 'NumThreads', 'Progress' and those of bartmachine.fit.
%
%   See also bartmachine.permutationTest, bartmachine.olsResiduals.
result = bartmachine.permutationTest(X, bartmachine.olsResiduals(X, y), varargin{:}, 'Classification', false);
end
