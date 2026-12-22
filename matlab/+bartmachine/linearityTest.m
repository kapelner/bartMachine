function result = linearityTest(X, y, varargin)
%bartmachine.linearityTest Tests whether y depends on X beyond a linear model (R's linearity_test(X = X, y = y)).
%   result = bartmachine.linearityTest(X, y) fits BART to the residuals of the least-squares regression of y on X (bartmachine.olsResiduals),
%   and the omnibus permutation test of that model (bartmachine.permutationTest, without 'Columns') says whether the covariates explain them:
%   a small result.PValue says that y is not linear in X.
%
%   Permuting assumes that the residuals are exchangeable, which unequal variances break, so the test takes heteroskedasticity for non-linearity. In
%   bartMachine's calibration study (calibration/inference/linearity_study.R: 200 data sets per cell, 100 permutations, 50 trees), a response linear
%   in its mean whose noise sd rises from 0.5 to 1.5 along one predictor was rejected at n = 500 in 10.5% of the data sets at the 5% level and 17%
%   at the 10% level, about twice the promised rate (1% and 2.5% at n = 100). A rejection therefore says that the residuals are not exchangeable
%   noise (non-linearity or heteroskedasticity), not necessarily that the mean is non-linear: check the residuals' spread, e.g. plotted against the
%   fitted values, before concluding. With homoskedastic linear data the test is conservative (at most 4.5% rejected at the 5% level, 0 to 1.5% at
%   n = 100), which costs it power against small departures, especially with few records.
%
%   Options: 'NumPermutations' (100 by default), 'StopAlpha' ([]: all permutations), 'NumThreads', 'Progress' and those of bartmachine.fit.
%
%   See also bartmachine.permutationTest, bartmachine.olsResiduals.
result = bartmachine.permutationTest(X, bartmachine.olsResiduals(X, y), varargin{:}, 'Classification', false);
end
