function result = linearityTest(X, y, varargin)
%bartmachine.linearityTest Tests whether y depends on X beyond a linear model (R's linearity_test(X = X, y = y)).
%   result = bartmachine.linearityTest(X, y) fits BART to the residuals of the least-squares regression of y on X (bartmachine.olsResiduals),
%   and compares its fit (result.Fit, the pseudo R^2) with those of models of 'NumPermutations' null draws of them (result.PermutedFits), as the
%   omnibus bartmachine.covImportanceTest does: a small result.PValue says that y is not linear in X. A regression only; neither X nor y may have
%   missing values.
%
%   The null draws are sign flips, not permutations: each residual keeps its record and its size, divided by sqrt(1 - h_i) (h_i its leverage), and
%   gets a random sign, and the residuals of the same regression are taken again. If the noise is independent and symmetric about 0, a random sign
%   does not change its distribution whatever its variance, so the test keeps its level under heteroskedastic noise, which permuting did not (the
%   wild bootstrap: Wu 1986, Liu 1988, Mammen 1993; a sign-flip test: Hemerik, Goeman & Finos 2020; leverage scaling: Davidson & Flachaire 2008;
%   re-projection: Freedman & Lane 1983). It is exact for the noise and approximately so for the residuals, the more so the smaller the leverages;
%   strongly skewed noise can still look like non-linearity. In simulations (100 data sets, 19 draws) linear data were rejected at 5% in 5%
%   (n = 100) and 3% (n = 500) of data sets, heteroskedastic linear data in 7% and 8%.
%
%   Options: 'NumPermutations' (100 by default), 'StopAlpha' (as in bartmachine.covImportanceTest; []: all draws), 'NumThreads', 'Progress' and
%   those of bartmachine.bartMachine.
%
%   See also bartmachine.covImportanceTest, bartmachine.olsResiduals.
[columns, numbers, engine, call] = bartmachine.internal.problem(X, y, [varargin, {'Classification', false}], struct('NumPermutations', 100, 'StopAlpha', []));
stopAfter = 0;
if ~isempty(call.StopAlpha)
    if ~(isnumeric(call.StopAlpha) && isreal(call.StopAlpha) && isscalar(call.StopAlpha)), error('bartmachine:type', 'StopAlpha must be one number'); end
    stopAfter = bartmachine.internal.bartmex('stop_after', double(call.StopAlpha), call.NumPermutations);
end
result = bartmachine.internal.bartmex('linearity', columns, numbers, engine, call.NumPermutations, stopAfter);
result.Plot = struct('Kind', 'permutation_test', 'classification', false, 'num_rows', numel(numbers), ...
                     'title', 'bartMachine omnibus test for covariate importance');
end
