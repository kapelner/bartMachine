function check = checkOf(r, withStructure)
% The result of a check of the assumptions about the noise: Table, a row per test (a table in MATLAB, a struct of columns in Octave), Residuals and Fitted
[names, structures] = bartmachine.internal.assumptionTests();
codes = r.test(:) + 1;
columns = struct('test', {reshape(names(codes), [], 1)});
if withStructure, columns.structure = reshape(structures(codes), [], 1); end
columns.statistic = r.statistic(:);
if isfield(r, 'df'), columns.df = r.df(:); end
columns.p_value = r.p_value(:);
columns.n = r.n(:);
check = struct('Table', {bartmachine.internal.asTable(columns)}, 'Residuals', r.residuals(:));
if isfield(r, 'fitted'), check.Fitted = r.fitted(:); end
end
