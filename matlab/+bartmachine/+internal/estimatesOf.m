function e = estimatesOf(s)
% R's $estimates of the summary of a causal model: the average effects as a struct of columns (a table in MATLAB)
e = bartmachine.internal.asTable(struct('estimand', {{'ATE'; 'ATT'; 'ATC'}}, 'estimate', s.estimates(:, 1), 'sd', s.estimates(:, 2), ...
                                        'lower', s.estimates(:, 3), 'upper', s.estimates(:, 4), 'n', s.num_averaged(:)));
end
