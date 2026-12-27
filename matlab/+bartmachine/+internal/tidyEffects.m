function t = tidyEffects(s, confLevel)
% R's tidy() of the average effects, from the summary s of a causal model or a causal forest
ate = s.ate_draws;
if isfield(s, 'averaged_ate_draws'), ate = s.averaged_ate_draws; end  % a forest: without the units that ExcludeFlagged leaves out
draws = [ate(:), s.att_draws(:), s.atc_draws(:)]';
e = bartmachine.internal.bartmex('summarize_draws', draws, double(confLevel));
t = bartmachine.internal.asTable(struct('term', {{'ATE'; 'ATT'; 'ATC'}}, 'estimate', e(:, 1), 'std_error', e(:, 2), 'conf_low', e(:, 3), ...
                                        'conf_high', e(:, 4), 'n', s.num_averaged(:)));
end
