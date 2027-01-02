function warnOfUnreliableMeans(r, rows)
% R's warning about means of a model of log(y) that a few extreme draws rule, if the results r have any: always, not only with 'Verbose', true, as in R,
% since such a mean can be wrong by many orders of magnitude
if isfield(r, 'unreliable_means')
    bartmachine.internal.warnText('bartmachine:unreliableMeans', bartmachine.internal.bartmex('unreliable_means_warning', max(r.unreliable_means(:)), rows));
end
end
