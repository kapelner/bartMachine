function warnOfUnreliableMeans(r, rows)
% R's warning about means of a model of log(y) that a few extreme draws rule, if the results r have any
if isfield(r, 'unreliable_means')
    bartmachine.internal.warnText('bartmachine:unreliableMeans', bartmachine.internal.bartmex('unreliable_means_warning', max(r.unreliable_means(:)), rows));
end
end
