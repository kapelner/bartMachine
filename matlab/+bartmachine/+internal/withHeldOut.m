function s = withHeldOut(s, e)
% The text of a summary, or the list of it, with the held-out errors e of heldOut ([]: as it is)
if isempty(e), return, end
if ischar(s)
    s = bartmachine.internal.utf8text(bartmachine.internal.bartmex('summary_with_held_out', s, e));
else
    for name = fieldnames(e)', s.(name{1}) = e.(name{1}); end
end
end
