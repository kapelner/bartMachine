function out = shares(share)
%SHARES A progress function that keeps what it gets: shares('reset'), shares(x) (returns true), shares('get')
persistent seen
if ischar(share)
    if strcmp(share, 'reset'), seen = []; end
    out = seen;
    return
end
seen(end + 1) = share;
out = true;
end
