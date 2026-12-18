function [offsets, times, ends] = histories(eventTimes, endTime, n)
% Event histories as the MEX file takes them: a cell with the event times of each subject, and the ends of follow-up
if ~iscell(eventTimes) || numel(eventTimes) ~= n
    bartmachine.internal.fail('EventTimes must be a cell with the times of each row of the data (%d)', n);
end
counts = cellfun(@numel, eventTimes(:));
offsets = [0; cumsum(counts)];
times = cellfun(@(t) double(t(:)), eventTimes(:), 'UniformOutput', false);
times = vertcat(times{:}, zeros(0, 1));
ends = double(endTime(:));
if numel(ends) ~= n, bartmachine.internal.fail('EndTime must have a value per row of the data (%d)', n); end
end
