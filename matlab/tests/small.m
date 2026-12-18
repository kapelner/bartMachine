function [X, y, options] = small()
%SMALL Data and options of a small fit for the tests
state = 1;
values = zeros(80, 4);
for i = 1:numel(values)
    state = mod(state * 1103515245 + 12345, 2^31);  % exact in doubles
    values(i) = state / 2^31;
end
X = values(:, 1:3);
y = 4 * X(:, 1) + 0.3 * (values(:, 4) - 0.5);
threads = str2double(getenv('BARTMACHINE_THREADS'));  % what scripts/dev/compute_slot.sh allows on a shared machine
if isnan(threads), threads = 2; end
options = {'NumTrees', 10, 'NumBurnIn', 20, 'NumSamples', 40, 'NumChains', 2, 'Seed', 3, 'NumThreads', threads};
end
