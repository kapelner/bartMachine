function [names, structures] = assumptionTests()
% R's names of the tests of the assumptions about the noise, by their numbers (from 0) in the engine's results, and the structure of the rows that a test of
% independence needs ('' for the others): cellstrs
[names, structures] = bartmachine.internal.bartmex('assumption_tests');
names = cellfun(@bartmachine.internal.utf8text, names, 'UniformOutput', false);
some = ~cellfun(@isempty, structures);
structures(some) = cellfun(@bartmachine.internal.utf8text, structures(some), 'UniformOutput', false);
structures(~some) = {''};
end
