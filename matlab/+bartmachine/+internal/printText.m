function printText(bytes)
% Prints a text of the MEX file as it is: R's messages, with 'Verbose', true
fprintf('%s', bartmachine.internal.utf8text(bytes));
end
