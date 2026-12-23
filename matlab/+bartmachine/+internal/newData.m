function columns = newData(id, X, info, verbose)
% New data for the model with the number id as the MEX file takes them (toColumns). With verbose, R's warning about the columns and the levels of
% factors that the training data did not have, which predictions ignore. info: the columns of the model, or [] where the engine picks them by name.
columns = bartmachine.internal.toColumns(X, info);
if ~verbose, return, end
all = columns;
if ~(isnumeric(X) || islogical(X) || isempty(info))
    [given, names] = bartmachine.internal.toColumns(X, []);
    all = [columns, given(~ismember(names, info.column_names))];
end
bartmachine.internal.warnText('bartmachine:newData', bartmachine.internal.bartmex('new_data_warning', id, all));
end
