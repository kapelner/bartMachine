function model = completeModel(extended, id, classes, call)
% The model of a number that the MEX file gave for a new model, with its trees drawn if 'PrintTreeIllustrations' asks for it. extended: whether it is a bartmachine.ExtendedModel
if extended
    model = bartmachine.ExtendedModel(id, classes);
    if call.PrintTreeIllustrations, bartmachine.internal.illustrate(treeModel(model), call.Verbose); end
else
    model = bartmachine.BartModel(id, classes);
    if call.PrintTreeIllustrations, bartmachine.internal.illustrate(model, call.Verbose); end
end
end
