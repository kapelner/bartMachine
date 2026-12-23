function illustrate(model, verbose)
% 'PrintTreeIllustrations', true: the trees of a bartmachine.BartModel that was just built, a PNG file per posterior sample in the current folder
if verbose, bartmachine.internal.printText(bartmachine.internal.bartmex('tree_illustrations_message', model.Id)); end
for g = 1:model.NumSamples
    bartmachine.internal.writeBytes(sprintf('BART_sample_%05d.png', g), bartmachine.internal.bartmex('tree_illustration', model.Id, g));
end
end
