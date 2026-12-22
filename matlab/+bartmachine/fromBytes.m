function model = fromBytes(bytes, varargin)
%bartmachine.fromBytes A model from the bytes of a model file, of any kind.
%   model = bartmachine.fromBytes(bytes) takes a uint8 array and returns a bartmachine.BartMachine for a regression or classification (version 1 or 2
%   of the format), a bartmachine.MulticlassModel for three or more classes, or a bartmachine.WrapperModel for the models built on the fits (causal,
%   survival, competing risks, recurrent, hurdle). bartmachine.fromBytes(bytes, 'Classes', {'no', 'yes'}) also gives the two labels of a
%   classification, the one whose probability is predicted last: the bytes do not hold them.
%
%   See also bartmachine.load, bartmachine.BartMachine.
bartmachine.internal.needMex();
call = bartmachine.internal.ownOptions(varargin, struct('Classes', []));
if ~isa(bytes, 'uint8'), error('bartmachine:type', 'the bytes of a model must be uint8'); end
kind = bartmachine.internal.bartmex('kind_of', bytes(:)');
if kind >= 20
    if ~isempty(call.Classes), bartmachine.internal.fail('a multiclass model holds the labels of its classes'); end
    id = bartmachine.internal.bartmex('mdeserialize', bytes(:)');
    make = @() bartmachine.MulticlassModel(id);
    free = 'mfree';
elseif kind >= 10
    if ~isempty(call.Classes), bartmachine.internal.fail('only a classification has classes'); end
    id = bartmachine.internal.bartmex('wdeserialize', bytes(:)');
    make = @() bartmachine.WrapperModel(id);
    free = 'wfree';
else
    id = bartmachine.internal.bartmex('deserialize', bytes(:)');
    make = @() bartmachine.BartMachine(id, call.Classes);
    free = 'free';
end
try
    model = make();
catch problem
    bartmachine.internal.bartmex(free, id);
    rethrow(problem);
end
end
