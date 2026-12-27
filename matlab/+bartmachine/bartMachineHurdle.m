function model = bartMachineHurdle(X, y, varargin)
%bartmachine.bartMachineHurdle A two-part (hurdle) model (R: bart_machine_hurdle).
%   model = bartmachine.bartMachineHurdle(X, y) fits a probit BART model of whether y is zero and a BART regression of the positive values; y is not negative,
%   with zeros and at least 5 positive values. It returns a bartmachine.WrapperModel of kind 'hurdle'.
%
%   Options: those of bartmachine.bartMachine, 'NumThreads', 'Progress', 'ConfLevel', and 'LogTransform' (the positive part on the log scale; true by default).
%
%   See also bartmachine.WrapperModel.
own = struct('LogTransform', [], 'ConfLevel', []);
[columns, engine, call] = bartmachine.internal.wrapperProblem(X, varargin, own);
w = bartmachine.internal.wrapperOptions(call, struct('LogTransform', 'log_transform', 'ConfLevel', 'conf_level'));
model = bartmachine.WrapperModel(bartmachine.internal.bartmex('wfit_hurdle', columns, double(y(:)), engine, w));
end
