function model = bartMachineCompetingRisks(X, time, event, varargin)
%bartmachine.bartMachineCompetingRisks Competing risks (R: bart_machine_competing_risks).
%   model = bartmachine.bartMachineCompetingRisks(X, time, event) is as bartmachine.bartMachineSurvival, with event 0 for censored and 1, ..., C for the type of event
%   (each must occur, C at least 2): a model per type. It returns a bartmachine.WrapperModel of kind 'competing_risks'. Options as bartMachineSurvival.
%
%   See also bartmachine.bartMachineSurvival, bartmachine.WrapperModel.
own = struct('NumTimePoints', [], 'ConfLevel', [], 'AddedWeights', [], 'Wait', true);
[columns, engine, call] = bartmachine.internal.wrapperProblem(X, varargin, own, {'time'});
w = bartmachine.internal.wrapperOptions(call, struct('NumTimePoints', 'num_time_points', 'ConfLevel', 'conf_level', 'AddedWeights', 'added_weights'));
event = double(event(:));
if max([0; event]) < 2
    bartmachine.internal.fail('competing risks need at least two types of event (codes 1 and 2): for one, use bartmachine.bartMachineSurvival');
end
model = bartmachine.internal.newModel('wfit_events', @(id) bartmachine.WrapperModel(id), call, columns, double(time(:)), event, engine, w);
end
