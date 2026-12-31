function model = bartMachineSurvival(X, time, event, varargin)
%bartmachine.bartMachineSurvival A discrete-time survival model (Sparapani et al. 2016; R: bart_machine_survival).
%   model = bartmachine.bartMachineSurvival(X, time, event) models an event at each time of a grid given the covariates and the time; time is positive and
%   event 1 for an event, 0 for censored. It returns a bartmachine.WrapperModel of kind 'survival'.
%
%   Options: those of bartmachine.bartMachine, 'NumThreads', 'Progress', 'Wait', and
%     'NumTimePoints'  the grid has so many quantiles of the times; by default every distinct time
%     'ConfLevel'      of the intervals at fitting time (0.95)
%     'AddedWeights'   with CovPriorVec, the weight of the column time
%
%   See also bartmachine.bartMachineCompetingRisks, bartmachine.WrapperModel.
model = fitEvents(X, time, event, varargin, false);
end

function model = fitEvents(X, time, event, arguments, competing)
own = struct('NumTimePoints', [], 'ConfLevel', [], 'AddedWeights', [], 'Wait', true);
[columns, engine, call] = bartmachine.internal.wrapperProblem(X, arguments, own, {'time'});
w = bartmachine.internal.wrapperOptions(call, struct('NumTimePoints', 'num_time_points', 'ConfLevel', 'conf_level', 'AddedWeights', 'added_weights'));
event = double(event(:));
if ~competing && ~all(event == 0 | event == 1)
    bartmachine.internal.fail('event must be 0 (censored) or 1: for more types of event, use bartmachine.bartMachineCompetingRisks');
end
if competing && max([0; event]) < 2
    bartmachine.internal.fail('competing risks need at least two types of event (codes 1 and 2): for one, use bartmachine.bartMachineSurvival');
end
model = bartmachine.internal.newModel('wfit_events', @(id) bartmachine.WrapperModel(id), call, columns, double(time(:)), event, engine, w);
end
