function model = bartMachineRecurrent(X, eventTimes, endTime, varargin)
%bartmachine.bartMachineRecurrent Recurrent events (Sparapani et al. 2020; R: bart_machine_recurrent).
%   model = bartmachine.bartMachineRecurrent(X, eventTimes, endTime) models an event at each time of a grid given the covariates, the time, the number of
%   earlier events and the time since the last. eventTimes is a cell with the event times of each row (increasing, possibly none), endTime the ends
%   of follow-up. It returns a bartmachine.WrapperModel of kind 'recurrent'.
%
%   Options: those of bartmachine.bartMachine, 'NumThreads', 'Progress', 'Wait', 'NumTimePoints', 'ConfLevel', and 'AddedWeights' (with CovPriorVec, the weights of
%   time, num_previous and time_since).
%
%   See also bartmachine.WrapperModel.
own = struct('NumTimePoints', [], 'ConfLevel', [], 'AddedWeights', [], 'Wait', true);
[columns, engine, call] = bartmachine.internal.wrapperProblem(X, varargin, own, {'time', 'num_previous', 'time_since'});
w = bartmachine.internal.wrapperOptions(call, struct('NumTimePoints', 'num_time_points', 'ConfLevel', 'conf_level', 'AddedWeights', 'added_weights'));
n = 0;
if ~isempty(columns), n = numel(columns{1}{2}); end
[offsets, times, ends] = bartmachine.internal.histories(eventTimes, endTime, n);
model = bartmachine.internal.newModel('wfit_recurrent', @(id) bartmachine.WrapperModel(id), call, columns, offsets, times, ends, engine, w);
end
