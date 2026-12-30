classdef BartMachineBuild < handle
    %BARTMACHINEBUILD A model that is being built in the background (R: bartMachine with wait = FALSE).
    %   build = bartmachine.bartMachine(X, y, 'Wait', false, ...) returns one at once, as do bartMachineExtended and bartMachineOrdinal, while threads of the engine, which has a
    %   copy of the data, build the model. It is no model yet: bartMachineWait gives that. Displaying a build shows how far it is, as in R.
    %
    %   BartMachineBuild methods:
    %     bartMachineProgress - how far the model is (R's bart_machine_progress)
    %     bartMachineStop     - ends the build early: the model has the draws that there are (R's bart_machine_stop)
    %     bartMachineWait     - waits for the model and returns it (R's bart_machine_wait)
    %     delete              - gives the build up; the model that bartMachineWait returned stays
    %
    %   The build is given up when its variable is cleared, and ends with the session. It cannot be saved; the model can.
    %
    %   Example:
    %       build = bartmachine.bartMachine(X, y, 'NumSamples', 100000, 'Seed', 1, 'NumChains', 4, 'Wait', false);
    %       p = bartMachineProgress(build);  p.Progress
    %       bartMachineStop(build);             % enough: use the draws that there are
    %       model = bartMachineWait(build);
    %
    %   See also bartmachine.bartMachine, bartmachine.bartMachineExtended, bartmachine.bartMachineOrdinal.
    properties (Hidden, SetAccess = private)
        Id = 0
        Extended
        Classes
        Call
        Model = []
    end

    methods
        function obj = BartMachineBuild(id, extended, classes, call)
            %BARTMACHINEBUILD For the functions of the toolbox: use 'Wait', false of bartmachine.bartMachine and its relatives.
            obj.Id = id;
            obj.Extended = extended;
            obj.Classes = classes;
            obj.Call = call;
        end

        function delete(obj)
            %DELETE Gives the build up, if it still runs. The build cannot be used afterwards.
            if obj.Id ~= 0
                bartmachine.internal.bartmex('kfree', obj.Id);
            end
        end

        function p = bartMachineProgress(obj, varargin)
            %BARTMACHINEPROGRESS How far the model is (R: bart_machine_progress), a struct:
            %   Iterations (what each chain has done, burn-in included), NumIterations (what each will do), NumSamplesCompleted (the draws after the burn-in so far, of all chains),
            %   NumSamples (those asked for), Progress (the share of the iterations that is done), Done (whether nothing runs any more), Stopped (whether bartMachineStop ended the
            %   build), Failed (whether an error did, which bartMachineWait raises), TimeElapsedInMin, and TimeRemainingEstimate (minutes; NaN before the first iteration,
            %   after a stop and when done). BARTMACHINEPROGRESS(build, 'Verbose', true) also prints it, as R does.
            call = bartmachine.internal.ownOptions(varargin, struct('Verbose', false));
            [r, text] = bartmachine.internal.bartmex('kprogress', obj.Id, false);
            if call.Verbose, bartmachine.internal.printText(text); end
            p = struct('Iterations', r.iterations(:)', 'NumIterations', r.num_iterations, 'NumSamplesCompleted', r.num_samples_completed, 'NumSamples', r.num_samples, ...
                'Progress', r.progress, 'Done', r.done ~= 0, 'Stopped', r.stopped ~= 0, 'Failed', r.failed ~= 0, 'TimeElapsedInMin', r.time_elapsed_in_min, ...
                'TimeRemainingEstimate', r.time_remaining_estimate);
        end

        function bartMachineStop(obj, varargin)
            %BARTMACHINESTOP Ends the build early, and returns at once (R: bart_machine_stop).
            %   bartMachineWait then gives the model with the draws that were made after the burn-in, the same number from every chain: the chains behind the furthest one first
            %   catch up with it, and the last ones that are less than half as far are left out. It is the model that a run with its seed, chains and samples gives. A build that has ended stays
            %   as it is. BARTMACHINESTOP(build, 'Verbose', true) prints what R prints.
            call = bartmachine.internal.ownOptions(varargin, struct('Verbose', false));
            text = bartmachine.internal.bartmex('kstop', obj.Id);
            if call.Verbose, bartmachine.internal.printText(text); end
        end

        function model = bartMachineWait(obj)
            %BARTMACHINEWAIT Waits until the model is built and returns it (R: bart_machine_wait), the same one every time.
            %   With a 'Seed' it is the model that 'Wait', true gives. Callbacks run meanwhile. Ctrl+C ends the waiting, not the build. An error if the build failed, or was
            %   stopped before the burn-in was over, as there are no draws then.
            if isempty(obj.Model)
                while true
                    r = bartmachine.internal.bartmex('kprogress', obj.Id, false);
                    if r.done, break, end
                    pause(0.02);
                end
                obj.Model = bartmachine.internal.completeModel(obj.Extended, bartmachine.internal.bartmex('kmodel', obj.Id), obj.Classes, obj.Call);
            end
            model = obj.Model;
        end

        function saveobj(~)
            %SAVEOBJ A build cannot be saved.
            error('bartmachine:invalid', 'a build cannot be saved: the model that bartMachineWait returns can');
        end

        function disp(obj)
            %DISP Shows what R prints of the build: how far it is.
            if ~isscalar(obj)
                fprintf('  %s array of bartmachine.BartMachineBuild\n', mat2str(size(obj)));
                return
            end
            [~, text] = bartmachine.internal.bartmex('kprogress', obj.Id, true);
            bartmachine.internal.printText(text);
        end
    end
end
