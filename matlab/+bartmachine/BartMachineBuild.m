classdef BartMachineBuild < handle
    %BARTMACHINEBUILD A model that is being built in the background (R: bartMachine with wait = FALSE).
    %   build = bartmachine.bartMachine(X, y, 'Wait', false, ...) returns one at once, as do bartMachineCV and the other functions that build a model, while threads of the engine,
    %   which has a copy of the data, build the model. It is no model yet: bartMachineWait gives that. Displaying a build shows how far it is, as in R.
    %
    %   BartMachineBuild methods:
    %     bartMachineProgress - how far the model is (R's bart_machine_progress)
    %     bartMachineWatch    - plots the draws of the chains until the build has ended (R's bart_machine_watch)
    %     bartMachineStop     - ends the build early: the model has the draws that there are (R's bart_machine_stop)
    %     bartMachineWait     - waits for the model and returns it (R's bart_machine_wait)
    %     delete              - gives the build up; the model that bartMachineWait returned stays
    %
    %   The build is given up when its variable is cleared, and ends with the session. It cannot be saved; the model can.
    %
    %   Example:
    %       build = bartmachine.bartMachine(X, y, 'NumSamples', 100000, 'Seed', 1, 'NumChains', 4, 'Wait', false);
    %       p = bartMachineProgress(build);  p.Progress
    %       bartMachineWatch(build, 'TimeDelayInSeconds', 1);
    %       bartMachineStop(build);             % enough: use the draws that there are
    %       model = bartMachineWait(build);
    %
    %   See also bartmachine.bartMachine, bartmachine.bartMachineExtended, bartmachine.bartMachineOrdinal.
    properties (Hidden, SetAccess = private)
        Id = 0
        Complete      % makes what bartMachineWait returns: of the number of the model, whether it is an ExtendedModel and, of a cross-validation, the results of the engine
        Results = {}  % what bartMachineWait returns, once it has
    end

    methods
        function obj = BartMachineBuild(id, complete)
            %BARTMACHINEBUILD For the functions of the toolbox: use 'Wait', false of bartmachine.bartMachine and its relatives.
            obj.Id = id;
            obj.Complete = complete;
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
            %   after a stop and when done). BARTMACHINEPROGRESS(build, 'Verbose', true) also prints it, as R does. And
            %     Models          the names of the models, if several belong together (propensity scores and outcome, the types of event, the parts of a hurdle model, the binary
            %                     models of the sequential multiclass method), else []. Iterations then has a row per chain and a column per model, NumIterations an element per model,
            %                     NumSamplesCompleted counts the draws that all of them have (for causal effects those of the outcome), and Progress is about the share of all the work
            %     CrossValidated  of bartMachineCV, about the share of the cross-validation that is done (NaN for the others). Iterations and NumSamplesCompleted are those of the model after it
            %     Convergence     of the draws after the burn-in so far, the same number from every chain, a struct: Diagnostics (a table in MATLAB and a struct of columns in Octave:
            %                     quantity, rhat, ess_bulk, ess_tail; of 'f(x)', the largest R-hat and the smallest effective sizes of NumRows training rows, and, if the model has
            %                     a single one, of 'sigma^2'), NumRows, NumChains, NumDrawsPerChain, Every (if more than 1, only 1 of every so many draws was used) and Reason (why
            %                     there are no numbers, '' if there are). [] for the kinds of model that do not have it
            %     SamplingError   that of the mean prediction, as a share of the variance of y; NaN if it is not known. It falls as chains or draws are added and is no sign of convergence
            %   The last two are for the models of bartMachine (up to two classes), bartMachineExtended and bartMachineOrdinal (which has no SamplingError). They can take a second or two
            %   when there are many draws: BARTMACHINEPROGRESS(build, 'Convergence', false) leaves them out. They only inform: a small R-hat does not prove convergence, and stopping
            %   when it looks good makes it too optimistic.
            call = bartmachine.internal.ownOptions(varargin, struct('Verbose', false, 'Convergence', true));
            [r, text] = bartmachine.internal.bartmex('kprogress', obj.Id, false, call.Convergence);
            if call.Verbose, bartmachine.internal.printText(text); end
            p = bartmachine.internal.buildProgress(r);
        end

        function p = bartMachineWatch(obj, varargin)
            %BARTMACHINEWATCH Plots the draws so far, and renews the plot until the build has ended (R: bart_machine_watch).
            %   BARTMACHINEWATCH(build) draws sigma^2, or the number of leaves of a model without a single one, of every chain by iteration, with a gray line at the end of the burn-in and
            %   the convergence so far as subtitle, always into the same figure window. Ctrl+C ends the watching, not the build, and watching does not change the model.
            %   p = BARTMACHINEWATCH(...) is what bartMachineProgress returned at the last plot, with one more field: Draws, a table in MATLAB and a struct of columns in Octave: chain,
            %   iteration (0 is the start), sigsq (if the model has a single sigma^2) and num_leaves (of all trees), a row for every iteration of every chain, burn-in included.
            %
            %   Options:
            %     'TimeDelayInSeconds'  the time between two plots, at least 0.1 (5)
            %     'Once'                true plots once and returns, as R's bart_machine_watch(build, NULL) (false)
            %     'Verbose'             true also prints the progress every time, as R does (false)
            %
            %   For the models of bartMachine (up to two classes), bartMachineExtended and bartMachineOrdinal; an error for the others, which do not show their draws while they are built.
            call = bartmachine.internal.ownOptions(varargin, struct('TimeDelayInSeconds', 5, 'Once', false, 'Verbose', false));
            delay = call.TimeDelayInSeconds;
            if ~(isnumeric(delay) && isscalar(delay) && delay >= 0.1 && isfinite(delay))
                bartmachine.internal.fail('TimeDelayInSeconds must be a number of at least 0.1; ''Once'', true plots once');
            end
            fig = [];
            while true
                [r, text, json] = bartmachine.internal.bartmex('kwatch', obj.Id);
                if call.Verbose, bartmachine.internal.printText(text); end
                if ~isempty(json)  % else no chain has begun
                    fig = bartmachine.internal.drawFigure({bartmachine.internal.utf8text(json)}, 1, fig);
                    drawnow();
                end
                p = bartmachine.internal.buildProgress(r);
                if p.Done || call.Once, break, end
                start = tic;
                while toc(start) < delay
                    pause(min(0.05, max(0.001, delay - toc(start))));  % the window and callbacks react meanwhile
                    now = bartmachine.internal.bartmex('kprogress', obj.Id, false, false);
                    if now.done, break, end
                end
            end
            draws = struct('chain', r.draws_chain(:), 'iteration', r.draws_iteration(:));
            if isfield(r, 'draws_sigsq'), draws.sigsq = r.draws_sigsq(:); end
            draws.num_leaves = r.draws_num_leaves(:);
            p.Draws = bartmachine.internal.asTable(draws);
        end

        function bartMachineStop(obj, varargin)
            %BARTMACHINESTOP Ends the build early, and returns at once (R: bart_machine_stop).
            %   bartMachineWait then gives the model with the draws that were made after the burn-in, the same number from every chain: the chains behind the furthest one first
            %   catch up with it, and the last ones that are less than half as far are left out. It is the model that a run with its seed, chains and samples gives. A build that has ended stays
            %   as it is. BARTMACHINESTOP(build, 'Verbose', true) prints what R prints.
            %   The forests of all classes, of all types of event and of both parts of a hurdle model have the same draws after a stop. Causal effects need the propensity scores, and the
            %   model of a cross-validation the best setting: a stop before these are complete leaves no model, and one after them only shortens the outcome model, or the last model.
            call = bartmachine.internal.ownOptions(varargin, struct('Verbose', false));
            text = bartmachine.internal.bartmex('kstop', obj.Id);
            if call.Verbose, bartmachine.internal.printText(text); end
        end

        function varargout = bartMachineWait(obj)
            %BARTMACHINEWAIT Waits until the model is built and returns it (R: bart_machine_wait), the same one every time.
            %   model = BARTMACHINEWAIT(build) is what the function that started the build returns with 'Wait', true; for bartMachineCV there is a second output,
            %   [model, cv] = BARTMACHINEWAIT(build).
            %   With a 'Seed' it is the model that 'Wait', true gives. Callbacks run meanwhile. Ctrl+C ends the waiting, not the build. An error if the build failed, or was
            %   stopped before there was a model: before the burn-in was over, while propensity scores were estimated or during a cross-validation.
            if isempty(obj.Results)
                while true
                    r = bartmachine.internal.bartmex('kprogress', obj.Id, false, false);
                    if r.done, break, end
                    pause(0.02);
                end
                [id, kind, stats] = bartmachine.internal.bartmex('kmodel', obj.Id);
                complete = obj.Complete;
                if isempty(fieldnames(stats))
                    made = {complete(id, kind == 1)};
                else
                    [model, cv] = complete(id, kind == 1, stats);
                    made = {model, cv};
                end
                if isempty(obj.Results), obj.Results = made; end  % a callback may have been first
                obj.Complete = [];  % and the data that it holds
            end
            results = obj.Results;
            if nargout > numel(results), bartmachine.internal.fail('only the build of bartMachineCV has a second output'); end
            varargout = results(1:max(nargout, 1));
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
            [~, text] = bartmachine.internal.bartmex('kprogress', obj.Id, true, true);
            bartmachine.internal.printText(text);
        end
    end
end
