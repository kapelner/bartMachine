classdef WrapperModel < bartmachine.CheckedModel
    %bartmachine.WrapperModel A model built on the existing fits: causal effects, survival, competing risks, recurrent events, a hurdle model or counts.
    %   Made by bartmachine.bartMachineCausal, bartMachineSurvival, bartMachineCompetingRisks, bartMachineRecurrent, bartMachineHurdle, bartMachineCount, bartmachine.bartMachineLoad and bartmachine.fromBytes (R:
    %   bart_machine_causal, bart_machine_survival, bart_machine_competing_risks, bart_machine_recurrent, bart_machine_hurdle, bart_machine_count). The engine computes
    %   everything; files are version 3 of the model file, which R's bart_machine_save writes and bart_machine_load reads. Results are structs with
    %   a field per name of the engine (R's names): a vector is a column, a matrix a matrix. A model is a handle; DELETE gives its memory back.
    %
    %   WrapperModel properties:
    %     Kind        - 'causal', 'survival', 'competing_risks', 'recurrent', 'hurdle' or 'count'
    %     Columns     - the columns of the covariates: Name and, for a factor, Levels
    %     Features    - the features of the covariates
    %     Roles       - the forests by role (outcome, propensity; event_1, ...; intensity; zero, positive)
    %     NumTrees    - the trees of each forest, in the order of Roles
    %     NumSamples  - the posterior draws of each forest
    %     ConfLevel   - of the intervals at fitting time (R's conf_level), the default of the predictions
    %
    %   WrapperModel methods:
    %     predict                  - the results of the kind at new rows (see its help)
    %     bartMachineHazardRatio   - survival and competing risks: the ratio of average hazards of two sets of rows
    %     estimates                - causal: R's $estimates (ATE, ATT, ATC)
    %     summaryValues            - what the file holds besides the forests
    %     summary                  - R's print() text of the model (disp shows it)
    %     fitResults               - what only fitting gives (empty after loading)
    %     checkCalibration, logPredictiveDensity, ... - R's checks of a fitted model, for the models that they take: help bartmachine.CheckedModel
    %     toBytes, bartMachineSave - the model for a file, which R and every language read
    %
    %   See also bartmachine.bartMachineCausal, bartmachine.bartMachineSurvival, bartmachine.bartMachineLoad.

    properties (SetAccess = private)
        Kind
        Columns
        Features
        Roles
        NumTrees
        NumSamples
        UseMissingData
        ConfLevel
    end
    properties (Hidden, SetAccess = private)
        Id = 0
        Info
    end

    methods
        function obj = WrapperModel(id)
            %WRAPPERMODEL For the functions of the toolbox: use the fit functions, bartmachine.bartMachineLoad or bartmachine.fromBytes.
            info = bartmachine.internal.bartmex('winfo', id);
            obj.Id = id;
            info.column_names = bartmachine.internal.utf8text(info.column_names);
            obj.Info = info;
            obj.Kind = bartmachine.internal.utf8text(info.kind_name);
            obj.Features = bartmachine.internal.utf8text(info.features);
            obj.Roles = bartmachine.internal.utf8text(info.roles);
            obj.NumTrees = info.num_trees;
            obj.NumSamples = info.num_samples;
            obj.UseMissingData = info.use_missing_data;
            levels = cellfun(@bartmachine.internal.utf8text, info.column_levels, 'UniformOutput', false);
            obj.Columns = struct('Name', info.column_names, 'Levels', levels);
            s = bartmachine.internal.bartmex('wsummary', id);
            obj.ConfLevel = s.conf_level;
        end

        function delete(obj)
            %DELETE Gives the memory of the model back. The model cannot be used afterwards.
            if obj.Id ~= 0
                bartmachine.internal.bartmex('wfree', obj.Id);
            end
        end

        function s = summaryValues(obj)
            %SUMMARYVALUES What the file holds besides the forests: what R's print and $estimates show (estimates, the grid of times, counts, settings).
            %   Counts: base_rate (the overall rate), prior_sd (as used), dispersion (the draws of kappa, none for Poisson) and, negative binomial, dispersion_mean,
            %   dispersion_lower, dispersion_upper; negative_binomial is 1 for that family and 0 for Poisson.
            s = bartmachine.internal.bartmex('wsummary', obj.Id);
        end

        function text = summary(obj)
            %SUMMARY R's print() of the model (and summary() of a causal one), line for line: a char array. disp(model), and typing the model's
            %   name, show it.
            text = bartmachine.internal.utf8text(bartmachine.internal.bartmex('wsummary_text', obj.Id));
        end

        function r = fitResults(obj)
            %FITRESULTS What only fitting gives, at the rows of the training data (empty after loading). Causal: cate_draws, cate_mean, cate_sd,
            %   cate_lower, cate_upper, mu_0, mu_1, sd_0, sd_1, sd_factual, sd_counterfactual, flagged, propensity. Survival and recurrent: the
            %   person-time records record_subject (the training row, from 1), record_time (the position in the grid of times, from 1), record_y
            %   and, for recurrent events, record_num_previous, record_time_since. Negative binomial counts: dispersion_trace, kappa in every iteration of every chain.
            r = bartmachine.WrapperModel.subjectsFromOne(bartmachine.internal.bartmex('wfit_results', obj.Id));
        end

        function e = estimates(obj)
            %ESTIMATES Causal: R's $estimates, a struct with estimand (ATE, ATT, ATC), estimate, sd, lower, upper and n (a table in MATLAB).
            obj.need({'causal'}, 'estimates');
            e = bartmachine.internal.estimatesOf(obj.summaryValues());
        end

        function t = tidy(obj, varargin)
            %TIDY Causal: R's tidy(), the estimates under the names of broom (their dots are underscores): term, estimate, std_error, conf_low, conf_high and
            %   n (a table in MATLAB). 'ConfLevel' is that of the intervals, by default the model's.
            obj.need({'causal'}, 'tidy');
            call = bartmachine.internal.ownOptions(varargin, struct('ConfLevel', []));
            t = bartmachine.internal.tidyEffects(obj.summaryValues(), obj.confLevel(call));
        end

        function data = augment(obj, X, treatment)
            %AUGMENT Causal: R's augment(), the training data X and treatment, which the model does not keep, with its results at each row.
            %   The columns of X, then treatment, fitted (the mean of the unit's own arm), mu_0, mu_1, cate, cate_sd, cate_lower, cate_upper and
            %   flagged (no overlap); R writes these with a dot before them. A table in MATLAB, in Octave a struct of columns. An error for a loaded model.
            obj.need({'causal'}, 'augment');
            data = bartmachine.internal.augmentEffects(obj.fitResults(), X, treatment);
        end

        function r = predict(obj, X, varargin)
            %PREDICT The results of the model's kind at the rows of X. 'ConfLevel': of the intervals (by default the model's); 'NumThreads';
            %   'Verbose', true warns of columns and levels that the training data did not have, which are ignored, as R does.
            %   causal:   r = predict(model, X, 'NewPropensity', scores) with the scores of the rows if the model was given scores: cate_draws (rows x
            %             draws), cate_mean, cate_sd, cate_lower, cate_upper, mu_0, mu_1, sd_0, sd_1
            %   survival, competing_risks: r = predict(model, X, 'RmstHorizon', tau): times; survival_mean, survival_lower, survival_upper (times x rows);
            %             incidence_mean, _lower, _upper (times x rows * events, competing risks); rmst, median (rows x draws); median_estimate,
            %             median_lower, median_upper (Inf where a curve stays above 1/2); average_survival, average_incidence, average_hazard;
            %             rmst_mean, rmst_sd, rmst_lower, rmst_upper, average_rmst_mean, _sd, _lower, _upper, rmst_horizon, average_survival_mean,
            %             _lower, _upper and, for competing risks, average_incidence_mean, _lower, _upper
            %   recurrent: r = predict(model, X, eventTimes, endTime): per record record_subject (the row of X, from 1), record_time (from 1),
            %             record_y, record_num_previous,
            %             record_time_since, intensity_mean, _sd, _lower, _upper, cumulative_mean, _lower, _upper; per subject expected_draws,
            %             expected_mean, _sd, _lower, _upper
            %   hurdle:   r = predict(model, X, 'Seed', s, 'KeepDraws', true): mean, sd, lower, upper of E(y | x); pi_lower, pi_upper; prob_zero;
            %             positive_mean; with KeepDraws mean_draws, predictive_draws
            %   count:    r = predict(model, X, 'Exposure', e, 'KeepDraws', true): mean, sd, lower, upper of the expected count; pi_lower, pi_upper, the prediction
            %             interval of a new count (of its exact predictive distribution; whole numbers, so it covers at least ConfLevel); prob_zero; with KeepDraws
            %             mean_draws. Exposure: a positive number per row, or one for all; by default 1, so that the expected count is the rate
            switch obj.Kind
                case 'causal'
                    call = bartmachine.internal.ownOptions(varargin, struct('NewPropensity', [], 'ConfLevel', [], 'NumThreads', [], 'Verbose', false));
                    data = bartmachine.internal.newData(obj.Id, X, obj.Info, call.Verbose);
                    r = bartmachine.internal.bartmex('wcausal', obj.Id, data, call.NumThreads, double(call.NewPropensity(:)), obj.confLevel(call));
                case {'survival', 'competing_risks'}
                    call = bartmachine.internal.ownOptions(varargin, struct('RmstHorizon', [], 'ConfLevel', [], 'NumThreads', [], 'Verbose', false));
                    data = bartmachine.internal.newData(obj.Id, X, obj.Info, call.Verbose);
                    horizon = NaN;
                    if ~isempty(call.RmstHorizon), horizon = double(call.RmstHorizon); end
                    r = bartmachine.internal.bartmex('wcurves', obj.Id, data, call.NumThreads, horizon, obj.confLevel(call));
                case 'recurrent'
                    if numel(varargin) < 2, bartmachine.internal.fail('a recurrent model predicts with the event times and the ends of follow-up of the rows'); end
                    call = bartmachine.internal.ownOptions(varargin(3:end), struct('ConfLevel', [], 'NumThreads', [], 'Verbose', false));
                    data = bartmachine.internal.newData(obj.Id, X, obj.Info, call.Verbose);
                    [offsets, times, ends] = bartmachine.internal.histories(varargin{1}, varargin{2}, numel(data{1}{2}));
                    r = bartmachine.WrapperModel.subjectsFromOne(bartmachine.internal.bartmex('wrecurrent', obj.Id, data, call.NumThreads, offsets, ...
                                                                                            times, ends, obj.confLevel(call)));
                case 'count'
                    call = bartmachine.internal.ownOptions(varargin, struct('Exposure', [], 'KeepDraws', false, 'ConfLevel', [], 'NumThreads', [], 'Verbose', false));
                    data = bartmachine.internal.newData(obj.Id, X, obj.Info, call.Verbose);
                    exposure = double(call.Exposure(:));
                    if isscalar(exposure), exposure = repmat(exposure, numel(data{1}{2}), 1); end
                    r = bartmachine.internal.bartmex('wcount', obj.Id, data, call.NumThreads, exposure, obj.confLevel(call), double(call.KeepDraws));
                otherwise
                    call = bartmachine.internal.ownOptions(varargin, struct('Seed', [], 'KeepDraws', false, 'ConfLevel', [], 'NumThreads', [], 'Verbose', false));
                    data = bartmachine.internal.newData(obj.Id, X, obj.Info, call.Verbose);
                    r = bartmachine.internal.bartmex('whurdle', obj.Id, data, call.NumThreads, obj.confLevel(call), double(call.Seed), double(call.KeepDraws));
            end
        end

        function r = bartMachineHazardRatio(obj, X1, X0, varargin)
            %BARTMACHINEHAZARDRATIO Survival and competing risks: the ratio of the average hazard of the type of event 'Event' (1 by default) over the rows of
            %   X1 to that over X0, at each time of the grid and, last, over the grid (R: bart_machine_hazard_ratio): mean, median, lower, upper.
            obj.need({'survival', 'competing_risks'}, 'bartMachineHazardRatio');
            call = bartmachine.internal.ownOptions(varargin, struct('Event', 1, 'ConfLevel', [], 'NumThreads', [], 'Verbose', false));
            r = bartmachine.internal.bartmex('whazard', obj.Id, bartmachine.internal.newData(obj.Id, X1, obj.Info, call.Verbose), call.NumThreads, ...
                                             bartmachine.internal.newData(obj.Id, X0, obj.Info, call.Verbose), double(call.Event), obj.confLevel(call));
        end

        function bytes = toBytes(obj)
            %TOBYTES The model as a file of version 3 of the engine's format: a uint8 row.
            bytes = bartmachine.internal.bartmex('wserialize', obj.Id);
        end

        function bartMachineSave(obj, path)
            %BARTMACHINESAVE Writes toBytes(model) to a file.
            file = fopen(path, 'w');
            if file < 0, error('bartmachine:file', 'cannot write %s', path); end
            fwrite(file, obj.toBytes(), 'uint8');
            fclose(file);
        end

        function s = saveobj(obj)
            s = struct('Bytes', obj.toBytes());
        end

        function disp(obj)
            %DISP Shows R's print() of the model.
            if ~isscalar(obj)
                fprintf('  %s array of bartmachine.WrapperModel models\n', mat2str(size(obj)));
                return
            end
            fprintf('%s', obj.summary());
        end
    end

    methods (Static)
        function obj = loadobj(s)
            obj = bartmachine.fromBytes(s.Bytes);
        end
    end

    methods (Access = private)
        function c = confLevel(obj, call)
            c = call.ConfLevel;
            if isempty(c), c = obj.ConfLevel; end
        end

        function need(obj, kinds, what)
            if ~any(strcmp(obj.Kind, kinds)), bartmachine.internal.fail('%s is for %s models, and this one is %s', what, strjoin(kinds, ' and '), obj.Kind); end
        end
    end

    methods (Static, Access = private)
        function r = subjectsFromOne(r)
            % the engine numbers the subjects of the person-time records from 0, MATLAB from 1 (record_time is already from 1)
            if isfield(r, 'record_subject'), r.record_subject = r.record_subject + 1; end
        end
    end
end
