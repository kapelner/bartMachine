classdef BcfModel < bartmachine.CheckedModel
    %bartmachine.BcfModel A Bayesian causal forest (Hahn, Murray and Carvalho 2020; R: bart_machine_bcf): y = mu(x, propensity) + b(x) treatment + noise.
    %   Made by bartmachine.bartMachineBcf, bartmachine.bartMachineLoad and bartmachine.fromBytes. New data are as for bartmachine.BartModel. A model is a handle; DELETE
    %   gives its memory back.
    %
    %   BcfModel properties:
    %     Kind                - 'bcf'
    %     Columns             - the columns of the covariates: Name and, for a factor, Levels
    %     NumTrees, NumEffectTrees - the trees of mu and of the effect b
    %     NumSamples          - the number of posterior draws
    %     EstimatedPropensity - false if the model was given its propensity scores: bcfEffects then needs those of the new rows
    %
    %   BcfModel methods:
    %     bcfEffects               - the effects at new rows (R's bcf_effects)
    %     estimates                - the average effects ATE, ATT and ATC (not after loading)
    %     summaryValues            - num_units, num_treated, ate_draws, ...
    %     summary                  - R's print() text of the model (disp shows it)
    %     fitResults               - the effects at the training rows (empty after loading)
    %     checkCalibration, logPredictiveDensity, ... - R's checks of a fitted model, for the models that they take: help bartmachine.CheckedModel
    %     toBytes, bartMachineSave - the model for a file, which R and every language read

    properties (SetAccess = private)
        Kind = 'bcf'
        Columns
        NumTrees
        NumEffectTrees
        NumSamples
        EstimatedPropensity
    end
    properties (Hidden, SetAccess = private)
        Id = 0
        Info
        FitLevel = 0.95  % the ConfLevel of the fit, for tidy; a loaded model has no estimates
    end

    methods
        function obj = BcfModel(id, level)
            %BCFMODEL For the functions of the toolbox: use bartmachine.bartMachineBcf, bartmachine.bartMachineLoad or bartmachine.fromBytes.
            info = bartmachine.internal.bartmex('binfo', id);
            obj.Id = id;
            if nargin > 1 && ~isempty(level), obj.FitLevel = double(level); end
            info.column_names = bartmachine.internal.utf8text(info.column_names);
            obj.Info = info;
            obj.NumTrees = info.num_trees;
            obj.NumEffectTrees = info.num_effect_trees;
            obj.NumSamples = info.num_samples;
            obj.EstimatedPropensity = info.estimated_propensity;
            levels = cellfun(@bartmachine.internal.utf8text, info.column_levels, 'UniformOutput', false);
            obj.Columns = struct('Name', info.column_names, 'Levels', levels);
        end

        function delete(obj)
            %DELETE Gives the memory of the model back. The model cannot be used afterwards.
            if obj.Id ~= 0
                bartmachine.internal.bartmex('bfree', obj.Id);
            end
        end

        function r = bcfEffects(obj, X, varargin)
            %BCFEFFECTS R's bcf_effects(): the effects at the rows of X, with the names of a model of bartmachine.bartMachineCausal: cate_draws (rows x draws), cate_mean, cate_sd, cate_lower,
            %   cate_upper, mu_0, mu_1, sd_0, sd_1; and ate_draws, the draws of the mean effect over the rows. 'Propensity': the scores of the rows, which a
            %   model that was given its scores needs. 'ConfLevel' (0.95), 'NumThreads', 'Verbose'. Missing values are imputed by the models of the fit ('Impute' of
            %   bartmachine.bartMachineBcf); an error for a covariate that had none there, and for a model read from a file.
            call = bartmachine.internal.ownOptions(varargin, struct('Propensity', [], 'ConfLevel', 0.95, 'NumThreads', [], 'Verbose', false));
            data = bartmachine.internal.newData(obj.Id, X, obj.Info, call.Verbose);
            r = bartmachine.internal.bartmex('beffects', obj.Id, data, double(call.Propensity(:)), double(call.ConfLevel), call.NumThreads);
        end

        function e = estimates(obj)
            %ESTIMATES The average effects: a struct with estimand (ATE, ATT, ATC), estimate, sd, lower, upper and n (a table in MATLAB). The file does not hold
            %   them: a loaded model has the draws of the ATE only, in summaryValues(model).ate_draws.
            s = obj.summaryValues();
            if ~isfield(s, 'estimates'), bartmachine.internal.fail('a model from a file has no estimates: see summaryValues(model).ate_draws'); end
            e = bartmachine.internal.estimatesOf(s);
        end

        function t = tidy(obj, varargin)
            %TIDY R's tidy() of bart_machine_causal(method = "bcf"), as tidy of a bartmachine.WrapperModel. 'ConfLevel' is by default that of the fit.
            call = bartmachine.internal.ownOptions(varargin, struct('ConfLevel', obj.FitLevel));
            obj.estimates();  % an error for a loaded model
            t = bartmachine.internal.tidyEffects(obj.summaryValues(), call.ConfLevel);
        end

        function data = augment(obj, X, treatment)
            %AUGMENT R's augment() of bart_machine_causal(method = "bcf"), as augment of a bartmachine.WrapperModel.
            data = bartmachine.internal.augmentEffects(obj.fitResults(), X, treatment);
        end

        function s = summaryValues(obj)
            %SUMMARYVALUES num_units, num_treated, ate_draws (the draws of the mean effect over the training rows) and, unless the model was loaded, averaged_ate_draws
            %   (over those that the ATE averages: without the flagged ones under 'ExcludeFlagged'), att_draws, atc_draws,
            %   estimates (3 x 4: ATE, ATT, ATC by mean, sd, lower, upper), num_averaged, num_flagged.
            s = bartmachine.internal.bartmex('bsummary', obj.Id);
        end

        function text = summary(obj)
            %SUMMARY R's print() of the model, line for line: a char array. disp(model), and typing the model's name, show it.
            text = bartmachine.internal.utf8text(bartmachine.internal.bartmex('bsummary_text', obj.Id));
        end

        function r = fitResults(obj)
            %FITRESULTS What only fitting gives, at the training rows (empty after loading): cate_draws, cate_mean, cate_sd, cate_lower, cate_upper, mu_0, mu_1,
            %   sd_0, sd_1, sd_factual, sd_counterfactual, flagged, propensity.
            r = bartmachine.internal.bartmex('bfit_results', obj.Id);
        end

        function bytes = toBytes(obj)
            %TOBYTES The model as a file of version 3 of the engine's format: a uint8 row.
            bytes = bartmachine.internal.bartmex('bserialize', obj.Id);
        end

        function bartMachineSave(obj, path)
            %BARTMACHINESAVE Writes toBytes(model) to a file.
            bartmachine.internal.writeBytes(path, obj.toBytes());
        end

        function s = saveobj(obj)
            s = struct('Bytes', obj.toBytes());
        end

        function disp(obj)
            %DISP Shows R's print() of the model.
            if ~isscalar(obj)
                fprintf('  %s array of bartmachine.BcfModel models\n', mat2str(size(obj)));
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
end
