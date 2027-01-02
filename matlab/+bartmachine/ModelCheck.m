classdef ModelCheck
    %bartmachine.ModelCheck What the checks of a fitted model return: R's results, their text and their figures.
    %   The methods checkCalibration, logPredictiveDensity, checkPosteriorPredictive, checkSurvivalPredictions, checkCausalAssumptions,
    %   checkSystematicErrorRegions and checkExtrapolation of a model make it. disp(check), and typing its name, show what R prints.
    %
    %   ModelCheck methods:
    %     text  - what R prints, as a char array; text(check, 'Digits', 5) with other digits than R's
    %     plot  - draws R's figures: [fig, ax] = plot(check). Of several figures, plot(check, 'balance') draws the one of that name
    %
    %   The properties have R's names; those that a check does not have are empty. A table is a table in MATLAB and a struct of columns in Octave, with R's
    %   names of the columns; NaN is R's NA. Rows, folds and regions count from 1.
    %
    %   See also bartmachine.CheckedModel.

    properties (SetAccess = private)
        Check             % R's name of the function: 'check_calibration', ...
        Table             % the data frame that R returns (calibration, log density, posterior predictive, error regions, extrapolation)
        Folds             % the fold of every training row, where folds were used
        Bins              % calibration of classes: level, predicted, observed, lower, upper, n
        CalibrationError  % calibration of classes: one per level that Table shows
        PHat              % calibration of classes: the predicted probabilities, rows x Levels
        Levels            % calibration of classes: the labels, a cellstr
        Histogram         % calibration of the others, of the predictive probabilities: from, to, density, lower, upper
        Coverage          % calibration of the others, of the prediction intervals: level, coverage, lower, upper
        CoverageByPrediction  % and of those of one level by the size of the held-out prediction: from, to, n, coverage, lower, upper
        Pit               % calibration of the others: the predictive probability of a response at most the observed one
        Pointwise         % log density: that of every row
        Replicated        % posterior predictive: the statistics of the simulated sets, sets x statistics
        Title             % survival, causal: the first line of the text
        Summary           % survival: measure, estimate, lower, upper
        RiskGroups        % survival: group, n, observed, expected, statistic, p_value
        Brier             % survival: time, brier, brier_km, scaled_brier
        Curves            % survival: group, time, predicted, observed, lower, upper, at_risk
        Survival          % survival: the predicted survival, subjects x times
        Overlap           % causal: arm, n, effective_n, min, median, max, outside, flagged
        Balance           % causal: covariate, mean_treated, mean_control, difference, weighted_difference, variance_ratio, weighted_variance_ratio
        Sensitivity       % causal: estimand, estimate, lower, upper, bias_estimate, bias_interval, strength_estimate, strength_interval
        Benchmarks        % causal: covariate, difference, effect, bias
        Propensity        % causal: the propensity score of every row
        Weights           % causal: the weight of every row; extrapolation: that of every one of Features
        Errors            % error regions: the error of every row
        RegionOfRecord    % error regions: the row of Table with the region of every row
        Threshold         % extrapolation: a new row whose dissimilarity is larger is flagged
        Training          % extrapolation: the dissimilarity of every training row
        Features          % extrapolation: the names that Weights are of, a cellstr
        ConfLevel         % the level of the intervals ([]: none)
    end
    properties (Hidden, SetAccess = private)
        Raw               % the results as the MEX file gives them, for the text and the figures
    end

    methods
        function obj = ModelCheck(raw)
            %MODELCHECK For the toolbox: use the methods of a model.
            obj.Raw = raw;
            tables = struct();
            for i = 1:numel(raw.names)
                parts = strsplit(bartmachine.internal.utf8text(raw.names{i}), '.');
                value = raw.values{i};
                if iscell(value)
                    value = bartmachine.internal.utf8text(value);
                    if numel(parts) == 2 || any(strcmp(parts{1}, {'levels', 'features'})), value = value(:); elseif numel(value) == 1, value = value{1}; end
                end
                if numel(parts) == 2
                    if ~isfield(tables, parts{1}), tables.(parts{1}) = struct(); end
                    tables.(parts{1}).(parts{2}) = value;
                else
                    obj = obj.with(parts{1}, value);
                end
            end
            names = fieldnames(tables);
            for i = 1:numel(names)
                obj = obj.with(names{i}, bartmachine.internal.asTable(tables.(names{i})));
            end
        end

        function out = text(obj, varargin)
            %TEXT What R prints of the check, line for line: a char array.
            %   TEXT(check, 'Digits', n) is R's print(check, digits = n); by default 3 digits of survival and causal checks, and 7 of the others.
            call = bartmachine.internal.ownOptions(varargin, struct('Digits', 0));
            out = bartmachine.internal.utf8text(bartmachine.internal.bartmex('check_text', obj.Raw, double(call.Digits)));
        end

        function disp(obj)
            %DISP Shows what R prints.
            if ~isscalar(obj)
                fprintf('  %s array of bartmachine.ModelCheck\n', mat2str(size(obj)));
                return
            end
            fprintf('%s', obj.text());
        end

        function [fig, ax] = plot(obj, which)
            %PLOT Draws R's figures of the check.
            %   [fig, ax] = PLOT(check) returns the figures and the axes of their panels. checkSurvivalPredictions has two figures, 'brier' and 'risk_groups',
            %   and checkCausalAssumptions three, 'overlap', 'balance' and 'sensitivity': PLOT(check, name) draws one. logPredictiveDensity has none.
            all = bartmachine.internal.utf8text(bartmachine.internal.bartmex('check_figures', obj.Raw));
            if isempty(all), bartmachine.internal.fail('%s has no plot', obj.Check); end
            if nargin > 1
                switch obj.Check
                    case 'check_survival_predictions', names = {'brier', 'risk_groups'};
                    case 'check_causal_assumptions', names = {'overlap', 'balance', 'sensitivity'};
                    otherwise, bartmachine.internal.fail('%s has one plot: plot(check)', obj.Check);
                end
                all = all(bartmachine.internal.choice(which, names, 'the plot') + 1);
            end
            [fig, ax] = deal([]);
            for i = 1:numel(all)
                [f, a] = bartmachine.internal.drawFigure(all(i), 1);
                if numel(a) > 1   % 230 pixels of height per panel, as far as the screen has them
                    at = get(f, 'Position');
                    height = 230 * numel(a);
                    set(f, 'Position', [at(1), max(1, at(2) + at(4) - height), at(3), height]);
                end
                fig(end + 1) = double(f); %#ok<AGROW>
                ax = [ax, a]; %#ok<AGROW>
            end
        end
    end

    methods (Access = private)
        function obj = with(obj, name, value)
            % what the text and the figures alone need (shown_levels, sd_y, ...) stays in Raw
            shown = {'check', 'table', 'folds', 'bins', 'calibration_error', 'p_hat', 'levels', 'histogram', 'coverage', 'coverage_by_prediction', 'pit', 'pointwise', 'replicated', 'title', 'summary', ...
                     'risk_groups', 'brier', 'curves', 'survival', 'overlap', 'balance', 'sensitivity', 'benchmarks', 'propensity', 'weights', 'errors', 'region_of_record', ...
                     'threshold', 'training', 'features', 'conf_level'};
            if ~any(strcmp(name, shown)), return, end
            name = bartmachine.internal.pascalNames({name});
            obj.(name{1}) = value;
        end
    end
end
