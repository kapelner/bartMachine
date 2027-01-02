classdef (Abstract) CheckedModel < handle
    %bartmachine.CheckedModel R's checks of a fitted model, methods of every model of the toolbox.
    %   bartmachine.BartModel, ExtendedModel, MulticlassModel, WrapperModel and BcfModel have these methods. A check that is not for a kind of model says so.
    %
    %   CheckedModel methods:
    %     checkCalibration             - whether the predictive probabilities and distributions are right (R's check_calibration)
    %     logPredictiveDensity         - the log predictive density of responses the model has not seen, to compare models (log_predictive_density)
    %     checkPosteriorPredictive     - whether simulated responses look like the observed ones (check_posterior_predictive)
    %     checkSurvivalPredictions     - concordance, Brier score and risk groups of a survival model (check_survival_predictions)
    %     checkCausalAssumptions       - overlap, balance, and sensitivity to an unmeasured confounder (check_causal_assumptions)
    %     checkSystematicErrorRegions  - where the model errs in one direction (check_systematic_error_regions)
    %     checkExtrapolation           - which new rows are unlike the training data (check_extrapolation)
    %
    %   Each returns a bartmachine.ModelCheck, whose text is what R prints. X is the training data, as they were given to the fit: a model does not keep them. Each
    %   fold of them is predicted by a model of the others. With 'NewData' and what belongs to it, rows that the model was not fitted to, X may be left out:
    %   checkCalibration(model, 'NewData', Xnew, 'NewY', ynew). A model from a file can only be checked with new data.
    %
    %   Options that several of them have:
    %     'KFolds'      the number of folds (5; Inf: leave-one-out), or 'FoldsVec', the fold of every training row, any integers
    %     'Seed'        of the folds, of the models fitted to them and of random numbers
    %     'ConfLevel'   the level of the intervals (0.95)
    %     'Plot'        true (the default) draws R's figures; [check, fig, ax] = ... returns the figures and their axes, [] without. plot(check) draws them later
    %     'NumThreads', 'Progress'  as of bartmachine.bartMachine. A 'Progress' function takes the place of R's verbose

    methods
        function [check, fig, ax] = checkCalibration(obj, varargin)
            %CHECKCALIBRATION R's check_calibration(): whether the predictions mean what they say.
            %   check = CHECKCALIBRATION(model, X): of classes (two, ordinal or more), whether events with a predicted probability of 30% happen 30% of the time;
            %   of a regression, counts or a hurdle model, whether the responses are spread as the predictive distributions say. Small p-values in check.Table
            %   say that they are not. Not for quantile, survival and causal models. Options, besides those of bartmachine.CheckedModel:
            %     'NewData', 'NewY'  rows that the model was not fitted to, and their responses (labels, for classes)
            %     'NewExposure'      the exposures of a count model, one per row or one for all
            %     'NewYUpper'        the upper ends of a model with censored responses (Inf: right censored)
            %     'NumBins'          of the probabilities, or of the histogram (10)
            %     'NumGroups'        by the size of the prediction, for the coverage in each (4); not of classes
            %     'CoverageLevel'    of the prediction intervals whose coverage is given by group (0.9)
            %
            %   The tests but coverage are averages over the records: prediction intervals that are too wide for small
            %   predictions and too narrow for large ones can pass them. coverage and the table CoverageByPrediction look at
            %   groups of records by the size of the held-out prediction (4, 'NumGroups'): whether the 90% intervals
            %   ('CoverageLevel') contain 90% of the responses in each. If they do not, fit a heteroskedastic model, whose
            %   intervals follow the noise.
            [X, call] = checkCall(varargin, {'NewData', [], 'NewY', [], 'NewExposure', [], 'NewYUpper', [], 'KFolds', [], 'FoldsVec', [], 'NumBins', [], 'NumGroups', [], 'CoverageLevel', [], 'ConfLevel', [], ...
                                             'Seed', [], 'Plot', true, 'Progress', []});
            [check, fig, ax] = made(bartmachine.internal.modelCheck(obj, 'check_calibration', X, call), call);
        end

        function check = logPredictiveDensity(obj, varargin)
            %LOGPREDICTIVEDENSITY R's log_predictive_density(): the log of the predictive density (or probability) of responses that the model has not seen.
            %   check = LOGPREDICTIVEDENSITY(model, X): check.Table has the sum over the rows, its standard error, the mean and n, and check.Pointwise the value of
            %   every row. Of two models of the same responses, that with more predicts better. It has the options of checkCalibration but 'NumBins', 'NumGroups', 'CoverageLevel', 'ConfLevel' and 'Plot'.
            [X, call] = checkCall(varargin, {'NewData', [], 'NewY', [], 'NewExposure', [], 'NewYUpper', [], 'KFolds', [], 'FoldsVec', [], 'Seed', [], 'Progress', []});
            check = bartmachine.ModelCheck(bartmachine.internal.modelCheck(obj, 'log_predictive_density', X, call));
        end

        function [check, fig, ax] = checkPosteriorPredictive(obj, varargin)
            %CHECKPOSTERIORPREDICTIVE R's check_posterior_predictive(): whether responses simulated from the model look like the observed ones.
            %   check = CHECKPOSTERIORPREDICTIVE(model, X) compares statistics of both, for regressions, counts and hurdle models: check.Table has a row per statistic,
            %   check.Replicated the values of the simulated sets. The model must have been fitted, not loaded. Options, besides those of bartmachine.CheckedModel:
            %     'Statistics'   of 'mean', 'variance', 'skewness', 'min', 'max' and 'share_zeros', and function handles of your own, which take a column of responses
            %                    and return one number: one, a cell of them, which may have {name, statistic} for one under a name of yours, or a struct whose
            %                    fields are your names, such as struct('range', @(y) max(y) - min(y), 'top', 'max'). By default those that R chooses for the kind of model
            %     'Predictions'  'in_sample' (the default), or 'out_of_fold': every row is simulated from a model of the other folds
            %     'NumDraws'     the number of simulated sets (1000)
            [X, call] = checkCall(varargin, {'Statistics', [], 'Predictions', 'in_sample', 'KFolds', [], 'FoldsVec', [], 'NumDraws', [], 'ConfLevel', [], 'Seed', [], ...
                                             'Plot', true, 'Progress', []});
            call.OutOfFold = bartmachine.internal.choice(call.Predictions, {'in_sample', 'out_of_fold'}, 'Predictions');
            functions = {};
            if ~isempty(call.Statistics), [call.StatisticsOf, call.StatisticNames, functions] = statisticsOf(call.Statistics); end
            raw = bartmachine.internal.modelCheck(obj, 'check_posterior_predictive', X, call);
            if ~isempty(functions), raw = finish(raw, functions); end
            [check, fig, ax] = made(raw, call);
        end

        function [check, fig, ax] = checkSurvivalPredictions(obj, varargin)
            %CHECKSURVIVALPREDICTIONS R's check_survival_predictions(): how well a model predicts survival.
            %   check = CHECKSURVIVALPREDICTIONS(model, X), of a model of bartmachine.bartMachineSurvival or a regression of times with right-censored ones
            %   (bartmachine.bartMachineExtended): check.Summary has the concordance and more, check.Brier the Brier score over time, check.RiskGroups and
            %   check.Curves the predicted against the Kaplan-Meier survival of groups of like risk. Options, besides those of bartmachine.CheckedModel:
            %     'NewData', 'NewTime', 'NewEvent'  subjects that the model was not fitted to, their times, and 1 for an event or 0 for a censored time
            %     'Times'      the times at which to look, increasing (by default chosen from the data)
            %     'NumGroups'  the number of risk groups (3)
            %     'LogScale'   whether a regression with censored responses is one of the logarithm of the time (true)
            [X, call] = checkCall(varargin, {'NewData', [], 'NewTime', [], 'NewEvent', [], 'Times', [], 'NumGroups', [], 'LogScale', [], 'KFolds', [], 'FoldsVec', [], ...
                                             'ConfLevel', [], 'Seed', [], 'Plot', true, 'Progress', []});
            [check, fig, ax] = made(bartmachine.internal.modelCheck(obj, 'check_survival_predictions', X, call), call);
        end

        function [check, fig, ax] = checkCausalAssumptions(obj, varargin)
            %CHECKCAUSALASSUMPTIONS R's check_causal_assumptions(): what the effects of a causal model rest on.
            %   check = CHECKCAUSALASSUMPTIONS(model, X), of a model of bartmachine.bartMachineCausal or bartMachineBcf and its covariates X: whether the arms overlap
            %   (check.Overlap), whether weights by the propensity scores balance the covariates (check.Balance), and how strong an unmeasured confounder would have to
            %   be to change the conclusion (check.Sensitivity, check.Benchmarks). The model must have been fitted, not loaded. Options, besides those of
            %   bartmachine.CheckedModel:
            %     'Estimand'    'ATE' (the default), 'ATT' or 'ATC'
            %     'Propensity'  a score per row, or 'model' for those of the model; by default those given to the model, else estimated out of fold
            %     'ConfLevel'   by default that of the model
            [X, call] = checkCall(varargin, {'Estimand', 'ATE', 'Propensity', [], 'KFolds', [], 'FoldsVec', [], 'ConfLevel', [], 'Seed', [], 'Plot', true, ...
                                             'Progress', []});
            call.Estimand = bartmachine.internal.choice(call.Estimand, {'ATE', 'ATT', 'ATC'}, 'Estimand');
            if ischar(call.Propensity) || isa(call.Propensity, 'string')
                if ~strcmp(call.Propensity, 'model'), bartmachine.internal.fail('Propensity must be ''model'', or a score for each training row'); end
                call.Propensity = [];
                call.ModelPropensity = true;
            end
            [check, fig, ax] = made(bartmachine.internal.modelCheck(obj, 'check_causal_assumptions', X, call), call);
        end

        function [check, fig, ax] = checkSystematicErrorRegions(obj, varargin)
            %CHECKSYSTEMATICERRORREGIONS R's check_systematic_error_regions(): regions of the predictors in which the model errs in one direction.
            %   check = CHECKSYSTEMATICERRORREGIONS(model, X) finds them by a tree of the errors and tests them by flipping their signs, for regressions, two classes, counts
            %   and hurdle models: check.Table has a row per region, check.RegionOfRecord the region of every row. Options, besides those of bartmachine.CheckedModel:
            %     'NewData', 'NewY', 'NewExposure'  as of checkCalibration
            %     'SearchIn'      other columns to search in than the predictors, a row per row that is checked; they need not be the model's
            %     'MaxDepth'      the splits on the way to a region (2); 'MinSize' the least rows of one (by default the larger of 10 and 5% of them)
            %     'NumSignFlips'  of the test (199)
            [X, call] = checkCall(varargin, {'NewData', [], 'NewY', [], 'NewExposure', [], 'SearchIn', [], 'MaxDepth', [], 'MinSize', [], 'NumSignFlips', [], 'KFolds', [], ...
                                             'FoldsVec', [], 'ConfLevel', [], 'Seed', [], 'Plot', true, 'Progress', []});
            [check, fig, ax] = made(bartmachine.internal.modelCheck(obj, 'check_systematic_error_regions', X, call), call);
        end

        function [check, fig, ax] = checkExtrapolation(obj, X, newData, varargin)
            %CHECKEXTRAPOLATION R's check_extrapolation(): which new rows are unlike the training data, so that a prediction there is a guess.
            %   check = CHECKEXTRAPOLATION(model, X, newData), with the training data X: check.Table has a row per row of newData: dissimilarity, flagged (1 if it is
            %   above check.Threshold, else 0; NaN if it is not known), nearest (the row of X most like it) and outside (the predictors outside their range in X). For the
            %   models of bartMachine, bartMachineExtended, bartMachineOrdinal and bartMachineMulticlass that were fitted, not loaded. Options: 'Plot', 'NumThreads'.
            call = bartmachine.internal.ownOptions(varargin, struct('Plot', true, 'NumThreads', []));
            call.NewData = newData;
            [check, fig, ax] = made(bartmachine.internal.modelCheck(obj, 'check_extrapolation', X, call), call);
        end
    end
end

function [X, call] = checkCall(arguments, defaults)
% The training data, [] if the arguments begin with an option, and the options
X = [];
if ~isempty(arguments) && ~(ischar(arguments{1}) || (isa(arguments{1}, 'string') && isscalar(arguments{1})))
    X = arguments{1};
    arguments = arguments(2:end);
end
call = bartmachine.internal.ownOptions(arguments, struct(defaults{:}, 'NumThreads', []));
end

function [check, fig, ax] = made(raw, call)
check = bartmachine.ModelCheck(raw);
[fig, ax] = deal([]);
if call.Plot, [fig, ax] = check.plot(); end
end

function [of, names, functions] = statisticsOf(given)
% The statistics as the engine takes them: names of the built-in ones ('': a function), the user's names ('': none), and the functions
names = {};
if isstruct(given) && isscalar(given)
    names = fieldnames(given);
    given = struct2cell(given);
elseif isa(given, 'string')
    given = cellstr(given);
elseif ~iscell(given)
    given = {given};
end
if isempty(names), names = repmat({''}, numel(given), 1); end
of = cell(numel(given), 1);
functions = {};
for i = 1:numel(given)
    if iscell(given{i}) && numel(given{i}) == 2   % {name, statistic}
        names{i} = char(given{i}{1});
        given{i} = given{i}{2};
    end
    if isa(given{i}, 'function_handle')
        of{i} = '';
        functions{end + 1} = given{i}; %#ok<AGROW>
    elseif ischar(given{i}) || isa(given{i}, 'string')
        of{i} = char(given{i});
    else
        error('bartmachine:type', 'Statistics must be names of statistics or function handles');
    end
end
end

function raw = finish(raw, functions)
% The user's functions, applied to the responses and to every simulated set of them
part = @(name) raw.values{strcmp(bartmachine.internal.utf8text(raw.names), name)};
names = bartmachine.internal.utf8text(part('statistics'));
names = names(part('is_function') ~= 0);
y = part('y');
sets = part('replicates');
observed = zeros(1, numel(functions));
values = zeros(size(sets, 2), numel(functions));
for j = 1:numel(functions)
    observed(j) = oneNumber(functions{j}(y), names{j});
    for s = 1:size(sets, 2), values(s, j) = oneNumber(functions{j}(sets(:, s)), names{j}); end
end
raw = bartmachine.internal.bartmex('finish_posterior_predictive', raw, observed, values);
end

function v = oneNumber(v, name)
if ~((isnumeric(v) || islogical(v)) && isreal(v) && isscalar(v))
    bartmachine.internal.fail('The statistic "%s" must return one number for a vector of responses.', name);
end
v = double(v);
end
