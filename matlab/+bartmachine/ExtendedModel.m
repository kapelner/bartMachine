classdef ExtendedModel < bartmachine.CheckedModel
    %bartmachine.ExtendedModel A model whose sampler does more than the trees: a linear part, random intercepts, a censored or ordinal response,
    %   heteroskedastic noise, nonparametric errors (R: bartMachine with linear_covariates, random_intercepts, censored or y_upper, heteroskedastic,
    %   nonparametric_errors, or an ordered factor).
    %   Made by bartmachine.bartMachineExtended, bartmachine.bartMachineOrdinal, bartmachine.bartMachineLoad and bartmachine.fromBytes. New data are as for bartmachine.BartModel,
    %   but columns are always found by name (those of a matrix are x1, x2, ...), and must include those that the trees do not split on. A model is a
    %   handle; DELETE gives its memory back.
    %
    %   ExtendedModel properties:
    %     Kind             - 'quantile', 'log_response', 'ordinal', 'nonparametric_errors', 'heteroskedastic', 'random_intercepts',
    %                        'linear_part' or 'censored': the first that applies
    %     Classes          - of an ordinal response the levels, from the lowest; of a classification the two classes, that whose probability is
    %                        predicted last; [] for a regression. The file holds them, as texts
    %     Classification, Ordinal, Censored, Heteroskedastic - what the model is
    %     LogResponse      - whether it is a model of log(y) ('ResponseTransform', 'log'): the predictions, their draws and the intervals are on the scale of y;
    %                        sd_mean, sd_draws, the linear part, treeModel, in_sample_mean and the summary are on that of log(y)
    %     Quantile         - the probability of the quantile of y that the model is of ('Quantile'), [] for the others: the predictions, their draws and the credible
    %                        intervals are of that quantile. sigma^2 of treeModel is the variance of the working (asymmetric Laplace) errors, not of the noise
    %     NonparametricErrors - whether the errors are a Dirichlet-process mixture of normals: mean of predict is then E(y | x), in every draw f(x) plus the mean of
    %                        the errors; the prediction intervals are quantiles of the mixture; the variance of the errors is where sigma^2 is for normal errors
    %     LinearCovariates - the names of the columns that enter linearly
    %     RandomIntercepts - the name of the column of the groups ('': none), and Groups
    %     NumSamples       - the number of posterior draws
    %
    %   ExtendedModel methods:
    %     predict                   - the response, its intervals and draws, the standard deviation of the noise, the probabilities of the levels
    %     predictClass              - the class of each row
    %     bartPredictForTestData    - of a quantile model: the predictions for rows whose response is known, and their errors
    %     bartMachineGetSdPosterior - heteroskedastic: the draws of the standard deviation of the noise
    %     bartMachineConvergenceDiagnostics - R's bart_machine_convergence_diagnostics() of the whole model
    %     getLinearPart             - the draws of the coefficients, the intercepts and their variance (R's get_linear_part)
    %     getCutpoints              - ordinal: the draws of the cut points of the latent variable (R's get_cutpoints)
    %     getErrorDensity           - nonparametric errors: their density and its intervals (R's get_error_density)
    %     pdPlot                    - ordinal: the partial dependence of the probabilities of the levels (R's pd_plot)
    %     bartMachineAftSurvival    - censored: survival curves (R's bart_machine_aft_survival)
    %     treeModel                 - the trees as a bartmachine.BartModel, for what is asked about trees
    %     summary                   - R's summary() text of the model (disp shows it)
    %     fitResults                - what only fitting gives (empty after loading)
    %     checkCalibration, logPredictiveDensity, ... - R's checks of a fitted model, for the models that they take: help bartmachine.CheckedModel
    %     toBytes, bartMachineSave  - the model for a file, which R and every language read

    properties (SetAccess = private)
        Kind
        Classes
        Classification
        Ordinal
        Censored
        Heteroskedastic
        LogResponse
        Quantile
        NonparametricErrors
        LinearCovariates
        RandomIntercepts
        Groups
        NumSamples
    end
    properties (Hidden, SetAccess = private)
        Id = 0
    end

    methods
        function obj = ExtendedModel(id, classes)
            %EXTENDEDMODEL For the functions of the toolbox: use bartmachine.bartMachineExtended, bartMachineOrdinal, bartMachineLoad or fromBytes.
            info = bartmachine.internal.bartmex('xinfo', id);
            obj.Id = id;
            obj.Kind = bartmachine.internal.utf8text(info.kind_name);
            obj.Classification = info.classification;
            obj.Ordinal = info.ordinal;
            obj.Censored = info.censored;
            obj.Heteroskedastic = info.heteroskedastic;
            obj.LogResponse = info.log_response;
            obj.Quantile = [];
            if ~isnan(info.quantile), obj.Quantile = info.quantile; end
            obj.NonparametricErrors = info.nonparametric_errors;
            obj.NumSamples = info.num_samples;
            obj.LinearCovariates = bartmachine.internal.utf8text(info.linear_covariates);
            obj.RandomIntercepts = bartmachine.internal.utf8text(info.random_intercepts);
            obj.Groups = bartmachine.internal.utf8text(info.groups);
            obj.Classes = [];
            if nargin > 1 && ~isempty(classes)
                obj.Classes = reshape(classes, 1, []);
            elseif ~isempty(info.labels)
                labels = bartmachine.internal.utf8text(info.labels);
                if info.classification, labels = labels([2 1]); end  % the engine has that of the class coded 1 first
                obj.Classes = labels;
            end
        end

        function delete(obj)
            %DELETE Gives the memory of the model back. The model cannot be used afterwards.
            if obj.Id ~= 0
                bartmachine.internal.bartmex('xfree', obj.Id);
            end
        end

        function r = predict(obj, X, varargin)
            %PREDICT What the model predicts at the rows of X, a struct:
            %     mean, lower, upper   the response, the probability of Classes(2) or the latent mean of an ordinal model, and its credible interval
            %     y_hat                regression: the prediction, which is the mean, or by 'SummarizePosteriorVia' the 'median' or the 'mode' (the peak of a kernel density)
            %                          of the posterior draws of the row, as R's summarize_posterior_via. For a model of log(y) whose noise depends on the predictors
            %                          ('ResponseTransform', 'log' and 'Heteroskedastic', true) use 'median': a few extreme draws can make the mean far too large
            %     unreliable_means     of a model of log(y) with 'mean': the number of rows whose mean a few extreme draws rule. If there are any, a warning
            %                          says so, always, as in R; warning('off', 'bartmachine:unreliableMeans') switches it off
            %     prediction_lower, prediction_upper, sd_mean   regression: the interval of a new response, and the posterior mean of the standard deviation
            %                          of the noise; a model of a quantile has none of these: for an interval that contains a new response with probability
            %                          0.9, fit two models, with 'Quantile' 0.05 and 0.95, and take the predictions of both
            %     class_probs, class   ordinal: rows x levels, and the most probable level by its number in Classes, from 1
            %     draws, sd_draws, class_draws   with 'KeepDraws', true: rows x draws, and for an ordinal model rows x draws x levels
            %   'ConfLevel' is 0.95 by default. 'NumThreads'; 'Verbose', true warns of columns and levels that the training data did not have. A group that
            %   the training data did not have has the intercept 0, and the variance of the intercepts as further noise.
            call = bartmachine.internal.ownOptions(varargin, struct('ConfLevel', 0.95, 'KeepDraws', false, 'NumThreads', [], ...
                                                                    'SummarizePosteriorVia', 'mean', 'Verbose', false));
            data = bartmachine.internal.newData(obj.Id, X, [], call.Verbose);
            r = bartmachine.internal.bartmex('xpredict', obj.Id, data, double(call.ConfLevel), logical(call.KeepDraws), call.NumThreads, char(call.SummarizePosteriorVia));
            bartmachine.internal.warnOfUnreliableMeans(r, numel(r.mean));
            if isfield(r, 'class_draws'), r.class_draws = reshape(r.class_draws, size(r.class_probs, 1), obj.NumSamples, []); end
            r = classesFromOne(r);
        end

        function labels = predictClass(obj, X, varargin)
            %PREDICTCLASS The class of each row: the most probable level of an ordinal model; else Classes(2) where its probability is above 'ProbRuleClass' (0.5).
            call = bartmachine.internal.ownOptions(varargin, struct('NumThreads', [], 'ProbRuleClass', 0.5, 'Verbose', false));
            if isempty(obj.Classes), bartmachine.internal.fail('the model is a regression'); end
            r = obj.predict(X, 'NumThreads', call.NumThreads, 'Verbose', call.Verbose);
            if obj.Ordinal, which = r.class; else, which = 1 + (r.mean > call.ProbRuleClass); end
            labels = reshape(obj.Classes(which), [], 1);
        end

        function r = bartPredictForTestData(obj, X, y, varargin)
            %BARTPREDICTFORTESTDATA Of a quantile model: the predictions at the rows of X, whose responses y are known, and their errors (R: bart_predict_for_test_data).
            %   r = BARTPREDICTFORTESTDATA(model, X, y) has r.YHat, the predicted quantiles, r.e = y - r.YHat, r.check_loss, the mean check loss, r.PseudoR1, 1 minus its
            %   ratio to that of the sample quantile of y, and r.share_below, the share of the responses at most their predictions. The errors of the other models
            %   are those of summaryValues with 'NewData' and 'NewY'. 'NumThreads', 'Verbose' and 'SummarizePosteriorVia' (of the draws of the quantile) as in predict.
            call = bartmachine.internal.ownOptions(varargin, struct('NumThreads', [], 'SummarizePosteriorVia', 'mean', 'Verbose', false));
            if isempty(obj.Quantile)
                bartmachine.internal.fail('bartPredictForTestData is for quantile models here: summaryValues(model, ''NewData'', X, ''NewY'', y) has the errors of the others');
            end
            p = obj.predict(X, 'NumThreads', call.NumThreads, 'SummarizePosteriorVia', call.SummarizePosteriorVia, 'Verbose', call.Verbose);
            r = struct('YHat', p.y_hat);
            r.e = double(y(:)) - r.YHat;
            v = bartmachine.internal.bartmex('quantile_errors', double(y(:)), r.YHat, obj.Quantile);
            r.check_loss = v(1);
            r.PseudoR1 = v(2);
            r.share_below = v(3);
        end

        function draws = bartMachineGetSdPosterior(obj, X, varargin)
            %BARTMACHINEGETSDPOSTERIOR R's bart_machine_get_sd_posterior(): the posterior draws of the standard deviation of the noise at the rows of X,
            %   rows x NumSamples, of a model with 'Heteroskedastic', true. R's sd_hat is their mean over the draws, the sd_mean of predict.
            %   'NumThreads', 'Verbose' as in predict.
            %
            %   This is the noise of such a model, whose sigsq is a constant. The summary prints the smallest,
            %   largest and median posterior mean of it over the training rows.
            if ~obj.Heteroskedastic, bartmachine.internal.fail('This model was not built with ''Heteroskedastic'', true.'); end
            call = bartmachine.internal.ownOptions(varargin, struct('NumThreads', [], 'Verbose', false));
            data = bartmachine.internal.newData(obj.Id, X, [], call.Verbose);
            r = bartmachine.internal.bartmex('xpredict', obj.Id, data, 0.95, true, call.NumThreads, 'mean');
            draws = r.sd_draws;
        end

        function d = bartMachineConvergenceDiagnostics(obj, varargin)
            %BARTMACHINECONVERGENCEDIAGNOSTICS R's bart_machine_convergence_diagnostics() of the model: a bartmachine.ConvergenceDiagnostics.
            %   d = BARTMACHINECONVERGENCEDIAGNOSTICS(model, X), where X is the training data, has the options of
            %   bartmachine.BartModel/bartMachineConvergenceDiagnostics. f(x) is that of the whole model, with the linear part and the random intercepts, unlike that of
            %   treeModel: the latent mean of an ordinal model, and on the scale of log(y) for a model of log(y), where Results.log_response is 1.
            %
            %   The sigsq of a heteroskedastic model is a constant, so it has no R-hat (not a number), as
            %   the printed line says; look at that of f(x).
            [columns, count, rows, call] = bartmachine.internal.diagnosticsCall(varargin, []);
            results = bartmachine.internal.bartmex('xconvergence_diagnostics', obj.Id, columns, count, rows, double(call.RhatThreshold), ...
                                                   double(call.GewekeFrac1), double(call.GewekeFrac2), double(call.GewekeZThreshold), call.NumThreads);
            d = bartmachine.ConvergenceDiagnostics(results);
        end

        function r = getLinearPart(obj)
            %GETLINEARPART R's get_linear_part(): a struct with what the model has of beta (draws x linear covariates, per unit of each), random_intercepts
            %   (draws x groups) and tau_sq (the variance of the intercepts), on the scale of the response (of the probit for classes).
            r = bartmachine.internal.bartmex('xlinear_part', obj.Id);
        end

        function c = getCutpoints(obj)
            %GETCUTPOINTS Ordinal: the draws of the cut points of the latent variable, draws x (levels - 1).
            r = bartmachine.internal.bartmex('xcutpoints', obj.Id);
            c = r.cutpoints;
        end

        function r = getErrorDensity(obj, varargin)
            %GETERRORDENSITY R's get_error_density() of a model with 'NonparametricErrors', true: the density of the errors y - E(y | x), on the scale of the response.
            %   A struct: grid; density, its posterior mean, which is the predictive density of an error; intervals (points x 2), its credible intervals;
            %   density_posterior_samples (points x draws); and by draw num_clusters, the number of clusters of the training rows, and concentration.
            %     'Grid'       the errors at which it is wanted; by default 201 equally spaced points between the 0.001 and the 0.999 quantile of an error
            %     'ConfLevel'  of the credible intervals (0.95), and 'NumThreads'
            call = bartmachine.internal.ownOptions(varargin, struct('Grid', [], 'ConfLevel', 0.95, 'NumThreads', []));
            r = bartmachine.internal.bartmex('xerror_density', obj.Id, double(call.Grid(:)), double(call.ConfLevel), call.NumThreads);
        end

        function [pd, fig, ax] = pdPlot(obj, X, j, values, varargin)
            %PDPLOT The partial dependence of an ordinal model on a feature (R: pd_plot): the average probability of every level over the rows of X if feature j had each
            %   of the values in all of them.
            %   pd = PDPLOT(model, X, j, values) returns pd.Values, pd.Averages (numel(values) x NumSamples x levels) and pd.Latent, the same of the latent mean
            %   (numel(values) x NumSamples), whose larger values mean higher levels, and draws the probabilities, a panel per level, with a credible interval
            %   ('ConfLevel', 0.95 by default); 'Plot', false does not. [pd, fig, ax] = ... returns the figure and its axes too, [] without a plot. j is a name or a
            %   number (from 1) of the Features of treeModel(model), or the name of one of the LinearCovariates. 'NumThreads'.
            call = bartmachine.internal.ownOptions(varargin, struct('NumThreads', [], 'ConfLevel', 0.95, 'Plot', true));
            if ~obj.Ordinal, bartmachine.internal.fail('pdPlot is for ordinal models here: R has none for the others with additions to the sampler'); end
            trees = obj.treeModel();
            names = [reshape(trees.Features, 1, []), reshape(obj.LinearCovariates, 1, [])];
            which = bartmachine.internal.columnNumbers(j, names, 'feature');
            if ~isscalar(which), bartmachine.internal.fail('one feature must be given'); end
            if ~(isnumeric(values) && isreal(values)), error('bartmachine:type', 'the values must be numbers'); end
            r = bartmachine.internal.bartmex('xpartial', obj.Id, bartmachine.internal.toColumns(X, []), which, double(values(:)), call.NumThreads);
            pd = struct('Values', double(values(:)), 'Averages', reshape(r.averages, numel(values), obj.NumSamples, []), 'Latent', r.latent);
            [fig, ax] = deal([]);
            if ~call.Plot, return, end
            labels = obj.Classes;
            if ~iscell(labels), labels = arrayfun(@bartmachine.internal.labelText, labels, 'UniformOutput', false); end
            a = struct('values', pd.Values, 'averages', pd.Averages(:), 'num_samples', obj.NumSamples, 'conf_level', call.ConfLevel, ...
                       'feature', names{which}, 'class_labels', {labels});
            json = bartmachine.internal.utf8text(bartmachine.internal.bartmex('figure', 'multiclass_partial_dependence', a));
            [fig, ax] = bartmachine.internal.drawFigure({json}, 1);
        end

        function r = bartMachineAftSurvival(obj, X, times, varargin)
            %BARTMACHINEAFTSURVIVAL R's bart_machine_aft_survival(): the survival curves of an accelerated failure time model, a censored model of the logarithm of the time.
            %   r = BARTMACHINEAFTSURVIVAL(model, X, times) at the rows of X and increasing times: times, survival_mean, survival_lower, survival_upper (times x rows),
            %   median_estimate, rmst_mean, ... as predict of bartmachine.bartMachineSurvival, and the averages over the rows. Options:
            %     'LogScale'   false if the model is of the time itself (true)
            %     'RmstHorizon'    of the restricted mean survival time (the last time)
            %     'ConfLevel' (0.95), 'KeepDraws' (false; true adds median and rmst, rows x draws), 'NumThreads', 'Verbose'
            call = bartmachine.internal.ownOptions(varargin, struct('LogScale', true, 'RmstHorizon', NaN, 'ConfLevel', 0.95, 'KeepDraws', false, ...
                                                                    'NumThreads', [], 'Verbose', false));
            data = bartmachine.internal.newData(obj.Id, X, [], call.Verbose);
            r = bartmachine.internal.bartmex('xaft', obj.Id, data, double(times(:)), logical(call.LogScale), double(call.RmstHorizon), double(call.ConfLevel), ...
                                             logical(call.KeepDraws), call.NumThreads);
        end

        function [fig, ax] = plotYVsYhat(obj, X, y, varargin)
            %PLOTYVSYHAT The fitted against the actual values of a regression (R: plot_y_vs_yhat), with the options of plotYVsYhat of a bartmachine.BartModel.
            call = bartmachine.internal.ownOptions(varargin, struct('NumThreads', [], 'Intervals', 'none', 'ConfLevel', 0.95, 'InSample', true));
            if obj.Ordinal || obj.Classification, bartmachine.internal.fail('the plot of y against its fit is for regression models'); end
            kind = bartmachine.internal.choice(call.Intervals, {'none', 'credible', 'prediction'}, 'Intervals');
            if kind == 2 && ~isempty(obj.Quantile)
                bartmachine.internal.fail('plotYVsYhat does not support prediction intervals of quantile models: fit two models, one for each end');
            end
            r = obj.predict(X, 'ConfLevel', call.ConfLevel, 'NumThreads', call.NumThreads);
            ends = zeros(0, 2);
            if kind == 1, ends = [r.lower(:), r.upper(:)]; elseif kind == 2, ends = [r.prediction_lower(:), r.prediction_upper(:)]; end
            a = struct('y', double(y(:)), 'y_hat', r.mean(:), 'lower', ends(:, 1), 'upper', ends(:, 2), 'intervals', kind, 'conf_level', call.ConfLevel, ...
                       'in_sample', logical(call.InSample));
            json = bartmachine.internal.utf8text(bartmachine.internal.bartmex('figure', 'y_vs_yhat', a));
            [fig, ax] = bartmachine.internal.drawFigure({json}, 1);
        end

        function model = treeModel(obj)
            %TREEMODEL The trees of the model as a bartmachine.BartModel: its features, getVarCountsOverChain, treeDepths, getSigsqs, samplerRecord. Its predictions leave
            %   the other parts of the model out.
            model = bartmachine.BartModel(bartmachine.internal.bartmex('xtrees', obj.Id));
        end

        function text = summary(obj, varargin)
            %SUMMARY R's summary() (and print()) of the model, line for line: a char array. disp(model), and typing the model's name, show it.
            %   With 'NewData' and 'NewY' also the held-out errors, as summary of a bartmachine.BartModel: on the scale of y for a model of log(y); of an ordinal model
            %   the share misclassified and the multiclass Brier score. They are an error for a censored model and for a quantile model,
            %   whose errors bartPredictForTestData gives. For a model of log(y) the warning bartmachine:unreliableMeans says if a few extreme draws rule some of the
            %   means, and so the RMSE.
            call = bartmachine.internal.ownOptions(varargin, struct('NewData', [], 'NewY', [], 'NumThreads', []));
            errors = bartmachine.internal.heldOut(obj, call, 'xheld_out', obj.Id, []);
            text = bartmachine.internal.withHeldOut(bartmachine.internal.utf8text(bartmachine.internal.bartmex('xsummary', obj.Id)), errors);
        end

        function s = summaryValues(obj, varargin)
            %SUMMARYVALUES The numbers of summary as a struct with R's names, as summaryValues of a bartmachine.BartModel. An ordinal model has no rhat, and
            %   its misclassification_error is not rounded. With 'NewData' a model of log(y) also has unreliable_means, as predict, with its warning.
            call = bartmachine.internal.ownOptions(varargin, struct('NewData', [], 'NewY', [], 'NumThreads', []));
            errors = bartmachine.internal.heldOut(obj, call, 'xheld_out', obj.Id, []);
            of = {'pred_type', 'regression', 'rhat_of', 'f(x)'};
            if obj.Ordinal
                of = {'pred_type', 'ordinal'};
            elseif obj.Classification
                of{2} = 'classification';
            end
            s = bartmachine.internal.withHeldOut(bartmachine.internal.summaryList(bartmachine.internal.bartmex('xsummary_values', obj.Id), of{:}), errors);
        end

        function t = tidy(obj, varargin)
            %TIDY R's tidy() of the trees, as tidy of a bartmachine.BartModel.
            t = tidy(treeModel(obj), varargin{:});
        end

        function [check, fig, ax] = checkAssumptionErrorNormality(obj, varargin)
            %CHECKASSUMPTIONERRORNORMALITY The tests of R's check_assumption_error_normality() of a regression, as of a bartmachine.BartModel.
            [check, fig, ax] = checkAssumptionErrorNormality(treeModel(obj), varargin{:});
        end

        function g = glance(obj)
            %GLANCE R's glance(), as glance of a bartmachine.BartModel; of an ordinal model misclassification_error, and rhat is NaN.
            g = bartmachine.internal.glanceOf(summaryValues(obj));
        end

        function r = fitResults(obj)
            %FITRESULTS What only fitting gives (empty after loading): in_sample_mean and, ordinal, class_probs, class (from 1), misclassification_error;
            %   of a quantile model check_loss, PseudoR1 and share_below.
            r = classesFromOne(bartmachine.internal.bartmex('xfit_results', obj.Id));
        end

        function bytes = toBytes(obj)
            %TOBYTES The model as a file of version 3 of the engine's format: a uint8 row.
            bytes = bartmachine.internal.bartmex('xserialize', obj.Id);
        end

        function bartMachineSave(obj, path)
            %BARTMACHINESAVE Writes toBytes(model) to a file.
            bartmachine.internal.writeBytes(path, obj.toBytes());
        end

        function s = saveobj(obj)
            s = struct('Bytes', obj.toBytes(), 'Classes', {obj.Classes});
        end

        function disp(obj)
            %DISP Shows R's print() of the model: its summary.
            if ~isscalar(obj)
                fprintf('  %s array of bartmachine.ExtendedModel models\n', mat2str(size(obj)));
                return
            end
            fprintf('%s', obj.summary());
        end
    end

    methods (Static)
        function obj = loadobj(s)
            obj = bartmachine.ExtendedModel(bartmachine.internal.bartmex('xdeserialize', s.Bytes), s.Classes);
        end
    end
end

function r = classesFromOne(r)
% the engine numbers the levels from 0
if isfield(r, 'class'), r.class = r.class + 1; end
end
