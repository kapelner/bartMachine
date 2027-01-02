classdef BartModel < bartmachine.CheckedModel
    %bartmachine.BartModel A fitted BART model.
    %   Models are made by bartmachine.bartMachine, bartmachine.bartMachineLoad and bartmachine.fromBytes. A model does not change. It is a handle: copies are the same
    %   model, and DELETE gives its memory back.
    %
    %   New data (X in the methods) are a table or a struct with the columns of the training data by name, in any order, or a matrix with the same
    %   columns in the same order. The option 'NumThreads' of every method that predicts is the number of processors by default.
    %
    %   BartModel properties:
    %     Classification - whether the model is a classification
    %     Classes        - the labels of the two classes; PREDICT gives the probability of the second
    %     NumTrees       - the number of trees
    %     NumSamples     - the number of posterior draws
    %     Columns        - the columns of the training data: Name and, for a factor, Levels
    %     Features       - what the trees split on
    %
    %   BartModel methods:
    %     predict                                 - the posterior mean at each row
    %     predictClass                            - the label of each row
    %     bartPredictForTestData                  - the predictions of rows whose response is known, with their errors
    %     bartMachineGetPosterior                 - every posterior draw at each row
    %     calcCredibleIntervals                   - intervals for f, or for the probability
    %     calcPredictionIntervals                 - intervals for a new response (regression)
    %     pdPlot                                  - the average prediction as a feature varies
    %     getSigsqs                               - the draws of sigma^2
    %     getVarCountsOverChain                   - the number of splits on each feature in each draw, or of the trees that use it
    %     getVarPropsOverChain                    - the share of the splits, or of the uses by trees, on each feature
    %     splitProbabilities, splitConcentrations - what the sparse prior learned
    %     interactionCounts                       - how often two features are split on in one tree
    %     convergence                             - R-hat and effective sample sizes
    %     bartMachineConvergenceDiagnostics       - R's bart_machine_convergence_diagnostics(): R-hat, ESS and Geweke z of the sampler's quantities and of f(x)
    %     leaves, nodePredictionTrainingDataIndices - the leaf of every row in every tree; where new and training rows share a leaf
    %     getProjectionWeights                    - the weight of every training row in each prediction
    %     extractRawNodeData                      - the nodes of the trees of a posterior sample (R's extract_raw_node_data)
    %     summary                                 - R's summary() text of the model (disp shows it)
    %     summaryValues, tidy, glance             - the numbers of R's summary(); R's tidy() and glance()
    %     checkAssumptionHomoskedasticity, checkAssumptionIndependence, checkAssumptionErrorNormality - R's tests of the assumptions about the noise (regression)
    %     checkCalibration, logPredictiveDensity, ... - R's checks of a fitted model, for the models that they take: help bartmachine.CheckedModel
    %     treeDepths, treeNumNodes                - the shapes of the trees
    %     samplerRecord                           - sigma^2 and the acceptance of proposals by iteration
    %     plotConvergenceDiagnostics              - how the sampler went
    %     plotYVsYhat                             - fitted against actual values, with intervals
    %     plotSigsqsHistogram                     - the posterior of sigma^2
    %     toBytes, bartMachineSave                - the model for a file, which every language reads
    %
    %   See also bartmachine.bartMachine, bartmachine.bartMachineLoad, bartmachine.fromBytes.

    properties (SetAccess = private)
        Classification  % true for a classification
        Classes         % the two labels, the one whose probability is predicted last; [] for a regression and for a model from a file without labels
        NumTrees        % the number of trees
        NumSamples      % the number of posterior draws
        Columns         % struct array with Name and Levels (a cellstr; {} for numbers) of the columns of the training data
        Features        % cellstr: the numeric columns, an indicator <column>_<level> per level of each factor and, with MissingIndicators, M_<feature>
    end
    properties (Hidden, SetAccess = private)
        Id = 0     % the number of the model in the MEX file; 0: deleted. (Hidden and not private, as Octave's delete cannot read private properties.)
        Info       % as the MEX file gives it
    end

    methods
        function obj = BartModel(id, classes)
            %BARTMODEL For the functions of the toolbox: use bartmachine.bartMachine, bartmachine.bartMachineLoad or bartmachine.fromBytes.
            info = bartmachine.internal.bartmex('info', id);
            obj.Id = id;
            info.column_names = bartmachine.internal.utf8text(info.column_names);
            obj.Info = info;
            obj.Classification = info.classification;
            obj.NumTrees = info.num_trees;
            obj.NumSamples = info.num_samples;
            obj.Features = bartmachine.internal.utf8text(info.features);
            levels = cellfun(@bartmachine.internal.utf8text, info.column_levels, 'UniformOutput', false);
            obj.Columns = struct('Name', info.column_names, 'Levels', levels);
            obj.Classes = [];
            if nargin > 1 && ~isempty(classes)
                if ~info.classification, bartmachine.internal.fail('a regression has no classes'); end
                if numel(classes) ~= 2 || isequal(classes(1), classes(2)), bartmachine.internal.fail('Classes must be two different labels'); end
                texts = {bartmachine.internal.labelText(classes(2)), bartmachine.internal.labelText(classes(1))};  % that coded 1 first
                bartmachine.internal.bartmex('set_labels', id, texts);  % an error if the file has others
                obj.Classes = reshape(classes, 1, 2);
            elseif ~isempty(info.labels)
                obj.Classes = reshape(bartmachine.internal.utf8text(info.labels([2 1])), 1, 2);
            end
        end

        function delete(obj)
            %DELETE Gives the memory of the model back. The model cannot be used afterwards.
            % (Id is left as it is: Octave's delete may not set properties. The MEX file refuses a number that it no longer has.)
            if obj.Id ~= 0
                bartmachine.internal.bartmex('free', obj.Id);
            end
        end

        function mean = predict(obj, X, varargin)
            %PREDICT The posterior mean at each row of X: of the response or, for classification, of the probability of Classes(2).
            %   mean = PREDICT(model, X) is a column. PREDICT(..., 'NumThreads', n) uses n threads. PREDICT(..., 'Verbose', true), as every method
            %   that predicts at new data, warns of columns and levels of factors that the training data did not have, which it ignores, as R does.
            %   PREDICT(..., 'SummarizePosteriorVia', 'median') of a regression gives the median of the posterior draws of each row, and 'mode' the peak of a kernel
            %   density of them, as R's summarize_posterior_via, in place of their 'mean'.
            call = bartmachine.internal.ownOptions(varargin, struct('NumThreads', [], 'SummarizePosteriorVia', 'mean', 'Verbose', false));
            mean = bartmachine.internal.bartmex('predict', obj.number(), bartmachine.internal.newData(obj.number(), X, obj.Info, call.Verbose), call.NumThreads, ...
                                                char(call.SummarizePosteriorVia));
        end

        function labels = predictClass(obj, X, varargin)
            %PREDICTCLASS The label of each row of X: Classes(2) where its probability is above 'ProbRuleClass' (R's prob_rule_class; 0.5 by default).
            call = bartmachine.internal.ownOptions(varargin, struct('NumThreads', [], 'ProbRuleClass', 0.5, 'Verbose', false));
            if ~obj.Classification, bartmachine.internal.fail('the model is a regression'); end
            if isempty(obj.Classes), bartmachine.internal.fail('the file of the model has no labels of its classes: give them as ''Classes'' to bartMachineLoad or fromBytes'); end
            p = obj.predict(X, 'NumThreads', call.NumThreads, 'Verbose', call.Verbose);
            labels = reshape(obj.Classes(1 + (p > call.ProbRuleClass)), [], 1);
        end

        function r = bartPredictForTestData(obj, X, y, varargin)
            %BARTPREDICTFORTESTDATA The predictions at the rows of X, whose responses y are known, and their errors (R: bart_predict_for_test_data).
            %   r = BARTPREDICTFORTESTDATA(model, X, y) for a regression has r.YHat, the predictions, r.e = y - r.YHat, and L1_err, L2_err, rmse and PseudoRsq, as
            %   bartmachine.regressionErrors gives them. For a classification, whose y are labels as Classes: r.YHat, the predicted labels,
            %   r.PHat, the probabilities of Classes(2), and counts, misclassification_error, brier_score and log_loss, as
            %   bartmachine.classificationErrors gives them; a class is predicted where its probability is above 'ProbRuleClass' (0.5).
            %   'NumThreads', 'Verbose' and 'SummarizePosteriorVia' as in predict; the errors are those of these predictions.
            call = bartmachine.internal.ownOptions(varargin, struct('NumThreads', [], 'ProbRuleClass', 0.5, 'SummarizePosteriorVia', 'mean', 'Verbose', false));
            if ~obj.Classification
                r = struct('YHat', obj.predict(X, 'NumThreads', call.NumThreads, 'SummarizePosteriorVia', call.SummarizePosteriorVia, 'Verbose', call.Verbose));
                r.e = double(y(:)) - r.YHat;
                e = bartmachine.regressionErrors(y, r.YHat);
            else
                if isempty(obj.Classes), bartmachine.internal.fail('the file of the model has no labels of its classes: give them as ''Classes'' to bartMachineLoad or fromBytes'); end
                codes = bartmachine.internal.codesOf(y, obj.Classes);
                p = obj.predict(X, 'NumThreads', call.NumThreads, 'SummarizePosteriorVia', call.SummarizePosteriorVia, 'Verbose', call.Verbose);
                r = struct('YHat', {reshape(obj.Classes(1 + (p > call.ProbRuleClass)), [], 1)}, 'PHat', p);
                e = bartmachine.classificationErrors(codes == 2, p, call.ProbRuleClass);
            end
            for name = fieldnames(e)', r.(name{1}) = e.(name{1}); end
        end

        function draws = bartMachineGetPosterior(obj, X, varargin)
            %BARTMACHINEGETPOSTERIOR Every posterior draw of f, or of the probability, at each row of X: rows x NumSamples.
            call = bartmachine.internal.ownOptions(varargin, struct('NumThreads', [], 'Verbose', false));
            draws = bartmachine.internal.bartmex('posterior', obj.number(), bartmachine.internal.newData(obj.number(), X, obj.Info, call.Verbose), call.NumThreads);
        end

        function ends = calcCredibleIntervals(obj, X, varargin)
            %CALCCREDIBLEINTERVALS The ends of central intervals for f, or for the probability, at each row of X: rows x 2.
            %   'ConfLevel' is 0.95 by default.
            call = bartmachine.internal.ownOptions(varargin, struct('NumThreads', [], 'ConfLevel', 0.95, 'Verbose', false));
            ends = bartmachine.internal.bartmex('credible', obj.number(), bartmachine.internal.newData(obj.number(), X, obj.Info, call.Verbose), call.NumThreads, call.ConfLevel);
        end

        function ends = calcPredictionIntervals(obj, X, varargin)
            %CALCPREDICTIONINTERVALS The ends of central intervals for a new response at each row of X: rows x 2 (regression).
            %   They are the exact quantiles of the posterior predictive distribution or, with 'NumDrawsPerRow', n, those of n simulated responses per row.
            %   'ConfLevel' is 0.95 by default.
            call = bartmachine.internal.ownOptions(varargin, struct('NumThreads', [], 'ConfLevel', 0.95, 'NumDrawsPerRow', 0, 'Verbose', false));
            ends = bartmachine.internal.bartmex('prediction', obj.number(), bartmachine.internal.newData(obj.number(), X, obj.Info, call.Verbose), call.NumThreads, call.ConfLevel, call.NumDrawsPerRow);
        end

        function [pd, fig, ax] = pdPlot(obj, X, j, values, varargin)
            %PDPLOT The partial dependence of the prediction on a feature (R: pd_plot): the average prediction over the rows of X if feature j had
            %   each of the values in all of them.
            %   pd = PDPLOT(model, X, j, values) returns pd.Values and pd.Averages, numel(values) x NumSamples, so that quantiles along a row
            %   give an interval, and draws the averages with a credible interval ('ConfLevel', 0.95 by default); 'Plot', false does not.
            %   [pd, fig, ax] = ... returns the figure and its axes too, [] without a plot. j is a name or a number (from 1) of Features. For
            %   classification the averages are on the probit scale. 'NumThreads'. R takes quantiles of the feature as the values:
            %       values = unique(quantile(x, [0.05 0.1:0.1:0.9 0.95]));
            call = bartmachine.internal.ownOptions(varargin, struct('NumThreads', [], 'ConfLevel', 0.95, 'Plot', true));
            which = bartmachine.internal.columnNumbers(j, obj.Features, 'feature');
            if ~isscalar(which), bartmachine.internal.fail('one feature must be given'); end
            if ~(isnumeric(values) && isreal(values)), error('bartmachine:type', 'the values must be numbers'); end
            draws = bartmachine.internal.bartmex('partial', obj.number(), bartmachine.internal.toColumns(X, obj.Info), call.NumThreads, which, double(values(:)));
            pd = struct('Values', double(values(:)), 'Averages', draws);
            [fig, ax] = deal([]);
            if ~call.Plot, return, end
            a = struct('values', pd.Values, 'averages', draws(:), 'num_samples', obj.NumSamples, 'conf_level', call.ConfLevel, ...
                       'feature', obj.Features{which}, 'classification', obj.Classification);
            [fig, ax] = bartmachine.internal.drawFigure({describe('partial_dependence', a)}, 1);
        end

        function draws = getSigsqs(obj)
            %GETSIGSQS The draws of sigma^2, the variance of the errors: a column (regression; empty for classification).
            draws = bartmachine.internal.bartmex('sigsqs', obj.number());
        end

        function counts = getVarCountsOverChain(obj, varargin)
            %GETVARCOUNTSOVERCHAIN The number of splits on each feature in each draw: NumSamples x features.
            %   GETVARCOUNTSOVERCHAIN(model, 'Type', 'trees') counts the trees that split on it (R's get_var_counts_over_chain(type = "trees")).
            call = bartmachine.internal.ownOptions(varargin, struct('Type', 'splits'));
            counts = bartmachine.internal.bartmex('split_counts', obj.number(), bartmachine.internal.choice(call.Type, {'splits', 'trees'}, 'Type') == 1);
        end

        function shares = getVarPropsOverChain(obj, varargin)
            %GETVARPROPSOVERCHAIN The share of all splits that are on each feature, a measure of its importance: a row, in the order of Features.
            %   GETVARPROPSOVERCHAIN(model, 'Type', 'trees') takes the shares of the uses by trees (R's get_var_props_over_chain).
            call = bartmachine.internal.ownOptions(varargin, struct('Type', 'splits'));
            shares = bartmachine.internal.bartmex('inclusion_shares', obj.number(), bartmachine.internal.choice(call.Type, {'splits', 'trees'}, 'Type') == 1);
        end

        function p = splitProbabilities(obj)
            %SPLITPROBABILITIES The posterior means of the probabilities with which the sparse prior ('Sparse') proposes each feature for a split
            %   (R's fit$split_probs): a row, in the order of Features. An error for a model without that prior, and for a loaded one, as the file
            %   does not hold them.
            p = bartmachine.internal.bartmex('split_prior', obj.number());
        end

        function c = splitConcentrations(obj)
            %SPLITCONCENTRATIONS The draws of the concentration of the Dirichlet distribution of splitProbabilities (R's fit$split_concentrations)
            %   after every iteration, the burn-in included: (NumIterations + 1) x NumChains, the first row being the start.
            [~, c] = bartmachine.internal.bartmex('split_prior', obj.number());
        end

        function counts = interactionCounts(obj)
            %INTERACTIONCOUNTS How many trees split on one feature below a split on the other: features x features, upper triangle.
            counts = bartmachine.internal.bartmex('interaction_counts', obj.number());
        end

        function c = convergence(obj)
            %CONVERGENCE Whether the chains agree and how many independent draws they are worth.
            %   A struct with Rhat (split R-hat, close to 1 if the chains agree), EssBulk and EssTail (effective sample sizes, for means and for the
            %   ends of intervals), of the draws of sigma^2 or, for classification, of the number of leaves. NaN where they cannot be computed.
            v = bartmachine.internal.bartmex('convergence', obj.number());
            c = struct('Rhat', v(1), 'EssBulk', v(2), 'EssTail', v(3));
        end

        function d = bartMachineConvergenceDiagnostics(obj, varargin)
            %BARTMACHINECONVERGENCEDIAGNOSTICS R's bart_machine_convergence_diagnostics(), with R's defaults: a bartmachine.ConvergenceDiagnostics, which
            %   disp shows as R's print() of it.
            %   d = BARTMACHINECONVERGENCEDIAGNOSTICS(model) checks sigma^2 (regression), k (if sampled) and the number of leaves.
            %   d = BARTMACHINECONVERGENCEDIAGNOSTICS(model, X) also checks f(x) at 50 evenly spaced rows of X, which must be the training data (a model does
            %   not keep them). Options:
            %     'NumRows'           so many evenly spaced rows of X (50 by default with X, 0 without)
            %     'Rows'              the rows of X to check instead, from 1 as R's (and as in the results and the text)
            %     'RhatThreshold'     R-hat above it is flagged (1.01)
            %     'GewekeFrac1', 'GewekeFrac2'  the shares of the draws at the start and at the end that Geweke compares (0.1 and 0.5)
            %     'GewekeZThreshold'  |z| above it is flagged (1.96)
            %     'NumThreads'        by default the number of processors
            %   text(d, 'MaxRowsShown', n) is R's print(d, max_rows_shown = n).
            %
            %   R-hat above 1.01 is usual for BART: with 4 chains of the default length,
            %   the largest one was typically 1.3 to 1.8 in regressions on real data and
            %   1.15 in binary classification. No value separates good fits from bad ones.
            %   Worry if the predictions, or their error out of sample, change from seed
            %   to seed; then use more chains or draws.
            [columns, count, rows, call] = bartmachine.internal.diagnosticsCall(varargin, obj.Info);
            results = bartmachine.internal.bartmex('convergence_diagnostics', obj.number(), columns, count, rows, double(call.RhatThreshold), ...
                                                   double(call.GewekeFrac1), double(call.GewekeFrac2), double(call.GewekeZThreshold), call.NumThreads);
            d = bartmachine.ConvergenceDiagnostics(results);
        end

        function leaf = leaves(obj, X)
            %LEAVES The leaf that every row of X reaches in every tree, by its node number in the tree (that of extractRawNodeData, from 1 for the root):
            %   an int32 array rows x NumSamples x NumTrees.
            leaf = bartmachine.internal.bartmex('leaves', obj.number(), bartmachine.internal.toColumns(X, obj.Info));
        end

        function same = nodePredictionTrainingDataIndices(obj, Xtrain, Xnew)
            %NODEPREDICTIONTRAININGDATAINDICES R's node_prediction_training_data_indices(): true where a row of Xnew and a training row reach the same leaf of a tree.
            %   same = NODEPREDICTIONTRAININGDATAINDICES(model, Xtrain, Xnew) is a logical array of size rows of Xnew x NumSamples x NumTrees x training rows. Xtrain must
            %   be the data the model was fitted to, which a model does not keep. NODEPREDICTIONTRAININGDATAINDICES(model, Xtrain) is of the training rows themselves.
            other = [];
            if nargin > 2 && ~isempty(Xnew), other = bartmachine.internal.toColumns(Xnew, obj.Info); end
            same = bartmachine.internal.bartmex('same_leaf', obj.number(), bartmachine.internal.toColumns(Xtrain, obj.Info), other);
        end

        function w = getProjectionWeights(obj, Xtrain, varargin)
            %GETPROJECTIONWEIGHTS R's get_projection_weights(): the weight of every training row in the prediction at every row of Xnew.
            %   w = GETPROJECTIONWEIGHTS(model, Xtrain, Xnew) is rows of Xnew x training rows; without Xnew, of the training rows. Xtrain must be
            %   the data the model was fitted to. GETPROJECTIONWEIGHTS(..., 'NumThreads', n) uses n threads.
            %   GETPROJECTIONWEIGHTS(..., 'RegressionKludge', true, 'Y', y), with the response y of the training data, multiplies the weights by the
            %   slope of the least-squares line of the predictions on the averages of y with these weights (regression; R's regression_kludge).
            other = [];
            if ~isempty(varargin) && ~(ischar(varargin{1}) || (isa(varargin{1}, 'string')))
                if ~isempty(varargin{1}), other = bartmachine.internal.toColumns(varargin{1}, obj.Info); end
                varargin = varargin(2:end);
            end
            call = bartmachine.internal.ownOptions(varargin, struct('NumThreads', [], 'RegressionKludge', false, 'Y', []));
            y = [];
            if call.RegressionKludge
                y = double(call.Y(:));
                if isempty(y), bartmachine.internal.fail('RegressionKludge needs Y, the response of the training data'); end
            end
            w = bartmachine.internal.bartmex('projection_weights', obj.number(), bartmachine.internal.toColumns(Xtrain, obj.Info), other, call.NumThreads, y);
        end

        function t = extractRawNodeData(obj, varargin)
            %EXTRACTRAWNODEDATA R's extract_raw_node_data() of a posterior sample: a struct of columns with a row per node.
            %   t = EXTRACTRAWNODEDATA(model, 'G', g) is of draw g (from 1, R's g; 1 by default). The trees come in order, and the nodes of a tree root
            %   first, the two daughters of a node next to each other. The fields: tree (from 1), node (its number in the tree, 1 for the root, as
            %   LEAVES gives it), depth (0 for the root), is_leaf, left (the node of the left daughter; the right one is the next), split_feature
            %   (from 1, in Features), split_value (rows with a value at most this go left), missing_right, leaf_value (on the scale of the trees),
            %   num_records, y_avg, posterior_mean, posterior_variance. NaN where a field does not apply.
            %   t = EXTRACTRAWNODEDATA(model, Xtrain, ...) with the data the model was fitted to also gives the numbers of training records and the
            %   posterior moments of the leaves (the mean needs a model fitted with 'KeepLeafYAvg', true, which changes no draw).
            columns = [];
            if ~isempty(varargin) && ~(ischar(varargin{1}) || (isa(varargin{1}, 'string')))
                if ~isempty(varargin{1}), columns = bartmachine.internal.toColumns(varargin{1}, obj.Info); end
                varargin = varargin(2:end);
            end
            call = bartmachine.internal.ownOptions(varargin, struct('G', 1));
            t = bartmachine.internal.bartmex('node_table', obj.number(), columns, double(call.G));
        end

        function text = summary(obj, varargin)
            %SUMMARY R's summary() (and print()) of the model, line for line: a char array.
            %   SUMMARY(model) gives the settings, the size of the training data, the time it took, sigma^2 before and after, the largest split R-hat of f(x) at 50 training rows, and
            %   the in-sample errors with the tests of the residuals or, for classification, the confusion matrix. A loaded model has no in-sample
            %   information, as in R. disp(model), and typing the model's name, show it.
            %   SUMMARY(..., 'Labels', {name1, name0}) names the class whose probability is predicted and the other (R's levels coded 1 and 0);
            %   by default Classes(2) and Classes(1), or '1' and '0' for a model without them. SUMMARY(..., 'ProbRuleClass', p): the class is
            %   predicted where its probability is above p, for the confusion matrix (R's prob_rule_class, 0.5).
            %   SUMMARY(..., 'NewData', X, 'NewY', y), with rows that the model was not fitted to (this is not checked) and their responses, also gives the
            %   held-out errors, as R: the RMSE and the coverage of the 95% prediction intervals or, for classification, the share misclassified and the
            %   Brier score.
            call = bartmachine.internal.ownOptions(varargin, struct('Labels', [], 'ProbRuleClass', 0.5, 'NewData', [], 'NewY', [], 'NumThreads', []));
            errors = bartmachine.internal.heldOut(obj, call, 'held_out', obj.number(), obj.Info, double(call.ProbRuleClass));
            names = {};
            if ~isempty(call.Labels)
                labels = call.Labels;
                if ~iscell(labels), labels = num2cell(labels); end
                if numel(labels) ~= 2, error('bartmachine:value', 'Labels must be the names of the two classes'); end
                names = cellfun(@bartmachine.internal.labelText, labels(:)', 'UniformOutput', false);
            elseif obj.Classification && ~isempty(obj.Classes)
                classes = obj.Classes;
                if ~iscell(classes), classes = num2cell(classes); end
                names = {bartmachine.internal.labelText(classes{2}), bartmachine.internal.labelText(classes{1})};
            end
            text = bartmachine.internal.utf8text(bartmachine.internal.bartmex('summary', obj.number(), names, double(call.ProbRuleClass)));
            text = bartmachine.internal.withHeldOut(text, errors);
        end

        function s = summaryValues(obj, varargin)
            %SUMMARYVALUES The numbers of summary, unrounded, as a struct with the names of the list that R's summary() returns.
            %   version, pred_type, rhat_of (what rhat is of: 'f(x)' at 50 training rows; rhat is NaN for a loaded model), n, p (the features), num_trees, num_burn_in, num_samples,
            %   num_chains, num_cores, thin, time_to_build (seconds), use_missing_data, rhat, sampling_error (that of the mean prediction, as a share of the variance of the response;
            %   NaN with one chain, a censored response or a loaded model) and, if it was sampled, k (mean and 95% interval);
            %   regression: sig_sq_est, sigsq_mean (of a heteroskedastic model NaN, and then noise_sd_min, noise_sd_median, noise_sd_max: the
            %   smallest, median and largest posterior mean of s(x), the standard deviation of the noise, over the training rows), L1_err, L2_err, rmse,
            %   PseudoRsq, normality_p_val, zero_mean_p_val; classification:
            %   confusion_matrix (3 x 3: the actual classes in rows, the one whose probability is predicted first, the shares of errors in the
            %   margins; 'ProbRuleClass' is its cut-off, 0.5) and misclassification_error. What a loaded model does not know is NaN or not there, as in R.
            %   With 'NewData' and 'NewY', as for summary, also held_out_n and held_out_rmse, held_out_coverage or, for classification,
            %   held_out_misclassification_error, held_out_brier_score.
            call = bartmachine.internal.ownOptions(varargin, struct('ProbRuleClass', 0.5, 'NewData', [], 'NewY', [], 'NumThreads', []));
            errors = bartmachine.internal.heldOut(obj, call, 'held_out', obj.number(), obj.Info, double(call.ProbRuleClass));
            of = {'pred_type', 'regression', 'rhat_of', 'f(x)'};
            if obj.Classification, of{2} = 'classification'; end
            s = bartmachine.internal.summaryList(bartmachine.internal.bartmex('summary_values', obj.number(), double(call.ProbRuleClass)), of{:});
            s = bartmachine.internal.withHeldOut(s, errors);
        end

        function t = tidy(obj, varargin)
            %TIDY R's tidy(): a row per feature, the most used first, with term, inclusion_proportion and count (a table in MATLAB, in Octave a struct
            %   of columns). TIDY(model, 'Type', 'trees') counts the trees that use the feature and not its splits.
            call = bartmachine.internal.ownOptions(varargin, struct('Type', 'splits'));
            shares = getVarPropsOverChain(obj, 'Type', call.Type);
            counts = sum(double(getVarCountsOverChain(obj, 'Type', call.Type)), 1);
            [~, order] = sort(-shares(:));   % stable: ties in the order of the features
            t = bartmachine.internal.asTable(struct('term', {reshape(obj.Features(order), [], 1)}, 'inclusion_proportion', reshape(shares(order), [], 1), ...
                                                    'count', reshape(counts(order), [], 1)));
        end

        function g = glance(obj)
            %GLANCE R's glance(): a struct with pred_type, nobs, num_predictors, num_trees, num_samples, num_chains, rhat and sigma, rmse, r_squared
            %   (regression) or misclassification_error. NaN: not known, such as of a loaded model.
            g = bartmachine.internal.glanceOf(summaryValues(obj));
        end

        function [check, fig, ax] = checkAssumptionHomoskedasticity(obj, X, varargin)
            %CHECKASSUMPTIONHOMOSKEDASTICITY R's check_assumption_homoskedasticity(): whether the noise of a regression has the same variance everywhere.
            %   check = CHECKASSUMPTIONHOMOSKEDASTICITY(model, X), with the training data X, has the Table of the tests (test, statistic, df (NaN: none),
            %   p_value, n), the Residuals that were tested and the Fitted values. Small p-values say that the variance is not constant;
            %   bartmachine.bartMachineExtended with 'Heteroskedastic', true then models it. The model must have been fitted, not loaded. Options:
            %     'Tests'            of 'breusch_pagan' (the squared residuals on the predictors, by least squares), 'white' (on the fitted values
            %                        and their squares) and 'bart' (a BART model of them, compared with those of permutations); by default all
            %     'Residuals'        'in_sample' (the default), or 'out_of_fold' for those of models of 'KFolds' (5) folds, which reject too often
            %     'NumPermutations'  of the test 'bart' (50), whose models have 'NumTrees' (20) trees
            %     'Seed'             of the folds and of the test 'bart'
            %     'NumThreads', 'Progress'  as of bartmachine.bartMachine
            %     'Plot'             true (the default) draws the residuals that were tested against their fitted values or, with 'HeteroPlot', 'ys', against the
            %                        responses ('yhats' is the default); [check, fig, ax] = ... returns the figure and its axes, [] without a plot
            call = bartmachine.internal.ownOptions(varargin, struct('Plot', true, 'HeteroPlot', 'yhats', 'Tests', [], 'Residuals', 'in_sample', 'KFolds', 5, 'NumPermutations', 50, ...
                                                                    'NumTrees', 20, 'Seed', [], 'NumThreads', [], 'Progress', []));
            o = bartmachine.internal.checkOptions(call, {'breusch_pagan', 'white', 'bart'});
            o.num_folds = 0;
            if bartmachine.internal.choice(call.Residuals, {'in_sample', 'out_of_fold'}, 'Residuals') == 1
                o.num_folds = double(call.KFolds);
                if ~(o.num_folds >= 2), bartmachine.internal.fail('KFolds must be at least 2'); end
            end
            against_y = bartmachine.internal.choice(call.HeteroPlot, {'yhats', 'ys'}, 'HeteroPlot') == 1;
            columns = bartmachine.internal.toColumns(X, obj.Info);
            check = bartmachine.internal.checkOf(bartmachine.internal.bartmex('check_homoskedasticity', obj.number(), columns, call.NumThreads, o), false);
            [fig, ax] = deal([]);
            if ~call.Plot, return, end
            residuals = check.Residuals;  % those that were tested, also when they are out of fold, as in R
            against = check.Fitted;
            if against_y, against = against + residuals; end
            part = describe('residuals_vs', struct('x', against, 'residuals', residuals, 'x_is_fitted', ~against_y));
            [fig, ax] = bartmachine.internal.drawFigure({part}, 1);
        end

        function check = checkAssumptionIndependence(obj, varargin)
            %CHECKASSUMPTIONINDEPENDENCE R's check_assumption_independence(): whether the noise of the rows of a regression is independent.
            %   check = CHECKASSUMPTIONINDEPENDENCE(model, ...) tests it along the structures that are given (at least one), and gives the Table of the tests
            %   (test, structure, statistic, df (NaN: none), p_value, n) and the Residuals. Small p-values say that it is not. The model must have
            %   been fitted, not loaded. Options:
            %     'Order'            a number per row of the training data, by which they are sorted, such as the time: the tests 'ljung_box',
            %                        'durbin_watson', 'bart_order'
            %     'Groups'           the group of each row (texts or numbers), such as the person or the site: 'groups' (the intraclass
            %                        correlation), 'bart_groups'
            %     'Coordinates'      rows x dimensions, such as the place: 'morans_i', 'bart_coordinates'
            %     'Tests'            some of these; by default every one that the structures allow
            %     'MaxLag'           of the Ljung-Box test; by default the smaller of 10 and a fifth of the number of rows
            %     'KNeighbors'       the nearest neighbours of a row, for Moran's I (8)
            %     'NumPermutations'  of the Durbin-Watson, the group and Moran's I tests (199)
            %     'BartPermutations' the permuted fits of each 'bart_...' test (39), whose models have 'NumTrees' (20) trees
            %     'Seed', 'NumThreads', 'Progress'
            call = bartmachine.internal.ownOptions(varargin, struct('Order', [], 'Groups', [], 'Coordinates', [], 'Tests', [], 'MaxLag', [], ...
                                                                    'KNeighbors', 8, 'NumPermutations', 199, 'BartPermutations', 39, 'NumTrees', 20, ...
                                                                    'Seed', [], 'NumThreads', [], 'Progress', []));
            [names, structures] = bartmachine.internal.assumptionTests();
            o = bartmachine.internal.checkOptions(call, names(~cellfun(@isempty, structures)));
            o.max_lag = 0;
            if ~isempty(call.MaxLag)
                o.max_lag = double(call.MaxLag);
                if ~(o.max_lag >= 1), bartmachine.internal.fail('MaxLag must be at least 1'); end
            end
            o.k_neighbors = double(call.KNeighbors);
            o.bart_permutations = double(call.BartPermutations);
            if ~isempty(call.Order), o.order = double(call.Order(:)); end
            if ~isempty(call.Groups)
                [labels, ~] = bartmachine.internal.textColumn(call.Groups);
                if iscell(labels)
                    absent = cellfun(@isempty, labels);
                else
                    labels = double(call.Groups(:));
                    absent = isnan(labels);
                end
                if any(absent), bartmachine.internal.fail('Groups must not have missing values'); end
                [~, ~, codes] = unique(labels);   % sorted: numbers by value, texts by their characters
                o.group = double(codes(:)) - 1;
            end
            if ~isempty(call.Coordinates), o.coordinates = double(call.Coordinates); end
            rows = bartmachine.internal.bartmex('num_rows', obj.number());
            for name = {'order', 'group', 'coordinates'}
                if rows > 0 && isfield(o, name{1}) && size(o.(name{1}), 1) ~= rows
                    bartmachine.internal.fail('the %s must have a value for each of the %d training rows', name{1}, rows);
                end
            end
            check = bartmachine.internal.checkOf(bartmachine.internal.bartmex('check_independence', obj.number(), call.NumThreads, o), true);
        end

        function [check, fig, ax] = checkAssumptionErrorNormality(obj, varargin)
            %CHECKASSUMPTIONERRORNORMALITY The tests of R's check_assumption_error_normality(), of the in-sample residuals of a regression.
            %   check.Table has a row for Shapiro and Wilk's test of normal noise ('shapiro_wilk') and one for the t-test of a mean of zero
            %   ('t_test_mean_zero'); check.Residuals are the residuals. The model must have been fitted, not loaded.
            %   It draws their normal QQ plot, with the p-value of the first test; 'Plot', false does not. [check, fig, ax] = ... returns the figure
            %   and its axes, [] without a plot.
            call = bartmachine.internal.ownOptions(varargin, struct('Plot', true));
            check = bartmachine.internal.checkOf(bartmachine.internal.bartmex('check_error_normality', obj.number()), false);
            [fig, ax] = deal([]);
            if call.Plot, [fig, ax] = bartmachine.internal.drawFigure({describe('residuals_qq', struct('residuals', check.Residuals))}, 1); end
        end

        function depths = treeDepths(obj)
            %TREEDEPTHS The depth of the deepest leaf of every tree: NumSamples x NumTrees.
            depths = bartmachine.internal.bartmex('tree_shapes', obj.number());
        end

        function counts = treeNumNodes(obj)
            %TREENUMNODES The number of nodes of every tree: NumSamples x NumTrees.
            [~, counts] = bartmachine.internal.bartmex('tree_shapes', obj.number());
        end

        function record = samplerRecord(obj)
            %SAMPLERRECORD What the sampler did in every iteration, the burn-in included.
            %   A struct with NumIterations (of each chain), NumChains, NumBurnIn, Thin, and the matrices Sigsqs (regression) and Acceptance, the share
            %   of the trees whose proposal was accepted: (NumIterations + 1) x NumChains, the first row being the start. A model that was loaded
            %   from a file has no record: NumIterations is 0 and the matrices are empty.
            record = bartmachine.internal.bartmex('record', obj.number());
        end

        function [fig, ax] = plotConvergenceDiagnostics(obj, plots)
            %PLOTCONVERGENCEDIAGNOSTICS How the sampler went (R: plot_convergence_diagnostics).
            %   PLOTCONVERGENCEDIAGNOSTICS(model) draws sigma^2 by iteration (regression), the share of the trees whose proposals were accepted,
            %   and the numbers of nodes and the depths of the trees. PLOTCONVERGENCEDIAGNOSTICS(model, plots) draws those named in the cell
            %   plots: 'sigsqs', 'mh_acceptance', 'num_nodes', 'tree_depths' (R's plots). A model that was loaded from a file has no record of its sampler.
            %   [fig, ax] = ... returns the figure and the axes.
            names = {'sigsqs', 'mh_acceptance', 'num_nodes', 'tree_depths'};
            kinds = {'sigsq_trace', 'acceptance', 'tree_num_nodes', 'tree_depths'};
            if nargin < 2, plots = names; end
            if ischar(plots), plots = {plots}; end
            [known, which] = ismember(lower(plots), lower(names));
            if ~all(known), bartmachine.internal.fail('there is no plot %s: they are %s', plots{find(~known, 1)}, strjoin(names, ', ')); end
            if obj.Classification, which = which(which ~= 1); end
            if isempty(which), bartmachine.internal.fail('a classification has no sigma^2 to plot'); end
            a = struct('model', obj.number());
            parts = cellfun(@(kind) describe(kind, a), kinds(which), 'UniformOutput', false);
            [fig, ax] = bartmachine.internal.drawFigure(parts, min(2, numel(parts)));
        end

        function [fig, ax] = plotYVsYhat(obj, X, y, varargin)
            %PLOTYVSYHAT The fitted against the actual values of a regression (R: plot_y_vs_yhat).
            %   PLOTYVSYHAT(model, X, y, 'Intervals', 'credible') or 'prediction' (R's credible_intervals and prediction_intervals) adds intervals and whether each covers the actual value.
            %   'ConfLevel' is 0.95 by default. 'InSample', false says in the title that X, y are not the training data.
            call = bartmachine.internal.ownOptions(varargin, struct('NumThreads', [], 'Intervals', 'none', 'ConfLevel', 0.95, 'InSample', true));
            obj.regression('the plot of y against its fit');
            kind = bartmachine.internal.choice(call.Intervals, {'none', 'credible', 'prediction'}, 'Intervals');
            ends = zeros(0, 2);
            if kind == 1
                ends = obj.calcCredibleIntervals(X, 'ConfLevel', call.ConfLevel, 'NumThreads', call.NumThreads);
            elseif kind == 2
                ends = obj.calcPredictionIntervals(X, 'ConfLevel', call.ConfLevel, 'NumThreads', call.NumThreads);
            end
            a = struct('y', double(y(:)), 'y_hat', obj.predict(X, 'NumThreads', call.NumThreads), 'lower', ends(:, 1), 'upper', ends(:, 2), ...
                       'intervals', kind, 'conf_level', call.ConfLevel, 'in_sample', logical(call.InSample));
            [fig, ax] = bartmachine.internal.drawFigure({describe('y_vs_yhat', a)}, 1);
        end

        function [fig, ax] = plotSigsqsHistogram(obj, varargin)
            %PLOTSIGSQSHISTOGRAM The posterior draws of sigma^2 with their mean and a credible interval (R: get_sigsqs(plot_hist = TRUE)).
            %   'PlotSigma', true shows sigma. 'ConfLevel' is 0.95 by default.
            call = bartmachine.internal.ownOptions(varargin, struct('ConfLevel', 0.95, 'PlotSigma', false));
            obj.regression('the histogram of sigma^2');
            a = struct('model', obj.number(), 'conf_level', call.ConfLevel, 'sigma', logical(call.PlotSigma));
            [fig, ax] = bartmachine.internal.drawFigure({describe('sigsq_histogram', a)}, 1);
        end

        function bytes = toBytes(obj, version)
            %TOBYTES The model in the engine's format, which its versions for all languages read: a uint8 row.
            %   It has the labels of the classes, as text, but not the training data. toBytes(model, version) writes that version of the format: 1 is the
            %   layout of bartMachine 2.2, for programs that read only that, and 2 has compact trees; neither holds labels. The default (0) is that which
            %   holds all of the model: 3 for a classification with labels, else 2. All of them load.
            if nargin < 2, version = 0; end
            bytes = bartmachine.internal.bartmex('serialize', obj.number(), version);
        end

        function bartMachineSave(obj, path, varargin)
            %BARTMACHINESAVE Writes toBytes(model) to a file; bartMachineSave(model, path, 'Version', 1) writes version 1.
            %   Labels that are not texts come back as texts, 1 as '1', unless they are given to bartmachine.bartMachineLoad.
            call = bartmachine.internal.ownOptions(varargin, struct('Version', 0));
            bytes = obj.toBytes(call.Version);
            file = fopen(path, 'w');
            if file < 0, error('bartmachine:file', 'cannot write %s', path); end
            fwrite(file, bytes, 'uint8');
            fclose(file);
        end

        function s = saveobj(obj)
            %SAVEOBJ For MATLAB's save: the bytes of the model and its classes.
            s = struct('Bytes', obj.toBytes(), 'Classes', {obj.Classes});
        end

        function disp(obj)
            %DISP Shows R's print() of the model: its summary.
            if ~isscalar(obj)
                fprintf('  %s array of bartmachine.BartModel models\n', mat2str(size(obj)));
                return
            end
            fprintf('%s', obj.summary());
        end
    end

    methods (Static)
        function obj = loadobj(s)
            %LOADOBJ For MATLAB's load.
            obj = bartmachine.fromBytes(s.Bytes, 'Classes', s.Classes);
        end
    end

    methods (Access = private)
        function id = number(obj)
            id = obj.Id;
        end

        function regression(obj, what)
            if obj.Classification, bartmachine.internal.fail('%s is for regression models', what); end
        end
    end
end

function json = describe(kind, a)
% The description of a figure of the engine
json = bartmachine.internal.utf8text(bartmachine.internal.bartmex('figure', kind, a));
end
