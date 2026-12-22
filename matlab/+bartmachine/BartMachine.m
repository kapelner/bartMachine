classdef BartMachine < handle
    %bartmachine.BartMachine A fitted BART model.
    %   Models are made by bartmachine.fit, bartmachine.load and bartmachine.fromBytes. A model does not change. It is a handle: copies are the same
    %   model, and DELETE gives its memory back.
    %
    %   New data (X in the methods) are a table or a struct with the columns of the training data by name, in any order, or a matrix with the same
    %   columns in the same order. The option 'NumThreads' of every method that predicts is the number of processors by default.
    %
    %   BartMachine properties:
    %     Classification - whether the model is a classification
    %     Classes        - the labels of the two classes; PREDICT gives the probability of the second
    %     NumTrees       - the number of trees
    %     NumSamples     - the number of posterior draws
    %     Columns        - the columns of the training data: Name and, for a factor, Levels
    %     Features       - what the trees split on
    %
    %   BartMachine methods:
    %     predict              - the posterior mean at each row
    %     predictClass         - the label of each row
    %     posterior            - every posterior draw at each row
    %     credibleIntervals    - intervals for f, or for the probability
    %     predictionIntervals  - intervals for a new response (regression)
    %     partialDependence    - the average prediction as a feature varies
    %     sigsqs               - the draws of sigma^2
    %     splitCounts          - the number of splits on each feature in each draw, or of the trees that use it
    %     inclusionProportions - the share of the splits, or of the uses by trees, on each feature
    %     splitProbabilities, splitConcentrations - what the sparse prior learned
    %     interactionCounts    - how often two features are split on in one tree
    %     convergence          - R-hat and effective sample sizes
    %     convergenceDiagnostics - R's bart_machine_convergence_diagnostics(): R-hat, ESS and Geweke z of the sampler's quantities and of f(x)
    %     leaves, sameLeaf     - the leaf of every row in every tree; where new and training rows share a leaf
    %     projectionWeights    - the weight of every training row in each prediction
    %     nodeTable            - the nodes of the trees of a posterior sample (R's extract_raw_node_data)
    %     summary              - R's summary() text of the model (disp shows it)
    %     treeDepths, treeNumNodes - the shapes of the trees
    %     samplerRecord        - sigma^2 and the acceptance of proposals by iteration
    %     plotConvergenceDiagnostics - how the sampler went
    %     plotErrorAssumptions - normality and equal variance of the residuals
    %     plotYVsYhat          - fitted against actual values, with intervals
    %     plotSigsqsHistogram  - the posterior of sigma^2
    %     plotPartialDependence - the partial dependence on a feature
    %     toBytes, save        - the model for a file, which every language reads
    %
    %   See also bartmachine.fit, bartmachine.load, bartmachine.fromBytes.

    properties (SetAccess = private)
        Classification  % true for a classification
        Classes         % the two labels, the one whose probability is predicted last; [] for a regression and for a model loaded without them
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
        function obj = BartMachine(id, classes)
            %BARTMACHINE For the functions of the toolbox: use bartmachine.fit, bartmachine.load or bartmachine.fromBytes.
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
                obj.Classes = reshape(classes, 1, 2);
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
            call = bartmachine.internal.ownOptions(varargin, struct('NumThreads', [], 'Verbose', false));
            mean = bartmachine.internal.bartmex('predict', obj.number(), bartmachine.internal.newData(obj.number(), X, obj.Info, call.Verbose), call.NumThreads);
        end

        function labels = predictClass(obj, X, varargin)
            %PREDICTCLASS The label of each row of X: Classes(2) where its probability is above 'ProbRule' (R's prob_rule_class; 0.5 by default).
            call = bartmachine.internal.ownOptions(varargin, struct('NumThreads', [], 'ProbRule', 0.5, 'Verbose', false));
            if ~obj.Classification, bartmachine.internal.fail('the model is a regression'); end
            if isempty(obj.Classes), bartmachine.internal.fail('the model was loaded without the labels of its classes: give them as ''Classes'' to load or fromBytes'); end
            p = obj.predict(X, 'NumThreads', call.NumThreads, 'Verbose', call.Verbose);
            labels = reshape(obj.Classes(1 + (p > call.ProbRule)), [], 1);
        end

        function draws = posterior(obj, X, varargin)
            %POSTERIOR Every posterior draw of f, or of the probability, at each row of X: rows x NumSamples.
            call = bartmachine.internal.ownOptions(varargin, struct('NumThreads', [], 'Verbose', false));
            draws = bartmachine.internal.bartmex('posterior', obj.number(), bartmachine.internal.newData(obj.number(), X, obj.Info, call.Verbose), call.NumThreads);
        end

        function ends = credibleIntervals(obj, X, varargin)
            %CREDIBLEINTERVALS The ends of central intervals for f, or for the probability, at each row of X: rows x 2.
            %   'ConfLevel' is 0.95 by default.
            call = bartmachine.internal.ownOptions(varargin, struct('NumThreads', [], 'ConfLevel', 0.95, 'Verbose', false));
            ends = bartmachine.internal.bartmex('credible', obj.number(), bartmachine.internal.newData(obj.number(), X, obj.Info, call.Verbose), call.NumThreads, call.ConfLevel);
        end

        function ends = predictionIntervals(obj, X, varargin)
            %PREDICTIONINTERVALS The ends of central intervals for a new response at each row of X: rows x 2 (regression).
            %   They are the exact quantiles of the posterior predictive distribution or, with 'NumDrawsPerRow', n, those of n simulated responses per row.
            %   'ConfLevel' is 0.95 by default.
            call = bartmachine.internal.ownOptions(varargin, struct('NumThreads', [], 'ConfLevel', 0.95, 'NumDrawsPerRow', 0, 'Verbose', false));
            ends = bartmachine.internal.bartmex('prediction', obj.number(), bartmachine.internal.newData(obj.number(), X, obj.Info, call.Verbose), call.NumThreads, call.ConfLevel, call.NumDrawsPerRow);
        end

        function draws = partialDependence(obj, X, feature, values, varargin)
            %PARTIALDEPENDENCE The average prediction over the rows of X if a feature had each of the values in all of them.
            %   draws = PARTIALDEPENDENCE(model, X, feature, values) is numel(values) x NumSamples, so that quantiles along a row give an interval.
            %   feature is a name or a number (from 1) of Features. For classification the averages are on the probit scale.
            call = bartmachine.internal.ownOptions(varargin, struct('NumThreads', []));
            which = bartmachine.internal.columnNumbers(feature, obj.Features, 'feature');
            if ~isscalar(which), bartmachine.internal.fail('one feature must be given'); end
            if ~(isnumeric(values) && isreal(values)), error('bartmachine:type', 'the values must be numbers'); end
            draws = bartmachine.internal.bartmex('partial', obj.number(), bartmachine.internal.toColumns(X, obj.Info), call.NumThreads, which, double(values(:)));
        end

        function draws = sigsqs(obj)
            %SIGSQS The draws of sigma^2, the variance of the errors: a column (regression; empty for classification).
            draws = bartmachine.internal.bartmex('sigsqs', obj.number());
        end

        function counts = splitCounts(obj, varargin)
            %SPLITCOUNTS The number of splits on each feature in each draw: NumSamples x features.
            %   SPLITCOUNTS(model, 'CountTrees', true) counts the trees that split on it (R's get_var_counts_over_chain(type = "trees")).
            call = bartmachine.internal.ownOptions(varargin, struct('CountTrees', false));
            counts = bartmachine.internal.bartmex('split_counts', obj.number(), logical(call.CountTrees));
        end

        function shares = inclusionProportions(obj, varargin)
            %INCLUSIONPROPORTIONS The share of all splits that are on each feature, a measure of its importance: a row, in the order of Features.
            %   INCLUSIONPROPORTIONS(model, 'CountTrees', true) takes the shares of the uses by trees (R's get_var_props_over_chain).
            call = bartmachine.internal.ownOptions(varargin, struct('CountTrees', false));
            shares = bartmachine.internal.bartmex('inclusion_shares', obj.number(), logical(call.CountTrees));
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

        function d = convergenceDiagnostics(obj, varargin)
            %CONVERGENCEDIAGNOSTICS R's bart_machine_convergence_diagnostics(), with R's defaults: a bartmachine.ConvergenceDiagnostics, which
            %   disp shows as R's print() of it.
            %   d = CONVERGENCEDIAGNOSTICS(model) checks sigma^2 (regression), k (if sampled) and the number of leaves.
            %   d = CONVERGENCEDIAGNOSTICS(model, X) also checks f(x) at 50 evenly spaced rows of X, which must be the training data (a model does
            %   not keep them). Options:
            %     'NumRows'           so many evenly spaced rows of X (50 by default with X, 0 without)
            %     'Rows'              the rows of X to check instead, from 1 as R's (and as in the results and the text)
            %     'RhatThreshold'     R-hat above it is flagged (1.01)
            %     'GewekeFrac1', 'GewekeFrac2'  the shares of the draws at the start and at the end that Geweke compares (0.1 and 0.5)
            %     'GewekeZThreshold'  |z| above it is flagged (1.96)
            %     'NumThreads'        by default the number of processors
            %   text(d, 'MaxRowsShown', n) is R's print(d, max_rows_shown = n).
            [columns, count, rows, call] = bartmachine.internal.diagnosticsCall(varargin, obj.Info);
            results = bartmachine.internal.bartmex('convergence_diagnostics', obj.number(), columns, count, rows, double(call.RhatThreshold), ...
                                                   double(call.GewekeFrac1), double(call.GewekeFrac2), double(call.GewekeZThreshold), call.NumThreads);
            d = bartmachine.ConvergenceDiagnostics(results);
        end

        function leaf = leaves(obj, X)
            %LEAVES The leaf that every row of X reaches in every tree, by its node number in the tree (that of nodeTable, from 1 for the root):
            %   an int32 array rows x NumSamples x NumTrees.
            leaf = bartmachine.internal.bartmex('leaves', obj.number(), bartmachine.internal.toColumns(X, obj.Info));
        end

        function same = sameLeaf(obj, Xtrain, Xnew)
            %SAMELEAF R's node_prediction_training_data_indices(): true where a row of Xnew and a training row reach the same leaf of a tree.
            %   same = SAMELEAF(model, Xtrain, Xnew) is a logical array of size rows of Xnew x NumSamples x NumTrees x training rows. Xtrain must
            %   be the data the model was fitted to, which a model does not keep. SAMELEAF(model, Xtrain) is of the training rows themselves.
            other = [];
            if nargin > 2 && ~isempty(Xnew), other = bartmachine.internal.toColumns(Xnew, obj.Info); end
            same = bartmachine.internal.bartmex('same_leaf', obj.number(), bartmachine.internal.toColumns(Xtrain, obj.Info), other);
        end

        function w = projectionWeights(obj, Xtrain, varargin)
            %PROJECTIONWEIGHTS R's get_projection_weights(): the weight of every training row in the prediction at every row of Xnew.
            %   w = PROJECTIONWEIGHTS(model, Xtrain, Xnew) is rows of Xnew x training rows; without Xnew, of the training rows. Xtrain must be
            %   the data the model was fitted to. PROJECTIONWEIGHTS(..., 'NumThreads', n) uses n threads.
            %   PROJECTIONWEIGHTS(..., 'RegressionKludge', true, 'Y', y), with the response y of the training data, multiplies the weights by the
            %   slope of the least-squares line of the predictions on the averages of y with these weights (regression; R's regression_kludge).
            other = [];
            if ~isempty(varargin) && ~(ischar(varargin{1}) || (exist('isstring', 'builtin') && isstring(varargin{1})))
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

        function t = nodeTable(obj, varargin)
            %NODETABLE R's extract_raw_node_data() of a posterior sample: a struct of columns with a row per node.
            %   t = NODETABLE(model, 'Sample', g) is of draw g (from 1, R's g; 1 by default). The trees come in order, and the nodes of a tree root
            %   first, the two daughters of a node next to each other. The fields: tree (from 1), node (its number in the tree, 1 for the root, as
            %   LEAVES gives it), depth (0 for the root), is_leaf, left (the node of the left daughter; the right one is the next), split_feature
            %   (from 1, in Features), split_value (rows with a value at most this go left), missing_right, leaf_value (on the scale of the trees),
            %   num_records, y_avg, posterior_mean, posterior_variance. NaN where a field does not apply.
            %   t = NODETABLE(model, Xtrain, ...) with the data the model was fitted to also gives the numbers of training records and the
            %   posterior moments of the leaves (the mean needs a model fitted with 'KeepLeafYAvg', true, which changes no draw).
            columns = [];
            if ~isempty(varargin) && ~(ischar(varargin{1}) || (exist('isstring', 'builtin') && isstring(varargin{1})))
                if ~isempty(varargin{1}), columns = bartmachine.internal.toColumns(varargin{1}, obj.Info); end
                varargin = varargin(2:end);
            end
            call = bartmachine.internal.ownOptions(varargin, struct('Sample', 1));
            t = bartmachine.internal.bartmex('node_table', obj.number(), columns, double(call.Sample));
        end

        function text = summary(obj, varargin)
            %SUMMARY R's summary() (and print()) of the model, line for line: a char array.
            %   SUMMARY(model) gives the settings, the size of the training data, the time it took, sigma^2 before and after, the split R-hat, and
            %   the in-sample errors with the tests of the residuals or, for classification, the confusion matrix. A loaded model has no in-sample
            %   information, as in R. disp(model), and typing the model's name, show it.
            %   SUMMARY(..., 'Labels', {name1, name0}) names the class whose probability is predicted and the other (R's levels coded 1 and 0);
            %   by default Classes(2) and Classes(1), or '1' and '0' for a model loaded without them. SUMMARY(..., 'ProbRule', p): the class is
            %   predicted where its probability is above p, for the confusion matrix (R's prob_rule_class, 0.5).
            call = bartmachine.internal.ownOptions(varargin, struct('Labels', [], 'ProbRule', 0.5));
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
            text = bartmachine.internal.utf8text(bartmachine.internal.bartmex('summary', obj.number(), names, double(call.ProbRule)));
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
            %   plots: 'sigsqs', 'mhAcceptance', 'numNodes', 'treeDepths'. A model that was loaded from a file has no record of its sampler.
            %   [fig, ax] = ... returns the figure and the axes.
            names = {'sigsqs', 'mhAcceptance', 'numNodes', 'treeDepths'};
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

        function [fig, ax] = plotErrorAssumptions(obj, X, y, varargin)
            %PLOTERRORASSUMPTIONS Checks of the errors of a regression (R: check_assumption_error_normality and check_assumption_homoskedasticity).
            %   PLOTERRORASSUMPTIONS(model, X, y) draws the normal QQ plot of the residuals at X, y, with the p-value of the Shapiro-Wilk test of
            %   normality, and the residuals against the fitted values, which shows whether their spread is the same everywhere.
            %   'Against', 'response' plots them against y.
            call = bartmachine.internal.ownOptions(varargin, struct('NumThreads', [], 'Against', 'fitted'));
            obj.regression('the check of the errors');
            if ~any(strcmp(call.Against, {'fitted', 'response'})), bartmachine.internal.fail('Against must be ''fitted'' or ''response'''); end
            fitted = obj.predict(X, 'NumThreads', call.NumThreads);
            actual = double(y(:));
            residuals = actual - fitted;
            against = fitted;
            if strcmp(call.Against, 'response'), against = actual; end
            parts = {describe('residuals_qq', struct('residuals', residuals)), ...
                     describe('residuals_vs', struct('x', against, 'residuals', residuals, 'x_is_fitted', strcmp(call.Against, 'fitted')))};
            [fig, ax] = bartmachine.internal.drawFigure(parts, 1);
        end

        function [fig, ax] = plotYVsYhat(obj, X, y, varargin)
            %PLOTYVSYHAT The fitted against the actual values of a regression (R: plot_y_vs_yhat).
            %   PLOTYVSYHAT(model, X, y, 'Intervals', 'credible') or 'prediction' adds intervals and whether each covers the actual value.
            %   'ConfLevel' is 0.95 by default. 'InSample', false says in the title that X, y are not the training data.
            call = bartmachine.internal.ownOptions(varargin, struct('NumThreads', [], 'Intervals', 'none', 'ConfLevel', 0.95, 'InSample', true));
            obj.regression('the plot of y against its fit');
            kind = find(strcmp(call.Intervals, {'none', 'credible', 'prediction'}), 1) - 1;
            if isempty(kind), bartmachine.internal.fail('Intervals must be ''none'', ''credible'' or ''prediction'''); end
            ends = zeros(0, 2);
            if kind == 1
                ends = obj.credibleIntervals(X, 'ConfLevel', call.ConfLevel, 'NumThreads', call.NumThreads);
            elseif kind == 2
                ends = obj.predictionIntervals(X, 'ConfLevel', call.ConfLevel, 'NumThreads', call.NumThreads);
            end
            a = struct('y', double(y(:)), 'y_hat', obj.predict(X, 'NumThreads', call.NumThreads), 'lower', ends(:, 1), 'upper', ends(:, 2), ...
                       'intervals', kind, 'conf_level', call.ConfLevel, 'in_sample', logical(call.InSample));
            [fig, ax] = bartmachine.internal.drawFigure({describe('y_vs_yhat', a)}, 1);
        end

        function [fig, ax] = plotSigsqsHistogram(obj, varargin)
            %PLOTSIGSQSHISTOGRAM The posterior draws of sigma^2 with their mean and a credible interval (R: get_sigsqs(plot_hist = TRUE)).
            %   'Sigma', true shows sigma. 'ConfLevel' is 0.95 by default.
            call = bartmachine.internal.ownOptions(varargin, struct('ConfLevel', 0.95, 'Sigma', false));
            obj.regression('the histogram of sigma^2');
            a = struct('model', obj.number(), 'conf_level', call.ConfLevel, 'sigma', logical(call.Sigma));
            [fig, ax] = bartmachine.internal.drawFigure({describe('sigsq_histogram', a)}, 1);
        end

        function [fig, ax] = plotPartialDependence(obj, X, feature, values, varargin)
            %PLOTPARTIALDEPENDENCE The partial dependence of the prediction on a feature (R: pd_plot).
            %   PLOTPARTIALDEPENDENCE(model, X, feature, values) draws the average prediction over the rows of X at each of the values, with a
            %   credible interval ('ConfLevel', 0.95 by default). R takes quantiles of the feature:
            %       values = unique(quantile(x, [0.05 0.1:0.1:0.9 0.95]));
            call = bartmachine.internal.ownOptions(varargin, struct('NumThreads', [], 'ConfLevel', 0.95));
            draws = obj.partialDependence(X, feature, values, 'NumThreads', call.NumThreads);
            which = bartmachine.internal.columnNumbers(feature, obj.Features, 'feature');
            a = struct('values', double(values(:)), 'averages', draws(:), 'num_samples', obj.NumSamples, 'conf_level', call.ConfLevel, ...
                       'feature', obj.Features{which}, 'classification', obj.Classification);
            [fig, ax] = bartmachine.internal.drawFigure({describe('partial_dependence', a)}, 1);
        end

        function bytes = toBytes(obj, version)
            %TOBYTES The model in the engine's format, which its versions for all languages read: a uint8 row.
            %   It has neither the training data nor the labels of the classes. toBytes(model, 1) writes version 1 of the format, the layout of
            %   bartMachine 2.2, for programs that read only that; the default is version 2 (compact trees). Both load.
            if nargin < 2, version = 2; end
            bytes = bartmachine.internal.bartmex('serialize', obj.number(), version);
        end

        function save(obj, path, varargin)
            %SAVE Writes toBytes(model) to a file; save(model, path, 'Version', 1) writes version 1.
            %   Note the labels of the classes, which the file does not hold, and give them to bartmachine.load.
            call = bartmachine.internal.ownOptions(varargin, struct('Version', 2));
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
                fprintf('  %s array of bartmachine.BartMachine models\n', mat2str(size(obj)));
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
