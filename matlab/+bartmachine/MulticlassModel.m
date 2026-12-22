classdef MulticlassModel < handle
    %bartmachine.MulticlassModel A model of three or more classes (R: bartMachine with a factor of more than two levels).
    %   Made by bartmachine.fitMulticlass, bartmachine.fit (with more than two classes in y), bartmachine.load and bartmachine.fromBytes. The file holds
    %   the labels of the classes (as texts), so a loaded model has them. New data are as for bartmachine.BartMachine. A model is a handle; DELETE
    %   gives its memory back.
    %
    %   MulticlassModel properties:
    %     Classes        - the labels of the classes, in the order of the columns of the probabilities
    %     Method         - 'sequential', 'probit_independent' or 'probit'
    %     Kind           - 'multiclass_' followed by the method
    %     NumClasses, NumSamples, NumTrees (of every forest), Columns, Features
    %     ClassOrder     - the class of every forest, then the last class
    %     ReferenceClass - probit: the class whose utility is 0; else []
    %
    %   MulticlassModel methods:
    %     predict            - the posterior mean probability of each class: rows x classes
    %     predictClass       - the most probable class of each row
    %     posterior          - every draw of the probabilities: rows x draws x classes
    %     credibleIntervals  - rows x 2 x classes
    %     partialDependence, plotPartialDependence - the average probability of every class as a feature varies
    %     varImportance      - the share of the splits of every forest on each feature
    %     convergenceDiagnostics - R-hat, ESS and Geweke z of the leaves and of the class probabilities
    %     errors             - counts, misclassified, brier and log_loss of probabilities for classes
    %     summary            - R's summary() text of the model (disp shows it)
    %     fitResults         - what only fitting gives (empty after loading)
    %     covariances        - probit: the covariance of the utilities of every draw
    %     toBytes, save      - the model for a file, which R and every language read

    properties (SetAccess = private)
        Classes
        Method
        Kind
        NumClasses
        NumSamples
        NumTrees
        Columns
        Features
        ClassOrder
        ReferenceClass
    end
    properties (Hidden, SetAccess = private)
        Id = 0
        Info
    end

    methods
        function obj = MulticlassModel(id, labels)
            %MULTICLASSMODEL For the functions of the toolbox: use bartmachine.fitMulticlass, bartmachine.load or bartmachine.fromBytes.
            info = bartmachine.internal.bartmex('minfo', id);
            obj.Id = id;
            info.column_names = bartmachine.internal.utf8text(info.column_names);
            obj.Info = info;
            if nargin < 2 || isempty(labels)
                labels = bartmachine.internal.utf8text(info.class_labels);
            end
            obj.Classes = labels;
            methods = {'sequential', 'probit_independent', 'probit'};
            obj.Method = methods{info.method + 1};
            obj.Kind = bartmachine.internal.utf8text(info.kind_name);
            obj.NumClasses = info.num_classes;
            obj.NumSamples = info.num_samples;
            obj.NumTrees = info.num_trees;
            obj.Features = bartmachine.internal.utf8text(info.features);
            levels = cellfun(@bartmachine.internal.utf8text, info.column_levels, 'UniformOutput', false);
            obj.Columns = struct('Name', info.column_names, 'Levels', levels);
            obj.ClassOrder = labels(info.class_order);
            obj.ReferenceClass = [];
            if info.reference_class > 0, obj.ReferenceClass = labels(info.reference_class); end
            if iscell(obj.ReferenceClass), obj.ReferenceClass = obj.ReferenceClass{1}; end
        end

        function delete(obj)
            if obj.Id ~= 0
                bartmachine.internal.bartmex('mfree', obj.Id);
            end
        end

        function p = predict(obj, X, varargin)
            %PREDICT The posterior mean probability of each class: rows x classes. 'NumThreads'; 'Verbose', true, here and
            %   in the other methods for new data, warns of columns and levels that the training data did not have, as R does.
            call = bartmachine.internal.ownOptions(varargin, struct('NumThreads', [], 'Verbose', false));
            p = bartmachine.internal.bartmex('mprobabilities', obj.Id, bartmachine.internal.newData(obj.Id, X, obj.Info, call.Verbose), call.NumThreads);
        end

        function labels = predictClass(obj, X, varargin)
            %PREDICTCLASS The most probable class of each row.
            [~, best] = max(obj.predict(X, varargin{:}), [], 2);
            labels = reshape(obj.Classes(best), [], 1);
        end

        function draws = posterior(obj, X, varargin)
            %POSTERIOR Every posterior draw of the probabilities: rows x NumSamples x classes.
            call = bartmachine.internal.ownOptions(varargin, struct('NumThreads', [], 'Verbose', false));
            [~, draws] = bartmachine.internal.bartmex('mprobabilities', obj.Id, bartmachine.internal.newData(obj.Id, X, obj.Info, call.Verbose), call.NumThreads);
        end

        function ends = credibleIntervals(obj, X, varargin)
            %CREDIBLEINTERVALS The ends of central intervals for each class probability: rows x 2 x classes. 'ConfLevel' (0.95), 'NumThreads'.
            call = bartmachine.internal.ownOptions(varargin, struct('ConfLevel', 0.95, 'NumThreads', [], 'Verbose', false));
            ends = bartmachine.internal.bartmex('mintervals', obj.Id, bartmachine.internal.newData(obj.Id, X, obj.Info, call.Verbose), call.NumThreads, call.ConfLevel);
        end

        function draws = partialDependence(obj, X, feature, values, varargin)
            %PARTIALDEPENDENCE The average probability of every class over the rows of X if a feature had each of the values in all of them.
            %   draws = PARTIALDEPENDENCE(model, X, feature, values) is numel(values) x NumSamples x classes, as R's pd_plot() of such a model has them.
            %   feature is a name or a number (from 1) of Features. 'NumThreads'.
            call = bartmachine.internal.ownOptions(varargin, struct('NumThreads', []));
            which = bartmachine.internal.columnNumbers(feature, obj.Features, 'feature');
            if ~isscalar(which), bartmachine.internal.fail('one feature must be given'); end
            if ~(isnumeric(values) && isreal(values)), error('bartmachine:type', 'the values must be numbers'); end
            draws = bartmachine.internal.bartmex('mpartial', obj.Id, bartmachine.internal.toColumns(X, obj.Info), call.NumThreads, which, double(values(:)));
        end

        function [fig, ax] = plotPartialDependence(obj, X, feature, values, varargin)
            %PLOTPARTIALDEPENDENCE The partial dependence of the class probabilities on a feature (R: pd_plot), a panel per class.
            %   PLOTPARTIALDEPENDENCE(model, X, feature, values) draws the average probability over the rows of X at each of the values, with a
            %   credible interval ('ConfLevel', 0.95 by default). 'NumThreads'. R takes quantiles of the feature as the values:
            %       values = unique(quantile(x, [0.05 0.1:0.1:0.9 0.95]));
            call = bartmachine.internal.ownOptions(varargin, struct('NumThreads', [], 'ConfLevel', 0.95));
            draws = obj.partialDependence(X, feature, values, 'NumThreads', call.NumThreads);
            which = bartmachine.internal.columnNumbers(feature, obj.Features, 'feature');
            a = struct('values', double(values(:)), 'averages', draws(:), 'num_samples', obj.NumSamples, 'conf_level', call.ConfLevel, ...
                       'feature', obj.Features{which}, 'class_labels', {classTexts(obj)});
            json = bartmachine.internal.utf8text(bartmachine.internal.bartmex('figure', 'multiclass_partial_dependence', a));
            [fig, ax] = bartmachine.internal.drawFigure({json}, 1);
        end

        function result = varImportance(obj, varargin)
            %VARIMPORTANCE How much of the splits each feature gets (R: investigate_var_importance of a model of more than two classes).
            %   result = VARIMPORTANCE(model) gives result.Features, result.ByForest (forests x features: the share of each feature among the splits of
            %   every forest), their average result.Mean, and result.Forests, the name of every forest: its class, followed by " vs later" for the
            %   sequential method. As in R no models are fitted again, so there is no standard deviation; a loaded model works too.
            %   'CountTrees', true counts the trees that use a feature and not its splits. bartmachine.plot(result) draws the averages, largest first.
            call = bartmachine.internal.ownOptions(varargin, struct('CountTrees', false));
            r = bartmachine.internal.bartmex('minclusion', obj.Id, logical(call.CountTrees));
            count = numel(obj.Features);
            names = classTexts(obj);
            forests = names(r.forest_class + 1);
            if strcmp(obj.Method, 'sequential'), forests = strcat(forests, {' vs later'}); end
            result = struct('Features', {obj.Features}, 'Forests', {reshape(forests, [], 1)}, 'ByForest', reshape(r.by_forest, [], count), ...
                            'Mean', reshape(r.mean, 1, []), 'Plot', struct('Kind', 'multiclass_var_importance'));
        end

        function e = errors(obj, y, probabilities)
            %ERRORS The errors of probabilities (rows x classes) for the classes y: counts (actual by predicted), misclassified, brier, log_loss.
            if iscell(obj.Classes)
                [found, codes] = ismember(cellstr(y), obj.Classes);
            else
                [found, codes] = ismember(double(y), obj.Classes);
            end
            if ~all(found(:)), bartmachine.internal.fail('a value of y is not a class of the model'); end
            e = bartmachine.internal.bartmex('merrors', double(codes(:)) - 1, double(probabilities));
        end

        function d = convergenceDiagnostics(obj, X, varargin)
            %CONVERGENCEDIAGNOSTICS R's bart_machine_convergence_diagnostics() of the model: a bartmachine.ConvergenceDiagnostics.
            %   d = CONVERGENCEDIAGNOSTICS(model, X) checks the number of leaves of every forest (quantity 2) and the probability of every class at
            %   50 evenly spaced rows of X, the training data (quantity 4, all rows of the first class first). Results.class is the class of each
            %   quantity by its number in Classes, from 1 (for the leaves, that of the forest). The options are those of
            %   bartmachine.BartMachine/convergenceDiagnostics. A loaded model has no record of its chains: an error.
            [columns, count, rows, call] = bartmachine.internal.diagnosticsCall([{X}, varargin], obj.Info);
            results = bartmachine.internal.bartmex('mconvergence_diagnostics', obj.Id, columns, count, rows, double(call.RhatThreshold), ...
                                                   double(call.GewekeFrac1), double(call.GewekeFrac2), double(call.GewekeZThreshold), call.NumThreads);
            d = bartmachine.ConvergenceDiagnostics(results, obj);
        end

        function text = summary(obj)
            %SUMMARY R's summary() (and print()) of the model, line for line: a char array.
            %   SUMMARY(model) gives the method, the order of the classes or the reference class and the mean covariance of the utilities, the size of
            %   the training data, the time it took and the in-sample confusion matrix. A loaded model has no in-sample information, as in R.
            %   disp(model), and typing the model's name, show it.
            text = bartmachine.internal.utf8text(bartmachine.internal.bartmex('msummary', obj.Id));
        end

        function s = summaryValues(obj)
            %SUMMARYVALUES The numbers of summary as a struct with the names of the list that R's summary() returns: version, pred_type, multiclass_method,
            %   classes, n, num_trees, num_burn_in, num_samples, time_to_build (seconds) and, of a model that was not loaded, confusion_matrix (actual by
            %   predicted, the shares of errors in the margins). NaN: a loaded model does not know it.
            s = bartmachine.internal.summaryList(bartmachine.internal.bartmex('msummary_values', obj.Id), 'pred_type', 'multiclass', ...
                                                 'multiclass_method', obj.Method, 'classes', {obj.Classes});
        end

        function r = fitResults(obj)
            %FITRESULTS What only fitting gives (empty after loading): p_hat_train, counts, misclassified, brier, log_loss, num_leaves_<f> and, for
            %   the probit, sigma22.
            r = bartmachine.internal.bartmex('mfit_results', obj.Id);
        end

        function c = covariances(obj)
            %COVARIANCES Probit: the covariance of the utilities of every kept draw, (classes - 1) x (classes - 1) x NumSamples; else empty.
            c = bartmachine.internal.bartmex('mcovariances', obj.Id);
        end

        function bytes = toBytes(obj)
            %TOBYTES The model as a file of the engine's format (version 3, with the labels of the classes): a uint8 row.
            bytes = bartmachine.internal.bartmex('mserialize', obj.Id);
        end

        function save(obj, path)
            file = fopen(path, 'w');
            if file < 0, error('bartmachine:file', 'cannot write %s', path); end
            fwrite(file, obj.toBytes(), 'uint8');
            fclose(file);
        end

        function s = saveobj(obj)
            s = struct('Bytes', obj.toBytes(), 'Classes', {obj.Classes});
        end

        function disp(obj)
            %DISP Shows R's print() of the model: its summary.
            if ~isscalar(obj)
                fprintf('  %s array of bartmachine.MulticlassModel models\n', mat2str(size(obj)));
                return
            end
            fprintf('%s', obj.summary());
        end
    end

    methods (Access = private)
        function names = classTexts(obj)
            % The classes as texts, as R prints them
            if iscell(obj.Classes)
                names = reshape(obj.Classes, [], 1);
            else
                names = arrayfun(@(v) bartmachine.internal.labelText(v), reshape(obj.Classes, [], 1), 'UniformOutput', false);
            end
        end
    end

    methods (Static)
        function obj = loadobj(s)
            obj = bartmachine.MulticlassModel(bartmachine.internal.bartmex('mdeserialize', s.Bytes), s.Classes);
        end
    end
end
