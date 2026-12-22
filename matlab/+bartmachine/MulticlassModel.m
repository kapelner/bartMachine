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
            %PREDICT The posterior mean probability of each class: rows x classes. 'NumThreads'.
            call = bartmachine.internal.ownOptions(varargin, struct('NumThreads', []));
            p = bartmachine.internal.bartmex('mprobabilities', obj.Id, bartmachine.internal.toColumns(X, obj.Info), call.NumThreads);
        end

        function labels = predictClass(obj, X, varargin)
            %PREDICTCLASS The most probable class of each row.
            [~, best] = max(obj.predict(X, varargin{:}), [], 2);
            labels = reshape(obj.Classes(best), [], 1);
        end

        function draws = posterior(obj, X, varargin)
            %POSTERIOR Every posterior draw of the probabilities: rows x NumSamples x classes.
            call = bartmachine.internal.ownOptions(varargin, struct('NumThreads', []));
            [~, draws] = bartmachine.internal.bartmex('mprobabilities', obj.Id, bartmachine.internal.toColumns(X, obj.Info), call.NumThreads);
        end

        function ends = credibleIntervals(obj, X, varargin)
            %CREDIBLEINTERVALS The ends of central intervals for each class probability: rows x 2 x classes. 'ConfLevel' (0.95), 'NumThreads'.
            call = bartmachine.internal.ownOptions(varargin, struct('ConfLevel', 0.95, 'NumThreads', []));
            ends = bartmachine.internal.bartmex('mintervals', obj.Id, bartmachine.internal.toColumns(X, obj.Info), call.NumThreads, call.ConfLevel);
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

        function text = summary(obj)
            %SUMMARY R's summary() (and print()) of the model, line for line: a char array.
            %   SUMMARY(model) gives the method, the order of the classes or the reference class and the mean covariance of the utilities, the size of
            %   the training data, the time it took and the in-sample confusion matrix. A loaded model has no in-sample information, as in R.
            %   disp(model), and typing the model's name, show it.
            text = bartmachine.internal.utf8text(bartmachine.internal.bartmex('msummary', obj.Id));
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

    methods (Static)
        function obj = loadobj(s)
            obj = bartmachine.MulticlassModel(bartmachine.internal.bartmex('mdeserialize', s.Bytes), s.Classes);
        end
    end
end
