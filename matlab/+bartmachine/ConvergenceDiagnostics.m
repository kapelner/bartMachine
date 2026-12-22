classdef ConvergenceDiagnostics
    %bartmachine.ConvergenceDiagnostics R's bart_machine_convergence_diagnostics() of a model, made by its method convergenceDiagnostics.
    %   R-hat (rank-normalised split), bulk and tail ESS and the Geweke z-scores of sigma^2 (regression), k (if sampled), the number of leaves and
    %   f(x) at rows of the training data, with the flags. disp(d), and typing its name, show R's print() of them; TEXT gives that text.
    %
    %   Results is a struct with a field per result of the engine, under R's names, in the engine's order: per quantity (sigma^2, k, the number
    %   of leaves, then the rows) quantity (0 sigma^2, 1 k, 2 number of leaves, 3 f(x)), row (the row of the training data, from 1 as R's; NaN
    %   but for f(x)), rhat, ess_bulk, ess_tail, flag, geweke_z_max, geweke_flag, geweke_z (quantities x chains); and max_rhat, converged,
    %   num_chains, draws_per_chain, thin, draws_per_chain_f, chains_f, rows, rhat_threshold, geweke_frac, geweke_z_threshold, dispersed_starts,
    %   classification. NaN is R's NA; vectors are columns.
    %
    %   See also bartmachine.BartMachine/convergenceDiagnostics.

    properties (SetAccess = private)
        Results  % struct of the results, as above
    end

    methods
        function obj = ConvergenceDiagnostics(results)
            %CONVERGENCEDIAGNOSTICS For the toolbox: use the method convergenceDiagnostics of a model.
            obj.Results = results;
        end

        function out = text(obj, varargin)
            %TEXT R's print() of the diagnostics, line for line: a char array.
            %   TEXT(d, 'MaxRowsShown', n) names at most n of the flagged rows of f(x) (R's max_rows_shown, 10 by default).
            call = bartmachine.internal.ownOptions(varargin, struct('MaxRowsShown', 10));
            out = bartmachine.internal.utf8text(bartmachine.internal.bartmex('convergence_text', obj.Results, double(call.MaxRowsShown)));
        end

        function disp(obj)
            %DISP Shows R's print() of the diagnostics.
            if ~isscalar(obj)
                fprintf('  %s array of bartmachine.ConvergenceDiagnostics\n', mat2str(size(obj)));
                return
            end
            fprintf('%s', obj.text());
        end
    end
end
