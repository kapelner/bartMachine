function p = buildProgress(r)
% What the engine says of a build in the background, as the struct of bartMachineProgress
several = isfield(r, 'models');
iterations = r.iterations;
if ~several, iterations = iterations(:)'; end
p = struct('Iterations', iterations, 'NumIterations', r.num_iterations(:)', 'NumSamplesCompleted', r.num_samples_completed, 'NumSamples', r.num_samples, ...
    'Progress', r.progress, 'Done', r.done ~= 0, 'Stopped', r.stopped ~= 0, 'Failed', r.failed ~= 0, 'TimeElapsedInMin', r.time_elapsed_in_min, ...
    'TimeRemainingEstimate', r.time_remaining_estimate, 'Models', [], 'CrossValidated', NaN, 'Convergence', [], 'SamplingError', NaN);
if several, p.Models = bartmachine.internal.utf8text(r.models); end
if isfield(r, 'cross_validated'), p.CrossValidated = r.cross_validated; end
if isfield(r, 'sampling_error'), p.SamplingError = r.sampling_error; end
if isfield(r, 'convergence_quantity')
    diagnostics = struct('quantity', [], 'rhat', r.convergence_rhat(:), 'ess_bulk', r.convergence_ess_bulk(:), 'ess_tail', r.convergence_ess_tail(:));
    diagnostics.quantity = reshape(bartmachine.internal.utf8text(r.convergence_quantity), [], 1);
    p.Convergence = struct('Diagnostics', bartmachine.internal.asTable(diagnostics), 'NumRows', r.convergence_num_rows, 'NumChains', r.convergence_num_chains, ...
        'NumDrawsPerChain', r.convergence_num_draws_per_chain, 'Every', r.convergence_every, 'Reason', bartmachine.internal.utf8text(r.convergence_reason{1}));
end
end
