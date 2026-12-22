/// R's `bart_machine_convergence_diagnostics()` of a model (``BartModel/convergenceDiagnostics(training:numRows:rows:rhatThreshold:gewekeFrac1:gewekeFrac2:gewekeZThreshold:maxRowsShown:threads:)``):
/// R-hat (rank-normalised split), the bulk and tail effective sample sizes and the Geweke z-scores of sigma^2 (regression), k (if sampled), the
/// number of leaves and f(x) at training rows, with R's `print()` of them, which ``description`` gives.
public struct ConvergenceDiagnostics: Sendable, CustomStringConvertible {
    /// The numbers, named as at `bart_convergence_diagnostics()` in `bindings/c/bart.h`: a value per quantity (`quantity`, `row`, `rhat`,
    /// `ess_bulk`, `ess_tail`, `flag`, `geweke_z_max`, `geweke_flag`, `geweke_z`) and the summaries `max_rhat`, `converged`, `num_chains`, ...
    /// `row`, `rows` (the training rows checked) and `chains_f` (the chains used for f(x)) count from 0, as Swift indexes, unlike the C interface
    /// and R; `row` is NaN but for f(x).
    public let values: Results
    /// R's printed text, line for line; like R, it numbers the rows from 1.
    public let text: String

    /// Whether every R-hat is at most the threshold (R's `converged`); `false` when no R-hat could be computed.
    public var converged: Bool { (try? values.scalar("converged")) == 1 }

    /// R's printed text.
    public var description: String { text }
}
