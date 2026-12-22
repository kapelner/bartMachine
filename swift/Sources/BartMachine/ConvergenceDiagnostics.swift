import CBart

/// R's `bart_machine_convergence_diagnostics()` of a model (``BartModel/bartMachineConvergenceDiagnostics(training:numRows:rows:rhatThreshold:gewekeFrac1:gewekeFrac2:gewekeZThreshold:maxRowsShown:threads:)``):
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

    /// Makes the engine's diagnostics by `diagnose` (the training table, the number of rows, the rows, the results) and R's text by `print`.
    static func of(_ training: DataTable?, _ numRows: Int, _ rows: [Int]?,
                   _ diagnose: (OpaquePointer?, Int32, UnsafePointer<Int32>?, inout OpaquePointer?) -> bart_status,
                   _ print: (OpaquePointer, UnsafeMutablePointer<CChar>?, UnsafeMutablePointer<Int>) -> bart_status) throws -> ConvergenceDiagnostics {
        let at = (rows ?? []).map { Int32(clamping: $0) &+ 1 } + [0]  // C counts the rows from 1 (Int32.max wraps below 1: refused)
        let count = training == nil ? 0 : Int32(clamping: rows?.count ?? numRows)
        var out: OpaquePointer?
        func run(_ table: OpaquePointer?) throws {
            try check(at.withUnsafeBufferPointer { diagnose(table, count, rows == nil ? nil : $0.baseAddress, &out) })
        }
        if let training { try training.withTable { try run($0) } } else { try run(nil) }
        let results = out!
        let text = Result { try textOf { print(results, $0, $1) } }
        // C counts the rows and chains from 1, Swift from 0 (NaN, the row of a quantity other than f(x), stays NaN)
        let values = Results(taking: results).shifting(["row", "rows", "chains_f"], by: -1)  // frees them, also when the text failed
        return ConvergenceDiagnostics(values: values, text: try text.get())
    }
}
