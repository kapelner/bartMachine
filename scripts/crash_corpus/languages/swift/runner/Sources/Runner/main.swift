// The crash corpus in Swift: runs the cases and writes what the package makes of them (../../../../README.md has the format).
//   Runner CORPUS_DIR RESULTS_FILE [FIRST_CASE]
import BartMachine
import Foundation

/// A column as the files have it: numbers, or the values of a factor (nil is missing) and its levels.
enum Column {
    case number(String, [Double])
    case factor(String, [String?], [String])
}

struct Case {
    var id = "", dataset = "", model = "", function = ""
    var arguments: [String: [String]] = [:] // of classes, the label of every row
    var lists: [String: [[String]]] = [:] // events and groups
    var tables: [String: [Column]] = [:] // training and odd
    var levels: [String]? // of a response of classes
    var rows: [Int] = []

    func numbers(_ name: String) -> [Double] { arguments[name]!.map(number) }
    func integers(_ name: String) -> [Int] { arguments[name]!.map { Int($0)! } }
    var histories: [[Double]] { lists["event_times"]!.map { $0.map(number) } }
}

struct UnknownToRunner: Error { let what: String }

let corpus = URL(fileURLWithPath: CommandLine.arguments[1])
let first = CommandLine.arguments.count > 3 ? Int(CommandLine.arguments[3])! : 0
if !FileManager.default.fileExists(atPath: CommandLine.arguments[2]) { _ = FileManager.default.createFile(atPath: CommandLine.arguments[2], contents: nil) }
let out = FileHandle(forWritingAtPath: CommandLine.arguments[2])!
out.seekToEndOfFile()

func say(_ fields: [String]) {
    let clean = fields.map { String(String.UnicodeScalarView($0.unicodeScalars.map { "\t\n\r".unicodeScalars.contains($0) ? " " : $0 })) }
    out.write(Data((clean.joined(separator: "\t") + "\n").utf8)) // not buffered: a crash must not lose what came before it
}

/// By bytes, as a tab and an accent after it are one Character.
func read(_ path: String) throws -> [[String]] {
    try Data(contentsOf: corpus.appendingPathComponent(path)).split(separator: 10)
        .map { $0.split(separator: 9, omittingEmptySubsequences: false).map { String(decoding: $0, as: UTF8.self) } }
}

func integer<T: FixedWidthInteger>(_ v: String) throws -> T {
    guard let i = T(v) else { throw UnknownToRunner(what: "the integer \(v)") }
    return i
}

func one<T>(_ v: [String], _ choices: [String: T]) throws -> T {
    guard let choice = choices[v[0]] else { throw UnknownToRunner(what: v[0]) }
    return choice
}

func number(_ v: String) -> Double { v == "Inf" ? .infinity : v == "-Inf" ? -.infinity : v == "NaN" ? .nan : Double(v)! }

func text(_ v: Double) -> String { v.isNaN ? "NaN" : v.isInfinite ? (v > 0 ? "Inf" : "-Inf") : "\(v)" }

/// The values that the codes after the levels stand for.
func labels(_ f: [String], _ k: Int) -> [String?] { f[(3 + k)...].map { $0 == "-1" ? nil : f[3 + Int($0)!] } }

/// The columns from the line `start` on, until a line that is none.
func readTable(_ lines: [[String]], _ start: Int) -> [Column] {
    lines[start...].prefix { $0[0] == "number" || $0[0] == "factor" }.map { f in
        if f[0] == "number" { return .number(f[1], f[2...].map(number)) }
        let k = Int(f[2])!
        return .factor(f[1], labels(f, k), Array(f[3..<(3 + k)]))
    }
}

func table<C: Collection>(_ columns: C) throws -> DataTable where C.Element == Column {
    var table = DataTable()
    for column in columns {
        switch column {
        case .number(let name, let values): try table.append(name, numbers: values)
        case .factor(let name, let values, let levels): try table.append(name, factor: values, levels: levels)
        }
    }
    return table
}

func cases(_ lines: [[String]]) -> [Case] {
    var all: [Case] = [], at = 0
    while at < lines.count {
        var c = Case(id: lines[at][1], dataset: lines[at][2], model: lines[at][3], function: lines[at][4])
        at += 1
        while lines[at][0] != "end" {
            let f = lines[at]
            at += 1
            switch f[0] {
            case "training", "odd":
                c.tables[f[0]] = readTable(lines, at)
                at += c.tables[f[0]]!.count
            case "rows": c.rows = f[1...].map { Int($0)! }
            case "events", "groups":
                c.lists[f[1]] = lines[at..<(at + Int(f[2])!)].map { Array($0[1...]) }
                at += Int(f[2])!
            case "classes":
                let k = Int(f[2])!
                c.levels = Array(f[3..<(3 + k)])
                c.arguments[f[1]] = labels(f, k).map { $0! }
            default: c.arguments[f[1]] = Array(f[2...])
            }
        }
        at += 1
        all.append(c)
    }
    return all
}

/// The arguments of a case in the forms of the package.
func settings(_ c: Case) throws -> (o: BartOptions, e: ExtendedOptions, m: MulticlassOptions, w: WrapperOptions, bcf: BcfOptions, cv: CvOptions) {
    var o = c.function == "bart_machine_bcf" ? BcfModel.defaultOptions : BartOptions()
    var e = ExtendedOptions(), m = MulticlassOptions(), w = WrapperOptions(), bcf = BcfOptions(), cv = CvOptions()
    for (name, v) in c.arguments {
        let flag = v[0] == "1"
        switch name {
        case "y", "treatment", "time", "event", "end_time", "q_cvs": break
        case "num_trees": o.numTrees = try integer(v[0])
        case "num_burn_in": o.numBurnIn = try integer(v[0])
        case "num_samples": o.numSamples = try integer(v[0])
        case "num_chains": o.numChains = try integer(v[0])
        case "num_cuts": o.numCuts = try integer(v[0])
        case "num_warm_start": o.numWarmStart = try integer(v[0])
        case "factor_orders": o.factorOrders = try integer(v[0])
        case "thin": o.thin = try integer(v[0])
        case "seed": o.seed = try integer(v[0])
        case "change_any_node": o.changeAnyNode = flag
        case "dispersed_starts": o.dispersedStarts = flag
        case "missing_indicators": o.missingIndicators = flag
        case "use_missing_data": o.useMissingData = flag
        case "sample_k": o.sampleK = flag
        case "sparse": o.sparse = flag
        case "nonparametric_errors": o.nonparametricErrors = flag
        case "quantile": o.quantile = number(v[0])
        case "alpha": o.alpha = number(v[0])
        case "beta": o.beta = number(v[0])
        case "k": o.k = number(v[0])
        case "q": o.q = number(v[0])
        case "nu": o.nu = number(v[0])
        case "mh_prob_steps": o.mhProbSteps = (grow: number(v[0]), prune: number(v[1]), change: number(v[2]))
        case "cov_prior_vec": o.covPriorVec = v.map(number)
        case "sig_sq_est": o.sigSqEst = number(v[0])
        case "keep_leaf_y_avg": o.keepLeafYAvg = flag
        case "s_sq_y": o.varianceEstimate = try one(v, ["mse": .ols, "mse_df": .olsDf, "var": .variance])
        case "response_transform": o.responseTransform = try one(v, ["log": .log, "none": .none])
        case "heteroskedastic": e.heteroskedastic = flag
        case "linear_covariates": e.linearCovariates = v
        case "random_intercepts": e.randomIntercepts = v[0]
        case "censored": e.censored = v.map { $0 == "1" }
        case "ordinal_link": e.ordinalLink = try one(v, ["cloglog": .cloglog, "probit": .probit])
        case "multiclass_method": m.multiclassMethod = try one(v, ["sequential": .sequential, "probit_independent": .probitIndependent, "probit": .probit, "logit": .logit])
        case "family": w.family = try one(v, ["negative_binomial": .negativeBinomial, "poisson": .poisson])
        case "exposure": w.exposure = v.map(number)
        case "num_variance_trees": e.numVarianceTrees = try integer(v[0])
        case "variance_prior_sd": e.variancePriorSd = number(v[0])
        case "num_time_points": w.numTimePoints = try integer(v[0])
        case "prior_sd": w.priorSd = number(v[0])
        case "conf_level": (w.confLevel, bcf.confLevel) = (number(v[0]), number(v[0]))
        case "impute": bcf.impute = flag
        case "effect_alpha": bcf.effectAlpha = number(v[0])
        case "effect_beta": bcf.effectBeta = number(v[0])
        case "effect_k": bcf.effectK = number(v[0])
        case "num_effect_trees": bcf.numEffectTrees = try integer(v[0])
        case "num_trees_cvs": cv.numTreesCvs = c.integers(name)
        case "k_cvs": cv.kCvs = v.map(number)
        case "nu_cvs": cv.nuQCvs = [(nu: number(v[0]), q: c.numbers("q_cvs")[0])]
        case "folds_vec": (cv.kFolds, cv.foldsVec) = (2, c.integers(name))
        default: throw UnknownToRunner(what: name)
        }
    }
    if let groups = c.lists["interaction_constraints"] { o.interactionConstraints = groups }
    return (o, e, m, w, bcf, cv)
}

/// Of bart_machine: R predicts the probability of the first level.
func response(_ c: Case) throws -> Response { c.levels == nil ? .numeric(c.numbers("y")) : try .classes(c.arguments["y"]!, positive: c.levels![0]) }

func fit(_ c: Case, _ x: DataTable, threads: Int) throws -> SavedModel {
    let s = try settings(c), o = s.o
    let run = RunOptions(threads: threads)
    switch c.function {
    case "bart_machine": return .bart(try Bart.bartMachine(x, try response(c), options: o, run: run))
    case "bart_machine_cv": return .bart(try Bart.bartMachineCV(x, .numeric(c.numbers("y")), options: o, cvOptions: s.cv, run: run).model)
    case "bart_machine_extended": return .extended(try Bart.bartMachineExtended(x, .numeric(c.numbers("y")), options: o, extendedOptions: s.e, run: run))
    case "bart_machine_multiclass":
        return .multiclass(try Bart.bartMachineMulticlass(x, .classes(c.arguments["y"]!), options: o, multiclassOptions: s.m, run: run))
    case "bart_machine_ordinal": return .extended(try Bart.bartMachineOrdinal(x, c.arguments["y"]!, labels: c.levels!, options: o, extendedOptions: s.e, run: run))
    case "bart_machine_count": return .wrapper(try Bart.bartMachineCount(x, y: c.numbers("y"), options: o, wrapperOptions: s.w, run: run))
    case "bart_machine_hurdle": return .wrapper(try Bart.bartMachineHurdle(x, y: c.numbers("y"), options: o, wrapperOptions: s.w, run: run))
    case "bart_machine_survival":
        return .wrapper(try Bart.bartMachineSurvival(x, time: c.numbers("time"), event: c.integers("event"), options: o, wrapperOptions: s.w, run: run))
    case "bart_machine_competing_risks":
        return .wrapper(try Bart.bartMachineCompetingRisks(x, time: c.numbers("time"), event: c.integers("event"), options: o, wrapperOptions: s.w, run: run))
    case "bart_machine_recurrent":
        return .wrapper(try Bart.bartMachineRecurrent(x, eventTimes: c.histories, endTime: c.numbers("end_time"), options: o, wrapperOptions: s.w, run: run))
    case "bart_machine_causal":
        return .wrapper(try Bart.bartMachineCausal(x, treatment: c.numbers("treatment"), y: c.numbers("y"), options: o, wrapperOptions: s.w, run: run))
    case "bart_machine_bcf": return .bcf(try Bart.bartMachineBcf(x, treatment: c.numbers("treatment"), y: c.numbers("y"), options: o, bcfOptions: s.bcf, run: run))
    default: throw UnknownToRunner(what: c.function)
    }
}

/// The results of these names that there are.
func pick(_ r: Results, _ names: String...) -> [(String, [Double])] { names.compactMap { name in r[name].map { (name, $0.values) } } }

func rowByRow(_ m: Matrix) -> [Double] { (0..<m.rowCount).flatMap { m.row($0) } }

func predictions(_ c: Case, _ model: SavedModel, _ x: DataTable) throws -> [(String, [Double])] {
    switch model {
    case .bart(let m):
        let ci = try m.calcCredibleIntervals(x)
        let r = [("mean", try m.predict(x)), ("lower", ci.lower), ("upper", ci.upper)]
        if m.isClassification { return r }
        let pi = try m.calcPredictionIntervals(x)
        return r + [("prediction_lower", pi.lower), ("prediction_upper", pi.upper)]
    case .multiclass(let m): return [("mean", rowByRow(try m.predict(x)))]
    case .bcf(let m): return pick(try m.bcfEffects(x), "cate_mean", "cate_lower", "cate_upper")
    case .extended(let m):
        let r = try m.predict(x)
        if c.function == "bart_machine_ordinal" { return [("class_probs", rowByRow(try r.matrix("class_probs")))] }
        return pick(r, "mean", "lower", "upper", "prediction_lower", "prediction_upper")
    case .wrapper(let m):
        switch c.function {
        case "bart_machine_causal": return pick(try m.predictCausal(x), "cate_mean", "mu_0", "mu_1")
        case "bart_machine_count": return pick(try m.predictCount(x, exposure: [1]), "mean", "lower", "upper", "pi_lower", "pi_upper", "prob_zero")
        case "bart_machine_hurdle": return pick(try m.predictHurdle(x), "mean", "lower", "upper", "pi_lower", "pi_upper")
        case "bart_machine_recurrent":
            let times = c.histories, end = c.numbers("end_time")
            return pick(try m.predictRecurrent(x, eventTimes: c.rows.map { times[$0] }, endTime: c.rows.map { end[$0] }), "expected_mean")
        // times x (rows, for every event), column by column: all times of the first row come first
        case "bart_machine_survival": return pick(try m.predictSurvival(x), "survival_mean", "survival_lower", "survival_upper")
        default: return pick(try m.predictSurvival(x), "survival_mean", "incidence_mean")
        }
    }
}

/// The results of an analysis function, a matrix column by column, on one thread as R's: refits of a classification have a chain per thread.
func analysis(_ c: Case, _ m: BartModel, _ x: DataTable, _ name: String, _ values: [String]) throws -> [(String, [Double])] {
    let o = try settings(c).o, y = try response(c), one = RunOptions(threads: 1)
    func tested(_ checks: AssumptionChecks) -> [(String, [Double])] { [("statistic", checks.tests.map(\.statistic)), ("p_value", checks.tests.map(\.pValue))] }
    func permuted(_ t: PermutationTest) -> [(String, [Double])] { [("fit", [t.fit]), ("permuted_fits", t.permutedFits), ("p_value", [t.pValue])] }
    func counts(_ type: CountType) throws -> [Double] {
        let draws = try m.getVarCountsOverChain(type: type)
        return m.featureNames.indices.flatMap { j in draws.map { Double($0[j]) } }
    }
    func columns(_ check: ModelCheck, _ names: String...) throws -> [(String, [Double])] { try names.map { ($0, try check.table!.numbers($0)) } }
    switch name {
    case "get_var_counts_over_chain": return [("splits", try counts(.splits)), ("trees", try counts(.trees))]
    case "get_var_props_over_chain": return [("splits", try m.getVarPropsOverChain(type: .splits)), ("trees", try m.getVarPropsOverChain(type: .trees))]
    case "get_sigsqs": return [("sigsqs", try m.getSigsqs())]
    case "bart_machine_convergence_diagnostics":
        return pick(try m.bartMachineConvergenceDiagnostics(training: x, numRows: 5, threads: 1).values, "rhat", "ess_bulk", "ess_tail", "geweke_z_max", "max_rhat")
    case "check_assumption_homoskedasticity":
        let t = try m.checkAssumptionHomoskedasticity(training: x, numPermutations: 3, numTrees: 5, seed: 1, plot: false, run: one)
        return tested(t) + [("residuals", t.residuals)]
    case "check_assumption_independence":
        let order = (1...x.rowCount).reversed().map(Double.init)
        return tested(try m.checkAssumptionIndependence(order: order, numPermutations: 9, bartPermutations: 3, numTrees: 5, seed: 1, run: one))
    case "check_assumption_error_normality": return tested(try m.checkAssumptionErrorNormality(plot: false))
    case "check_calibration":
        let t = try m.checkCalibration(training: x, kFolds: 2, numBins: 5, seed: 1, plot: false, run: one)
        return try columns(t, "statistic", "p_value") + [("folds", t.folds!.map(Double.init)), ("pit", t.pit ?? []), ("p_hat", t.pHat?.values ?? [])].filter { !$0.1.isEmpty }
    case "log_predictive_density":
        let t = try m.logPredictiveDensity(training: x, kFolds: 2, seed: 1, run: one)
        return try columns(t, "log_density", "se", "mean") + [("pointwise", t.pointwise!)]
    case "check_posterior_predictive":
        let t = try m.checkPosteriorPredictive(training: x, statistics: ["mean", "variance", "min", "max"], numDraws: 20, seed: 1, plot: false, run: one)
        return try columns(t, "observed", "mean", "lower", "upper", "p_value") + [("replicated", t.replicated!.values)]
    case "check_systematic_error_regions":
        let t = try m.checkSystematicErrorRegions(training: x, numSignFlips: 9, kFolds: 2, seed: 1, plot: false, run: one)
        return try columns(t, "n", "mean_error", "lower", "upper", "statistic", "p_value", "share_of_mse") + [("errors", t.errors!)]
    case "check_extrapolation":
        let t = try m.checkExtrapolation(training: x, newData: table(c.tables["odd"]!), plot: false, run: one)
        return try columns(t, "dissimilarity", "flagged") + [("threshold", [t.threshold!])]
    case "cov_importance_test": return permuted(try Bart.covImportanceTest(x, y, options: o, covariates: [values[0]], numPermutations: 3, run: one))
    case "linearity_test": return permuted(try Bart.linearityTest(x, c.numbers("y"), options: o, numPermutations: 3, run: one))
    case "k_fold_cv":
        let r = try Bart.kFoldCv(x, y, options: o, grid: Grid(), kFolds: 2, run: one)
        let errors = [("rmse", r.rmse), ("L1_err", r.l1Err), ("brier_score", r.brierScore), ("log_loss", r.logLoss)]
        return [("predictions", r.predictions.values), ("folds", r.folds.map(Double.init))] + errors.compactMap { name, v in v.map { (name, $0) } }
    case "investigate_var_importance": return [("mean", try Bart.investigateVarImportance(x, y, options: o, numReplicates: 2, numTrees: 5, run: one).mean)]
    case "interaction_investigator": return [("mean", try Bart.interactionInvestigator(x, y, options: o, numReplicates: 2, numTrees: 5, run: one).mean.values)]
    case "var_selection_by_permute":
        return [("inclusion", try Bart.varSelectionByPermute(x, y, options: o, numReplicates: 2, numPermutations: 3, numTrees: 5, run: one).inclusion)]
    case "rmse_by_num_trees": return [("rmses", try Bart.rmseByNumTrees(x, y, options: o, numTrees: [2, 5], numReplicates: 1, run: one).values)]
    case "pd_plot": return [("averages", try m.pdPlot(x, j: values[0], values: values[1...].map(number), plot: false, threads: 1).averages.values)]
    case "get_projection_weights": return [("weights", try m.getProjectionWeights(training: x, newData: table(c.tables["training"]!), threads: 1).values)]
    case "tidy.bartMachine":
        let t = try m.tidy()
        return [("inclusion_proportion", t.map(\.inclusionProportion)), ("count", t.map { Double($0.count) })]
    case "glance.bartMachine":
        let g = try m.glance()
        let sizes = [("nobs", g.nobs ?? 0), ("num_predictors", g.numPredictors), ("num_trees", g.numTrees), ("num_samples", g.numSamples), ("num_chains", g.numChains)]
        let fits = m.isClassification ? [("misclassification_error", g.misclassificationError)] : [("sigma", g.sigma), ("rmse", g.rmse), ("r.squared", g.rSquared)]
        return sizes.map { ($0.0, [Double($0.1)]) } + ([("rhat", g.rhat)] + fits).map { ($0.0, [$0.1 ?? .nan]) }
    case "bartMachineArr":
        let models = try Bart.bartMachineArr(x, y, options: o, numModels: 2, run: one)
        return [("mean", try Bart.predictBartMachineArr(models, table(c.tables["training"]!), threads: 1))]
    default: throw UnknownToRunner(what: name)
    }
}

@discardableResult
func attempt<T>(_ what: String, _ action: () throws -> T) -> T? {
    do {
        return try action()
    } catch let error as BartError { // the package's own errors; a crash ends the process
        say([what, "refused", error.description])
    } catch {
        say([what, "error", "\(error)"])
    }
    return nil
}

func sha256(_ file: URL) throws -> String {
    let process = Process(), pipe = Pipe()
    process.executableURL = URL(fileURLWithPath: "/usr/bin/env")
    process.arguments = ["sha256sum", file.path]
    process.standardOutput = pipe
    try process.run()
    let output = pipe.fileHandleForReading.readDataToEndOfFile()
    process.waitUntilExit()
    return String(decoding: output.prefix(64), as: UTF8.self)
}

func saved(_ model: SavedModel, _ what: String) throws -> SavedModel {
    let file = FileManager.default.temporaryDirectory.appendingPathComponent(UUID().uuidString + ".bart")
    defer { try? FileManager.default.removeItem(at: file) }
    switch model {
    case .bart(let m): try m.bartMachineSave(to: file)
    case .wrapper(let m): try m.bartMachineSave(to: file)
    case .multiclass(let m): try m.bartMachineSave(to: file)
    case .extended(let m): try m.bartMachineSave(to: file)
    case .bcf(let m): try m.bartMachineSave(to: file)
    }
    say([what, "sha256", try sha256(file)])
    return try Bart.bartMachineLoad(contentsOf: file)
}

func summary(_ model: SavedModel) throws -> String {
    switch model {
    case .bart(let m): return try m.summary()
    case .wrapper(let m): return try m.summary()
    case .multiclass(let m): return try m.summary()
    case .extended(let m): return try m.summary()
    case .bcf(let m): return try m.summary()
    }
}

func writePredictions(_ what: String, _ c: Case, _ model: SavedModel, _ x: DataTable) throws {
    for (name, values) in try predictions(c, model, x) { say([what, name] + values.map(text)) }
}

var data: [String: [Column]] = [:]
let analyses = Dictionary(grouping: try read("analyses.txt")) { $0[0] }
for c in cases(try read("cases.txt")) where Int(c.id)! >= first {
    say(["case", c.id, c.dataset, c.model])
    if data[c.dataset] == nil { data[c.dataset] = readTable(try read("data/\(c.dataset).txt"), 1) }
    let x = data[c.dataset]!, training = c.tables["training"]!
    if let m = attempt("fit", { try fit(c, table(x), threads: 2) }) {
        say(["fit", "ok"])
        for what in ["training", "odd"] { attempt(what) { try writePredictions(what, c, m, table(c.tables[what]!)) } }
        if c.arguments["factor_orders"] == nil { // no language can write a model with them
            if let loaded = attempt("saved", { try saved(m, "saved") }) {
                attempt("loaded") { try writePredictions("loaded", c, loaded, table(training)) }
            }
            if let again = attempt("threads", { try fit(c, table(x), threads: 1) }) { attempt("threads") { try saved(again, "threads") } }
        }
        if case .bart(let bart) = m {
            for f in analyses[c.id] ?? [] {
                attempt("fn:" + f[1]) { for (name, values) in try analysis(c, bart, table(x), f[1], Array(f[2...])) { say(["fn:" + f[1], name] + values.map(text)) } }
            }
        }
        if x.count > 1, attempt("lacking", { try predictions(c, m, table(training.dropFirst())) }) != nil { say(["lacking", "ok"]) }
        if attempt("text", { try summary(m) }) != nil { say(["text", "ok"]) }
    }
    say(["end"])
}
say(["finished"])
