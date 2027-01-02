// The crash corpus in Java: runs the cases and writes what the package makes of them (../README.md has the format).
//   java --enable-native-access=ALL-UNNAMED -cp <the package's classes> Run.java CORPUS_DIR RESULTS_FILE [FIRST_CASE]
import io.github.kapelner.bartmachine.*;
import java.io.IOException;
import java.io.OutputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardOpenOption;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.HexFormat;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.stream.IntStream;

public class Run {
    /** A column as the files have it: the numbers, or the values of a factor (null is missing) and its levels. */
    record Column(String name, double[] numbers, List<String> values, List<String> levels) {}

    static class Case {
        String id, dataset, model, function;
        final Map<String, String[]> arguments = new LinkedHashMap<>(); // of classes, the label of every row
        final Map<String, List<String[]>> lists = new HashMap<>(); // events and groups
        final Map<String, List<Column>> tables = new HashMap<>(); // training and odd
        List<String> levels; // of a response of classes
        int[] rows;
    }

    interface Action<T> {
        T run() throws Exception;
    }

    static OutputStream out;

    static void say(Object... fields) throws IOException {
        List<String> clean = Arrays.stream(fields).map(f -> String.valueOf(f).replaceAll("[\t\n\r]", " ")).toList();
        out.write((String.join("\t", clean) + "\n").getBytes(StandardCharsets.UTF_8)); // not buffered: a crash must not lose what came before it
    }

    static List<String[]> read(Path file) throws IOException {
        return Arrays.stream(Files.readString(file).split("\n")).map(line -> line.split("\t", -1)).toList();
    }

    static double number(String v) {
        return v.equals("Inf") ? Double.POSITIVE_INFINITY : v.equals("-Inf") ? Double.NEGATIVE_INFINITY : Double.parseDouble(v);
    }

    static String text(double v) {
        return Double.isInfinite(v) ? v > 0 ? "Inf" : "-Inf" : Double.toString(v);
    }

    static <E extends Enum<E>> E one(Class<E> kind, String name) {
        return Arrays.stream(kind.getEnumConstants()).filter(e -> e.name().equalsIgnoreCase(name)).findFirst()
                .orElseThrow(() -> new AssertionError("the runner does not know " + name));
    }

    static double[] numbers(String... v) {
        return Arrays.stream(v).mapToDouble(Run::number).toArray();
    }

    static int[] integers(String... v) {
        return Arrays.stream(v).mapToInt(Integer::parseInt).toArray();
    }

    static String[] from(String[] v, int first) {
        return Arrays.copyOfRange(v, first, v.length);
    }

    /** The values that the codes after the levels stand for. */
    static List<String> labels(String[] f, int k) {
        return Arrays.stream(f, 3 + k, f.length).map(c -> c.equals("-1") ? null : f[3 + Integer.parseInt(c)]).toList();
    }

    /** The columns from the line at on, until a line that is none. */
    static List<Column> readTable(List<String[]> lines, int at) {
        List<Column> columns = new ArrayList<>();
        for (String[] f = lines.get(at); f[0].equals("number") || f[0].equals("factor"); f = lines.get(++at)) {
            if (f[0].equals("number")) {
                columns.add(new Column(f[1], numbers(from(f, 2)), null, null));
            } else {
                int k = Integer.parseInt(f[2]);
                columns.add(new Column(f[1], null, labels(f, k), Arrays.asList(f).subList(3, 3 + k)));
            }
        }
        return columns;
    }

    static DataTable table(List<Column> columns) {
        DataTable.Builder b = DataTable.builder();
        for (Column c : columns) {
            if (c.numbers != null) {
                b.numbers(c.name, c.numbers);
            } else {
                b.factor(c.name, c.values, c.levels);
            }
        }
        return b.build();
    }

    static List<Case> cases(List<String[]> lines) {
        List<Case> all = new ArrayList<>();
        for (int at = 0; at < lines.size(); at++) {
            Case c = new Case();
            String[] f = lines.get(at);
            c.id = f[1];
            c.dataset = f[2];
            c.model = f[3];
            c.function = f[4];
            for (f = lines.get(++at); !f[0].equals("end"); f = lines.get(++at)) {
                switch (f[0]) {
                    case "training", "odd" -> {
                        c.tables.put(f[0], readTable(lines, at + 1));
                        at += c.tables.get(f[0]).size();
                    }
                    case "rows" -> c.rows = integers(from(f, 1));
                    case "events", "groups" -> {
                        int n = Integer.parseInt(f[2]);
                        c.lists.put(f[1], lines.subList(at + 1, at + 1 + n).stream().map(v -> from(v, 1)).toList());
                        at += n;
                    }
                    case "classes" -> {
                        int k = Integer.parseInt(f[2]);
                        c.levels = Arrays.asList(f).subList(3, 3 + k);
                        c.arguments.put(f[1], labels(f, k).toArray(String[]::new));
                    }
                    default -> c.arguments.put(f[1], from(f, 2));
                }
            }
            all.add(c);
        }
        return all;
    }

    /** The arguments of a case as the options of every kind of model. */
    record Settings(BartOptions options, ExtendedOptions extended, MulticlassOptions multiclass, WrapperOptions wrapper, BcfOptions bcf, CvOptions cv) {}

    static Settings settings(Case c) {
        BartOptions.Builder o = c.function.equals("bart_machine_bcf") ? BcfModel.defaultOptions().toBuilder() : BartOptions.builder();
        ExtendedOptions.Builder e = ExtendedOptions.builder();
        MulticlassOptions.Builder m = MulticlassOptions.builder();
        WrapperOptions.Builder w = WrapperOptions.builder();
        BcfOptions.Builder bcf = BcfOptions.builder();
        CvOptions.Builder cv = CvOptions.builder();
        Map<String, String[]> a = c.arguments;
        a.forEach((name, v) -> {
            boolean flag = v[0].equals("1");
            switch (name) {
                case "y", "treatment", "time", "event", "end_time", "q_cvs" -> { }
                case "num_trees" -> o.numTrees(Integer.parseInt(v[0]));
                case "num_burn_in" -> o.numBurnIn(Integer.parseInt(v[0]));
                case "num_samples" -> o.numSamples(Integer.parseInt(v[0]));
                case "num_chains" -> o.numChains(Integer.parseInt(v[0]));
                case "num_cuts" -> o.numCuts(Integer.parseInt(v[0]));
                case "num_warm_start" -> o.numWarmStart(Integer.parseInt(v[0]));
                case "factor_orders" -> o.factorOrders(Integer.parseInt(v[0]));
                case "thin" -> o.thin(Integer.parseInt(v[0]));
                case "seed" -> o.seed(Integer.parseInt(v[0]));
                case "change_any_node" -> o.changeAnyNode(flag);
                case "dispersed_starts" -> o.dispersedStarts(flag);
                case "missing_indicators" -> o.missingIndicators(flag);
                case "use_missing_data" -> o.useMissingData(flag);
                case "sample_k" -> o.sampleK(flag);
                case "sparse" -> o.sparse(flag);
                case "nonparametric_errors" -> o.nonparametricErrors(flag);
                case "quantile" -> o.quantile(number(v[0]));
                case "alpha" -> o.alpha(number(v[0]));
                case "beta" -> o.beta(number(v[0]));
                case "k" -> o.k(number(v[0]));
                case "q" -> o.q(number(v[0]));
                case "nu" -> o.nu(number(v[0]));
                case "mh_prob_steps" -> o.mhProbSteps(number(v[0]), number(v[1]), number(v[2]));
                case "cov_prior_vec" -> o.covPriorVec(numbers(v));
                case "sig_sq_est" -> o.sigSqEst(number(v[0]));
                case "keep_leaf_y_avg" -> o.keepLeafYAvg(flag);
                case "s_sq_y" -> o.varianceEstimate(one(BartOptions.VarianceEstimate.class, Map.of("mse", "ols", "mse_df", "ols_df", "var", "variance").getOrDefault(v[0], v[0])));
                case "response_transform" -> o.responseTransform(one(BartOptions.ResponseTransform.class, v[0]));
                case "heteroskedastic" -> e.heteroskedastic(flag);
                case "linear_covariates" -> e.linearCovariates(v);
                case "random_intercepts" -> e.randomIntercepts(v[0]);
                case "censored" -> {
                    boolean[] censored = new boolean[v.length];
                    for (int i = 0; i < v.length; i++) {
                        censored[i] = v[i].equals("1");
                    }
                    e.censored(censored);
                }
                case "ordinal_link" -> e.ordinalLink(one(ExtendedOptions.OrdinalLink.class, v[0]));
                case "multiclass_method" -> m.multiclassMethod(one(MulticlassOptions.Method.class, v[0]));
                case "family" -> w.family(one(WrapperOptions.CountFamily.class, v[0]));
                case "exposure" -> w.exposure(numbers(v));
                case "num_variance_trees" -> e.numVarianceTrees(Integer.parseInt(v[0]));
                case "variance_prior_sd" -> e.variancePriorSd(number(v[0]));
                case "num_time_points" -> w.numTimePoints(Integer.parseInt(v[0]));
                case "prior_sd" -> w.priorSd(number(v[0]));
                case "conf_level" -> {
                    w.confLevel(number(v[0]));
                    bcf.confLevel(number(v[0]));
                }
                case "impute" -> bcf.impute(flag);
                case "effect_alpha", "effect_beta", "effect_k" -> { }
                case "num_effect_trees" -> bcf.numEffectTrees(Integer.parseInt(v[0]));
                case "num_trees_cvs" -> cv.numTreesCvs(integers(v));
                case "k_cvs" -> cv.kCvs(numbers(v));
                case "nu_cvs" -> cv.nuQCvs(new double[] {number(v[0]), number(a.get("q_cvs")[0])});
                case "folds_vec" -> cv.kFolds(2).foldsVec(integers(v));
                default -> throw new AssertionError("the runner does not know the argument " + name);
            }
        });
        if (List.of("effect_alpha", "effect_beta", "effect_k").stream().anyMatch(a::containsKey)) { // one setting of the package, with R's defaults
            double[] prior = {0.25, 3, 2};
            for (int i = 0; i < 3; i++) {
                String[] v = a.get(List.of("effect_alpha", "effect_beta", "effect_k").get(i));
                prior[i] = v == null ? prior[i] : number(v[0]);
            }
            bcf.effectPrior(prior[0], prior[1], prior[2]);
        }
        if (c.lists.containsKey("interaction_constraints")) {
            o.interactionConstraints(c.lists.get("interaction_constraints").stream().map(List::of).toList());
        }
        return new Settings(o.build(), e.build(), m.build(), w.build(), bcf.build(), cv.build());
    }

    /** Of bart_machine; R predicts the probability of the first level. */
    static Response response(Case c) {
        String[] y = c.arguments.get("y");
        return c.levels == null ? Response.numeric(numbers(y)) : Response.classes(y, c.levels.get(0));
    }

    static SavedModel fit(Case c, DataTable x, int threads) {
        Settings s = settings(c);
        BartOptions options = s.options;
        RunOptions run = RunOptions.threads(threads);
        Map<String, String[]> a = c.arguments;
        String[] y = a.get("y");
        return switch (c.function) {
            case "bart_machine" -> Bart.bartMachine(x, response(c), options, run);
            case "bart_machine_cv" -> Bart.bartMachineCV(x, Response.numeric(numbers(y)), options, s.cv, run).model();
            case "bart_machine_extended" -> Bart.bartMachineExtended(x, Response.numeric(numbers(y)), options, s.extended, run);
            case "bart_machine_multiclass" -> Bart.bartMachineMulticlass(x, Response.classes(y), options, s.multiclass, run);
            case "bart_machine_ordinal" -> Bart.bartMachineOrdinal(x, y, c.levels, options, s.extended, run);
            case "bart_machine_count" -> Bart.bartMachineCount(x, numbers(y), options, s.wrapper, run);
            case "bart_machine_hurdle" -> Bart.bartMachineHurdle(x, numbers(y), options, s.wrapper, run);
            case "bart_machine_survival" -> Bart.bartMachineSurvival(x, numbers(a.get("time")), integers(a.get("event")), options, s.wrapper, run);
            case "bart_machine_competing_risks" -> Bart.bartMachineCompetingRisks(x, numbers(a.get("time")), integers(a.get("event")), options, s.wrapper, run);
            case "bart_machine_recurrent" -> Bart.bartMachineRecurrent(x, histories(c), numbers(a.get("end_time")), options, s.wrapper, run);
            case "bart_machine_causal" -> Bart.bartMachineCausal(x, numbers(a.get("treatment")), numbers(y), options, s.wrapper, run);
            case "bart_machine_bcf" -> Bart.bartMachineBcf(x, numbers(a.get("treatment")), numbers(y), options, s.bcf, run);
            default -> throw new AssertionError("the runner does not know " + c.function);
        };
    }

    static double[][] histories(Case c) {
        return c.lists.get("event_times").stream().map(Run::numbers).toArray(double[][]::new);
    }

    /** The results of these names that there are. */
    static Map<String, double[]> pick(Results r, String... names) {
        Map<String, double[]> picked = new LinkedHashMap<>();
        for (String name : names) {
            if (r.has(name)) {
                picked.put(name, r.get(name));
            }
        }
        return picked;
    }

    static double[] rowByRow(Matrix m) {
        return IntStream.range(0, m.rows()).mapToObj(m::row).flatMapToDouble(Arrays::stream).toArray();
    }

    static Map<String, double[]> predictions(Case c, SavedModel model, DataTable x) {
        double level = model instanceof WrapperModel && c.arguments.containsKey("conf_level") ? number(c.arguments.get("conf_level")[0]) : 0.95; // as the other languages by default
        RunOptions run = RunOptions.threads(2);
        Map<String, double[]> r = new LinkedHashMap<>();
        switch (model) {
            case BartModel m -> {
                Intervals ci = m.calcCredibleIntervals(x, level, run);
                r.put("mean", m.predict(x, run));
                r.put("lower", ci.lower());
                r.put("upper", ci.upper());
                if (!m.isClassification()) {
                    Intervals pi = m.calcPredictionIntervals(x, level, 0, run);
                    r.put("prediction_lower", pi.lower());
                    r.put("prediction_upper", pi.upper());
                }
            }
            case MulticlassModel m -> r.put("mean", rowByRow(m.predict(x, run)));
            case BcfModel m -> r = pick(m.bcfEffects(x, null, level, run), "cate_mean", "cate_lower", "cate_upper");
            case ExtendedModel m -> {
                Results p = m.predict(x, level, false, run);
                if (c.function.equals("bart_machine_ordinal")) {
                    r.put("class_probs", rowByRow(p.matrix("class_probs")));
                } else {
                    r = pick(p, "mean", "lower", "upper", "prediction_lower", "prediction_upper");
                }
            }
            case WrapperModel m -> r = switch (c.function) {
                case "bart_machine_causal" -> pick(m.predictCausal(x, null, level, run), "cate_mean", "mu_0", "mu_1");
                case "bart_machine_count" -> pick(m.predictCount(x, new double[] {1}, level, false, run), "mean", "lower", "upper", "pi_lower", "pi_upper", "prob_zero");
                case "bart_machine_hurdle" -> pick(m.predictHurdle(x, level, null, false, run), "mean", "lower", "upper", "pi_lower", "pi_upper");
                case "bart_machine_recurrent" -> {
                    double[][] times = histories(c);
                    double[] end = numbers(c.arguments.get("end_time"));
                    yield pick(m.predictRecurrent(x, Arrays.stream(c.rows).mapToObj(i -> times[i]).toArray(double[][]::new),
                            Arrays.stream(c.rows).mapToDouble(i -> end[i]).toArray(), level, run), "expected_mean");
                }
                // times x (rows, for every event), column by column: all times of the first row come first
                case "bart_machine_survival" -> pick(m.predictSurvival(x, Double.NaN, level, run), "survival_mean", "survival_lower", "survival_upper");
                default -> pick(m.predictSurvival(x, Double.NaN, level, run), "survival_mean", "incidence_mean");
            };
        }
        return r;
    }

    static double[] doubles(int[] v) {
        return Arrays.stream(v).asDoubleStream().toArray();
    }

    /** Counts of draws x features, column by column. */
    static double[] byColumn(int[][] counts) {
        return IntStream.range(0, counts[0].length).boxed().flatMapToDouble(j -> Arrays.stream(counts).mapToDouble(draw -> draw[j])).toArray();
    }

    /** The columns of these names that the table has. */
    static Map<String, double[]> columns(ModelCheck check, String... names) {
        Map<String, double[]> r = new LinkedHashMap<>();
        for (String name : names) {
            if (check.table().names().contains(name)) {
                r.put(name, check.table().numbers(name));
            }
        }
        return r;
    }

    static Map<String, double[]> of(AssumptionChecks t) {
        return new LinkedHashMap<>(Map.of("statistic", t.tests().stream().mapToDouble(AssumptionTest::statistic).toArray(),
                "p_value", t.tests().stream().mapToDouble(AssumptionTest::pValue).toArray()));
    }

    static Map<String, double[]> of(PermutationTest t) {
        return Map.of("fit", new double[] {t.fit()}, "permuted_fits", t.permutedFits(), "p_value", new double[] {t.pValue()});
    }

    /** The results of an analysis function (null: there is none), a matrix column by column; on one thread as R's: refits of a classification have a chain per thread. */
    static Map<String, double[]> analysis(Case c, BartModel m, DataTable x, String name, String[] values) {
        BartOptions o = settings(c).options;
        Response y = response(c);
        RunOptions one = RunOptions.threads(1);
        CheckOptions.Builder check = CheckOptions.builder().seed(1);
        Map<String, double[]> r = new LinkedHashMap<>();
        switch (name) {
            case "get_var_counts_over_chain" -> {
                r.put("splits", byColumn(m.getVarCountsOverChain(CountType.SPLITS)));
                r.put("trees", byColumn(m.getVarCountsOverChain(CountType.TREES)));
            }
            case "get_var_props_over_chain" -> {
                r.put("splits", m.getVarPropsOverChain(CountType.SPLITS));
                r.put("trees", m.getVarPropsOverChain(CountType.TREES));
            }
            case "get_sigsqs" -> r.put("sigsqs", m.getSigsqs());
            case "bart_machine_convergence_diagnostics" -> r = pick(m.bartMachineConvergenceDiagnostics(x, new ConvergenceOptions(5, null, 1.01, 0.1, 0.5, 1.96, 10), 1).values(),
                    "rhat", "ess_bulk", "ess_tail", "geweke_z_max", "max_rhat");
            case "check_assumption_homoskedasticity" -> {
                AssumptionChecks t = m.checkAssumptionHomoskedasticity(x, HomoskedasticityOptions.defaults().withPermutations(3, 5).withSeed(1).withPlot(false), one);
                r = of(t);
                r.put("residuals", t.residuals());
            }
            case "check_assumption_independence" -> r = of(m.checkAssumptionIndependence(IndependenceOptions.defaults()
                    .withOrder(IntStream.range(0, x.rows()).mapToDouble(i -> x.rows() - i).toArray()).withPermutations(9, 3, 5).withSeed(1), one));
            case "check_assumption_error_normality" -> r = of(m.checkAssumptionErrorNormality(false));
            case "check_calibration" -> {
                ModelCheck t = m.checkCalibration(x, check.kFolds(2).numBins(5).plot(false).build(), one);
                r = columns(t, "statistic", "p_value");
                r.put("folds", t.folds() == null ? null : doubles(t.folds()));
                r.put("pit", t.pit());
                r.put("p_hat", t.pHat() == null ? null : t.pHat().toArray());
            }
            case "log_predictive_density" -> {
                ModelCheck t = m.logPredictiveDensity(x, check.kFolds(2).build(), one);
                r = columns(t, "log_density", "se", "mean");
                r.put("pointwise", t.pointwise());
            }
            case "check_posterior_predictive" -> {
                ModelCheck t = m.checkPosteriorPredictive(x, check.statistics("mean", "variance", "min", "max").numDraws(20).plot(false).build(), one);
                r = columns(t, "observed", "mean", "lower", "upper", "p_value");
                r.put("replicated", t.replicated().toArray());
            }
            case "check_systematic_error_regions" -> {
                ModelCheck t = m.checkSystematicErrorRegions(x, check.numSignFlips(9).kFolds(2).plot(false).build(), one);
                r = columns(t, "n", "mean_error", "lower", "upper", "statistic", "p_value", "share_of_mse");
                r.put("errors", t.errors());
            }
            case "check_extrapolation" -> {
                ModelCheck t = m.checkExtrapolation(x, table(c.tables.get("odd")), false, one);
                r = columns(t, "dissimilarity", "flagged");
                r.put("threshold", t.threshold() == null ? null : new double[] {t.threshold()});
            }
            case "cov_importance_test" -> r = of(Bart.covImportanceTest(x, y, o, List.of(values[0]), 3, one));
            case "linearity_test" -> r = of(Bart.linearityTest(x, numbers(c.arguments.get("y")), o, 3, Double.NaN, one));
            case "k_fold_cv" -> {
                CrossValidation cv = Bart.kFoldCv(x, y, o, Grid.builder().build(), 2, one);
                r.put("predictions", cv.predictions().toArray());
                r.put("folds", doubles(cv.folds()));
                r.put("rmse", cv.rmse());
                r.put("L1_err", cv.l1Err());
                r.put("brier_score", cv.brierScore());
                r.put("log_loss", cv.logLoss());
            }
            case "investigate_var_importance" -> r.put("mean", Bart.investigateVarImportance(x, y, o, 2, 5, CountType.SPLITS, one).mean());
            case "interaction_investigator" -> r.put("mean", Bart.interactionInvestigator(x, y, o, 2, 5, one).mean().toArray());
            case "var_selection_by_permute" -> r.put("inclusion", Bart.varSelectionByPermute(x, y, o, new SelectionOptions(2, 3, 5, 0.05), one).inclusion());
            case "rmse_by_num_trees" -> r.put("rmses", Bart.rmseByNumTrees(x, y, o, new int[] {2, 5}, 1, false, 0.3, one).toArray());
            case "pd_plot" -> r.put("averages", m.pdPlot(x, values[0], numbers(from(values, 1)), 0.95, false, 1).averages().toArray());
            case "get_projection_weights" -> r.put("weights", m.getProjectionWeights(x, table(c.tables.get("training")), 1).toArray());
            case "tidy.bartMachine" -> {
                r.put("inclusion_proportion", m.tidy().stream().mapToDouble(FeatureUse::inclusionProportion).toArray());
                r.put("count", m.tidy().stream().mapToDouble(FeatureUse::count).toArray());
            }
            case "glance.bartMachine" -> {
                Glance g = m.glance();
                String[] names = {"nobs", "num_predictors", "num_trees", "num_samples", "num_chains", "rhat", "sigma", "rmse", "r.squared", "quantile", "check_loss", "pseudo.r1",
                    "misclassification_error"};
                double[] v = {g.nobs(), g.numPredictors(), g.numTrees(), g.numSamples(), g.numChains(), g.rhat(), g.sigma(), g.rmse(), g.rSquared(), g.quantile(), g.checkLoss(),
                    g.pseudoR1(), g.misclassificationError()};
                for (int i = 0; i < names.length; i++) {
                    r.put(names[i], new double[] {v[i]});
                }
            }
            case "bartMachineArr" -> {
                List<BartModel> models = Bart.bartMachineArr(x, y, o, 2, one);
                r.put("mean", Bart.predictBartMachineArr(models, table(c.tables.get("training")), 1));
                models.forEach(BartModel::close);
            }
            default -> throw new AssertionError("the runner does not know the analysis " + name);
        }
        return r;
    }

    static <T> T attempt(String what, Action<T> action) throws IOException {
        try {
            return action.run();
        } catch (NumberFormatException e) { // the runner's
            say(what, "error", e);
        } catch (IllegalArgumentException | BartException e) { // the package's own errors; a crash ends the process
            say(what, "refused", e.getMessage());
        } catch (Exception | Error e) {
            say(what, "error", e);
        }
        return null;
    }

    static SavedModel saved(SavedModel m, String what) throws Exception {
        Path file = Files.createTempFile("crash_corpus", ".bart");
        try {
            m.bartMachineSave(file);
            say(what, "sha256", HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(Files.readAllBytes(file))));
            return Bart.bartMachineLoad(file);
        } finally {
            Files.delete(file);
        }
    }

    static Void write(String what, Map<String, double[]> results) throws IOException {
        for (Map.Entry<String, double[]> r : results.entrySet()) {
            if (r.getValue() != null) {
                List<Object> fields = new ArrayList<>(List.of(what, r.getKey()));
                Arrays.stream(r.getValue()).mapToObj(Run::text).forEach(fields::add);
                say(fields.toArray());
            }
        }
        return null;
    }

    static String summary(SavedModel model) {
        return switch (model) {
            case BartModel m -> m.summary();
            case MulticlassModel m -> m.summary();
            case ExtendedModel m -> m.summary();
            case WrapperModel m -> m.summary();
            case BcfModel m -> m.summary();
        };
    }

    public static void main(String[] args) throws Exception {
        Path corpus = Path.of(args[0]);
        int first = args.length > 2 ? Integer.parseInt(args[2]) : 0;
        out = Files.newOutputStream(Path.of(args[1]), StandardOpenOption.CREATE, StandardOpenOption.APPEND);
        Map<String, List<Column>> data = new HashMap<>();
        Map<String, List<String[]>> analyses = new HashMap<>();
        for (String[] f : read(corpus.resolve("analyses.txt"))) {
            analyses.computeIfAbsent(f[0], id -> new ArrayList<>()).add(from(f, 1));
        }
        for (Case c : cases(read(corpus.resolve("cases.txt")))) {
            if (Integer.parseInt(c.id) < first) {
                continue;
            }
            say("case", c.id, c.dataset, c.model);
            if (!data.containsKey(c.dataset)) {
                data.put(c.dataset, readTable(read(corpus.resolve("data").resolve(c.dataset + ".txt")), 1));
            }
            List<Column> x = data.get(c.dataset), training = c.tables.get("training");
            try (SavedModel m = attempt("fit", () -> fit(c, table(x), 2))) {
                if (m != null) {
                    say("fit", "ok");
                    for (String what : List.of("training", "odd")) {
                        attempt(what, () -> write(what, predictions(c, m, table(c.tables.get(what)))));
                    }
                    if (!c.arguments.containsKey("factor_orders")) { // no language can write a model with them
                        try (SavedModel loaded = attempt("saved", () -> saved(m, "saved"))) {
                            if (loaded != null) {
                                attempt("loaded", () -> write("loaded", predictions(c, loaded, table(training))));
                            }
                        }
                        try (SavedModel again = attempt("threads", () -> fit(c, table(x), 1))) {
                            if (again != null) {
                                try (SavedModel unused = attempt("threads", () -> saved(again, "threads"))) { }
                            }
                        }
                    }
                    for (String[] f : analyses.getOrDefault(c.id, List.of())) {
                        attempt("fn:" + f[0], () -> write("fn:" + f[0], analysis(c, (BartModel) m, table(x), f[0], from(f, 1))));
                    }
                    if (x.size() > 1 && attempt("lacking", () -> predictions(c, m, table(training.subList(1, training.size())))) != null) {
                        say("lacking", "ok");
                    }
                    if (attempt("text", () -> summary(m)) != null) {
                        say("text", "ok");
                    }
                }
            }
            say("end");
        }
        say("finished");
    }
}
