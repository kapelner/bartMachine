package io.github.kapelner.bartmachine;

import static java.lang.foreign.ValueLayout.ADDRESS;
import static java.lang.foreign.ValueLayout.JAVA_BYTE;
import static java.lang.foreign.ValueLayout.JAVA_DOUBLE;
import static java.lang.foreign.ValueLayout.JAVA_INT;
import static java.lang.foreign.ValueLayout.JAVA_LONG;

import java.lang.foreign.Arena;
import java.lang.foreign.MemorySegment;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;

/** The calls of the engine for an ordinal response: its data and options are the same in all of them. {@link Bart} has the public methods. */
final class OrdinalFits {
    private OrdinalFits() {}

    /** The arguments that all functions of the engine for an ordinal response share, in the memory of one call. */
    record Given(MemorySegment table, MemorySegment level, MemorySegment labels, int numLabels, MemorySegment options, MemorySegment extendedOptions,
            Native.ProgressCall progress, MemorySegment stub, Arena arena) {}

    @FunctionalInterface
    interface Work<T> {
        T run(Given given);
    }

    /** A call that gives results. */
    @FunctionalInterface
    interface ResultsCall {
        int run(Given given, MemorySegment out) throws Throwable;
    }

    static <T> T call(DataTable data, String[] response, List<String> labels, BartOptions options, ExtendedOptions extendedOptions, RunOptions run, Work<T> work) {
        if (response.length != data.rows()) {
            throw new IllegalArgumentException("the response has " + response.length + " values, the data " + data.rows() + " rows");
        }
        int[] level = new int[response.length];
        for (int i = 0; i < level.length; i++) {
            level[i] = labels.indexOf(response[i]);
            if (level[i] < 0) {
                throw new IllegalArgumentException("\"" + response[i] + "\" is not one of the labels");
            }
        }
        List<T> result = new ArrayList<>();
        data.use((table, arena) -> {
            Native.ProgressCall progress = Native.ProgressCall.of(run);
            result.add(work.run(new Given(table, arena.allocateFrom(JAVA_INT, level), ExtendedModel.labelNames(labels, arena), labels.size(),
                    options.forCall(data, false, arena), extendedOptions.forCall(null, data.rows(), arena), progress, Native.ProgressCall.stub(progress, arena), arena)));
        });
        return result.get(0);
    }

    static Results results(Given g, ResultsCall call) {
        MemorySegment out = g.arena().allocate(ADDRESS);
        Native.call(() -> call.run(g, out), g.progress());
        return Results.take(out.get(ADDRESS, 0));
    }

    /** What the trees split on: linear covariates and the random intercepts are no features. */
    static List<String> featureNames(Given g) {
        MemorySegment size = g.arena().allocate(JAVA_LONG);
        Native.call(() -> (int) Native.ORDINAL_FEATURE_NAMES_OF.invokeExact(g.table(), g.options(), g.extendedOptions(), MemorySegment.NULL, size));
        MemorySegment buffer = g.arena().allocate(Math.max(1, size.get(JAVA_LONG, 0)));
        Native.call(() -> (int) Native.ORDINAL_FEATURE_NAMES_OF.invokeExact(g.table(), g.options(), g.extendedOptions(), buffer, size));
        String all = new String(buffer.asSlice(0, size.get(JAVA_LONG, 0)).toArray(JAVA_BYTE), StandardCharsets.UTF_8);
        return all.isEmpty() ? List.of() : List.of(all.split("\0"));
    }

    static OrdinalCrossValidation kFoldCv(DataTable data, String[] response, List<String> labels, BartOptions options, ExtendedOptions extendedOptions, Grid grid,
            int[] fromOne, int numFolds, CvOptions.Loss loss, RunOptions run) {
        return call(data, response, labels, options, extendedOptions, run, g -> {
            MemorySegment points = grid.forCall(g.arena());
            MemorySegment fold = fromOne == null ? MemorySegment.NULL : g.arena().allocateFrom(JAVA_INT, fromOne);
            return OrdinalCrossValidation.of(results(g, (a, out) -> (int) Native.ORDINAL_K_FOLD_CV.invokeExact(a.table(), a.level(), a.labels(), a.numLabels(), a.options(),
                    a.extendedOptions(), points, fold, numFolds, loss.ordinal(), run.numThreads(), a.stub(), MemorySegment.NULL, out)), labels);
        });
    }

    static CvFit<ExtendedModel> fitCv(DataTable data, String[] response, List<String> labels, BartOptions options, ExtendedOptions extendedOptions, CvOptions cvOptions,
            RunOptions run) {
        return call(data, response, labels, options, extendedOptions, run, g -> {
            MemorySegment cv = cvOptions.forOrdinalCall(data.rows(), g.arena());
            if (run.verbose()) {
                Native.message((buffer, size) ->
                        (int) Native.ORDINAL_CV_MESSAGES.invokeExact(g.options(), g.extendedOptions(), cv, MemorySegment.NULL, buffer, size));
            }
            MemorySegment out = g.arena().allocate(ADDRESS);
            MemorySegment stats = g.arena().allocate(ADDRESS);
            Native.call(() -> (int) Native.FIT_ORDINAL_CV.invokeExact(g.table(), g.level(), g.labels(), g.numLabels(), g.options(), g.extendedOptions(), cv, run.numThreads(),
                    g.stub(), MemorySegment.NULL, out, stats), g.progress());
            MemorySegment found = stats.get(ADDRESS, 0);
            ExtendedModel model;
            Results copied;
            try {
                model = new ExtendedModel(out.get(ADDRESS, 0));
                if (run.verbose()) {
                    Native.message((buffer, size) -> (int) Native.ORDINAL_CV_MESSAGES.invokeExact(g.options(), g.extendedOptions(), cv, found, buffer, size));
                }
            } finally {
                copied = Results.take(found);
            }
            CvFit<ExtendedModel> fit = CvFit.of(model, copied);
            if (run.verbose()) { // what R prints of the model that is built with the chosen setting
                double cuts = fit.cvStats().get("num_cuts")[0];
                BartOptions chosen = options.toBuilder().numTrees((int) fit.cvStats().get("num_trees")[0]).numCuts(Double.isNaN(cuts) ? 0 : (int) cuts).build();
                ExtendedModel.printFitMessages(g.table(), chosen.forCall(data, false, g.arena()), g.extendedOptions(), 1, null, run, g.arena());
            }
            model.illustrated(run);
            return fit;
        });
    }

    static PermutationTest covImportanceTest(DataTable data, String[] response, List<String> labels, BartOptions options, ExtendedOptions extendedOptions,
            List<String> covariates, int numPermutations, double stopAlpha, RunOptions run) {
        int stopAfter = Bart.permutationStopAfter(stopAlpha, numPermutations);
        return call(data, response, labels, options, extendedOptions, run, g -> {
            int numColumns = covariates.size();
            MemorySegment at = g.arena().allocate(JAVA_INT, Math.max(1, numColumns));
            for (int i = 0; i < numColumns; i++) {
                at.setAtIndex(JAVA_INT, i, data.indexOf(covariates.get(i)));
            }
            MemorySegment fit = g.arena().allocate(JAVA_DOUBLE);
            MemorySegment permuted = g.arena().allocate(JAVA_DOUBLE, Math.max(1, numPermutations));
            MemorySegment done = g.arena().allocate(JAVA_INT);
            MemorySegment p = g.arena().allocate(JAVA_DOUBLE);
            Native.call(() -> (int) Native.ORDINAL_PERMUTATION_TEST.invokeExact(g.table(), g.level(), g.labels(), g.numLabels(), g.options(), g.extendedOptions(), at,
                    numColumns, numPermutations, stopAfter, run.numThreads(), g.stub(), MemorySegment.NULL, fit, permuted, done, p), g.progress());
            return new PermutationTest(fit.get(JAVA_DOUBLE, 0), permuted.asSlice(0, (long) done.get(JAVA_INT, 0) * Double.BYTES).toArray(JAVA_DOUBLE),
                    p.get(JAVA_DOUBLE, 0));
        });
    }

    static VariableImportance investigateVarImportance(DataTable data, String[] response, List<String> labels, BartOptions options, ExtendedOptions extendedOptions,
            int numReplicates, int numTrees, CountType type, RunOptions run) {
        return call(data, response, labels, options.toBuilder().numTrees(numTrees).build(), extendedOptions, run, g -> new VariableImportance(featureNames(g),
                results(g, (a, out) -> (int) Native.ORDINAL_REPLICATE_INCLUSION.invokeExact(a.table(), a.level(), a.labels(), a.numLabels(), a.options(), a.extendedOptions(),
                        numReplicates, type.ordinal(), run.numThreads(), a.stub(), MemorySegment.NULL, out)).matrix("inclusion")));
    }

    static Interactions interactionInvestigator(DataTable data, String[] response, List<String> labels, BartOptions options, ExtendedOptions extendedOptions,
            int numReplicates, int numTrees, RunOptions run) {
        return call(data, response, labels, options.toBuilder().numTrees(numTrees).build(), extendedOptions, run, g -> {
            Results r = results(g, (a, out) -> (int) Native.ORDINAL_REPLICATE_INTERACTIONS.invokeExact(a.table(), a.level(), a.labels(), a.numLabels(), a.options(),
                    a.extendedOptions(), numReplicates, run.numThreads(), a.stub(), MemorySegment.NULL, out));
            return new Interactions(featureNames(g), r.matrix("mean"), r.matrix("sd"), numReplicates);
        });
    }

    static VariableSelection varSelectionByPermute(DataTable data, String[] response, List<String> labels, BartOptions options, ExtendedOptions extendedOptions,
            SelectionOptions settings, RunOptions run) {
        return call(data, response, labels, options, extendedOptions, run, g -> {
            Bart.warnOfPermutations(settings.numPermutations(), settings.alpha(), run);
            Results r = results(g, (a, out) -> (int) Native.ORDINAL_SELECT_VARIABLES.invokeExact(a.table(), a.level(), a.labels(), a.numLabels(), a.options(),
                    a.extendedOptions(), settings.numReplicates(), settings.numPermutations(), settings.numTrees(), settings.alpha(), run.numThreads(), a.stub(),
                    MemorySegment.NULL, out));
            List<String> features = featureNames(g);
            double[] chosen = r.get("chosen"); // columns: local, global max, global SE
            return new VariableSelection(features, r.get("inclusion"), Bart.chosenBy(0, chosen, features), Bart.chosenBy(2, chosen, features),
                    Bart.chosenBy(1, chosen, features), r.get("local_cutoffs"), r.get("global_se_cutoffs"), r.scalar("global_max_cutoff"));
        });
    }

    static VariableSelectionCv varSelectionByPermuteCv(DataTable data, String[] response, List<String> labels, BartOptions options, ExtendedOptions extendedOptions,
            SelectionCvOptions settings, RunOptions run) {
        int[] folds = settings.foldsVec() == null ? null : Bart.foldsFromOne(settings.foldsVec(), data.rows());
        int numFolds = folds == null ? settings.kFolds() : Bart.numFolds(folds);
        return call(data, response, labels, options, extendedOptions, run, g -> {
            Bart.warnOfPermutations(settings.numPermutations(), settings.alpha(), run);
            MemorySegment fold = folds == null ? MemorySegment.NULL : g.arena().allocateFrom(JAVA_INT, folds);
            Results r = results(g, (a, out) -> (int) Native.ORDINAL_SELECT_VARIABLES_CV.invokeExact(a.table(), a.level(), a.labels(), a.numLabels(), a.options(),
                    a.extendedOptions(), fold, numFolds, settings.numReplicates(), settings.numPermutations(), settings.numTrees(), settings.alpha(),
                    settings.numTreesFinal(), run.numThreads(), a.stub(), MemorySegment.NULL, out));
            return Bart.selectionCv(r, featureNames(g));
        });
    }
}
