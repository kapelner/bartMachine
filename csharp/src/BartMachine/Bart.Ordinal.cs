namespace BartMachine;

// What is done with many models of an ordinal response: labels with an order, as an ordered factor in R. The response, the labels and the extended options are those of
// BartMachineOrdinal().
public static unsafe partial class Bart
{
    /// <summary>R's k_fold_cv() of an ordinal response at every point of a grid, with random folds.</summary>
    /// <param name="data">The predictors.</param>
    /// <param name="response">The label of every row.</param>
    /// <param name="labels">The labels from the lowest to the highest, at least three, each of which occurs.</param>
    /// <param name="options">The settings that the grid does not change.</param>
    /// <param name="extendedOptions">Linear covariates, random intercepts and the link; null for none and the probit link.</param>
    /// <param name="grid">The settings to compare, without Nu and Q.</param>
    /// <param name="kFolds">The number of folds, such as 5.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="lossFunction">The error that <see cref="OrdinalCrossValidation.OosError"/> has and <see cref="OrdinalCrossValidation.Best"/> minimizes.</param>
    /// <returns>The probabilities of the levels and their errors.</returns>
    public static OrdinalCrossValidation KFoldCv(BartData data, IReadOnlyList<string> response, IReadOnlyList<string> labels, BartOptions options,
        ExtendedOptions? extendedOptions, Grid grid, int kFolds, int numThreads = 0,
        IProgress<double>? progress = null, CancellationToken cancellationToken = default,
        CvLoss lossFunction = CvLoss.Rps) =>
        RunFolds(data, response, labels, options, extendedOptions, grid, null, kFolds, numThreads, progress, cancellationToken, lossFunction);

    /// <summary>R's k_fold_cv() of an ordinal response at every point of a grid, with given folds.</summary>
    /// <param name="data">The predictors.</param>
    /// <param name="response">The label of every row.</param>
    /// <param name="labels">The labels from the lowest to the highest, at least three, each of which occurs.</param>
    /// <param name="options">The settings that the grid does not change.</param>
    /// <param name="extendedOptions">Linear covariates, random intercepts and the link; null for none and the probit link.</param>
    /// <param name="grid">The settings to compare, without Nu and Q.</param>
    /// <param name="foldsVec">The fold of every row, from 0 to the number of folds - 1.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="lossFunction">The error that <see cref="OrdinalCrossValidation.OosError"/> has and <see cref="OrdinalCrossValidation.Best"/> minimizes.</param>
    /// <returns>The probabilities of the levels and their errors.</returns>
    public static OrdinalCrossValidation KFoldCv(BartData data, IReadOnlyList<string> response, IReadOnlyList<string> labels, BartOptions options,
        ExtendedOptions? extendedOptions, Grid grid, int[] foldsVec, int numThreads = 0,
        IProgress<double>? progress = null, CancellationToken cancellationToken = default,
        CvLoss lossFunction = CvLoss.Rps)
    {
        int[] fromOne = FoldsFromOne(foldsVec, data.Rows);
        return RunFolds(data, response, labels, options, extendedOptions, grid, fromOne, fromOne.Max(), numThreads, progress, cancellationToken, lossFunction);
    }

    private static OrdinalCrossValidation RunFolds(BartData data, IReadOnlyList<string> response, IReadOnlyList<string> labels, BartOptions options,
        ExtendedOptions? extendedOptions, Grid grid, int[]? folds, int numFolds, int numThreads, IProgress<double>? progress, CancellationToken cancellationToken, CvLoss loss)
    {
        List<BartOptions> points = grid.Points(options);
        if (points.Count == 0)
        {
            throw new ArgumentException("the grid has no points", nameof(grid));
        }
        double[] k = points.Select(o => o.K ?? double.NaN).ToArray(), alpha = points.Select(o => o.Alpha).ToArray();
        double[]? q = grid.HasNuOrQ ? points.Select(o => o.Q).ToArray() : null, nu = grid.HasNuOrQ ? points.Select(o => o.Nu).ToArray() : null; // which the engine refuses
        int[] numTrees = points.Select(o => o.NumTrees).ToArray();
        NamedArrays? results = null;
        ExtendedModel.CallOrdinal(data, response, labels, options, extendedOptions, progress, cancellationToken, g => results = g.Results((user, r) =>
        {
            fixed (double* ks = k, qs = q, nus = nu, alphas = alpha)
            fixed (int* trees = numTrees, fold = folds)
            {
                var points_ = new Native.NativeGrid { NumPoints = points.Count, K = ks, Q = qs, Nu = nus, Alpha = alphas, NumTrees = trees };
                return Native.bart_ordinal_k_fold_cv(g.Table, g.Level, g.Labels, g.NumLabels, g.Options, g.ExtendedOptions, &points_, fold, numFolds, (int)loss,
                    Threads(numThreads), g.Run.Progress, user, r);
            }
        }));
        return new OrdinalCrossValidation(results!, labels);
    }

    /// <summary>R's bartMachineCV() of an ordinal response: tries settings by cross-validation and builds the model of all rows with the best one.</summary>
    /// <param name="data">The predictors.</param>
    /// <param name="response">The label of every row.</param>
    /// <param name="labels">The labels from the lowest to the highest, at least three, each of which occurs.</param>
    /// <param name="options">The settings that the cross-validation does not choose.</param>
    /// <param name="extendedOptions">Linear covariates, random intercepts and the link.</param>
    /// <param name="cvOptions">The settings to try, without NuQCvs, the folds, the loss (by default <see cref="CvLoss.Rps"/>) and the search; with the link Cloglog, whose
    /// prior has no k, only one value of it.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="verbose">Print what R prints of the settings and of the final model.</param>
    /// <param name="printTreeIllustrations">Whether to also draw the trees of the model to PNG files in the working directory, as <see cref="BartMachineOrdinal"/> does.</param>
    /// <returns>The model and what the cross-validation found.</returns>
    public static CvFit<ExtendedModel> BartMachineCV(BartData data, IReadOnlyList<string> response, IReadOnlyList<string> labels, BartOptions? options = null,
        ExtendedOptions? extendedOptions = null, CvOptions? cvOptions = null, int numThreads = 0,
        IProgress<double>? progress = null, CancellationToken cancellationToken = default,
        bool verbose = false, bool printTreeIllustrations = false)
    {
        CvFit<ExtendedModel>? result = null;
        ExtendedModel.CallOrdinal(data, response, labels, options, extendedOptions, progress, cancellationToken, g => (cvOptions ?? new CvOptions()).ForCall(data.Rows, cv =>
        {
            Native.Message(verbose, (buffer, size) => Native.bart_ordinal_cv_messages(g.Options, g.ExtendedOptions, cv, 0, buffer, size));
            nint handle = 0, stats = 0;
            g.Run.Make(user =>
            {
                nint built = 0, s = 0;
                int status = Native.bart_fit_ordinal_cv(g.Table, g.Level, g.Labels, g.NumLabels, g.Options, g.ExtendedOptions, cv, Threads(numThreads), g.Run.Progress, user,
                    &built, &s);
                (handle, stats) = (built, s);
                return status;
            });
            ExtendedModel? model = null;
            NamedArrays found = NamedArrays.After(stats, () =>
            {
                model = new ExtendedModel(handle);
                Native.Message(verbose, (buffer, size) => Native.bart_ordinal_cv_messages(g.Options, g.ExtendedOptions, cv, stats, buffer, size));
            });
            result = CvFit<ExtendedModel>.Of(model!, found);
            if (verbose) // what R prints of the model that is built with the chosen setting
            {
                double cuts = result.CvStats.Vector("num_cuts")[0];
                BartOptions chosen = (options ?? new BartOptions()) with
                {
                    NumTrees = (int)result.CvStats.Vector("num_trees")[0], NumCuts = double.IsNaN(cuts) ? 0 : (int)cuts,
                };
                chosen.ForCall(data, false, o =>
                    Native.Message(verbose, (buffer, size) => Native.bart_extended_fit_messages(g.Table, o, g.ExtendedOptions, 1, null, 0, buffer, size)));
            }
        }, CvLoss.Rps));
        result!.Model.Illustrated(printTreeIllustrations, verbose, cancellationToken);
        return result;
    }

    /// <summary><c>BartMachineCV</c> of an ordinal response in the background, as <see cref="BartMachineNoWait"/>. A stop while it cross-validates leaves no
    /// model; one after that only shortens the last model.</summary>
    /// <param name="data">The predictors.</param>
    /// <param name="response">The label of every row.</param>
    /// <param name="labels">The labels from the lowest to the highest, at least three, each of which occurs.</param>
    /// <param name="options">The settings that the cross-validation does not choose.</param>
    /// <param name="extendedOptions">Linear covariates, random intercepts and the link.</param>
    /// <param name="cvOptions">The settings to try, without NuQCvs, the folds, the loss (by default <see cref="CvLoss.Rps"/>) and the search; with the link Cloglog, whose
    /// prior has no k, only one value of it.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="verbose">Whether to print what R prints with <c>verbose = TRUE</c>, now and when the build is asked or stopped.</param>
    /// <param name="printTreeIllustrations">Whether to also draw the trees of the model to PNG files in the working directory, as <see cref="BartMachineOrdinal"/> does.</param>
    /// <returns>The build, whose <see cref="BartMachineBuild{TModel}.BartMachineWait"/> returns the model and what the cross-validation found.</returns>
    public static BartMachineBuild<CvFit<ExtendedModel>> BartMachineCVNoWait(BartData data, IReadOnlyList<string> response, IReadOnlyList<string> labels,
        BartOptions? options = null, ExtendedOptions? extendedOptions = null, CvOptions? cvOptions = null, int numThreads = 0, bool verbose = false,
        bool printTreeIllustrations = false) =>
        ExtendedModel.StartOrdinalCv(data, response, labels, options, extendedOptions, cvOptions, numThreads, verbose, printTreeIllustrations);

    /// <summary>R's cov_importance_test() of an ordinal response: the fits are in-sample ranked probability scores, small for a good fit.</summary>
    /// <param name="data">The predictors.</param>
    /// <param name="response">The label of every row.</param>
    /// <param name="labels">The labels from the lowest to the highest, at least three, each of which occurs.</param>
    /// <param name="options">The settings of the model.</param>
    /// <param name="extendedOptions">Linear covariates, random intercepts and the link.</param>
    /// <param name="covariates">The columns to permute together, also linear covariates and that of the random intercepts; none: all, by permuting the response.</param>
    /// <param name="numPermutations">The number of permutations, such as 100.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="stopAlpha">R's stop_alpha: ends the test early once the p-value must be above it; NaN for all permutations.</param>
    /// <returns>The scores and the p-value.</returns>
    public static PermutationTestResult CovImportanceTest(BartData data, IReadOnlyList<string> response, IReadOnlyList<string> labels, BartOptions options,
        ExtendedOptions? extendedOptions, IReadOnlyList<string> covariates, int numPermutations, int numThreads = 0,
        IProgress<double>? progress = null, CancellationToken cancellationToken = default,
        double stopAlpha = double.NaN)
    {
        int stopAfter = PermutationStopAfter(stopAlpha, numPermutations);
        int[] at = [.. covariates.Select(data.IndexOf), 0]; // never empty, so that there is an address
        double[] permuted = new double[Math.Max(1, numPermutations)];
        (double Fit, double P, int Done) found = default;
        ExtendedModel.CallOrdinal(data, response, labels, options, extendedOptions, progress, cancellationToken, g => g.Run.Make(user =>
        {
            double fit = 0, p = 0;
            int done = 0;
            fixed (int* columns = at)
            fixed (double* to = permuted)
            {
                int status = Native.bart_ordinal_permutation_test(g.Table, g.Level, g.Labels, g.NumLabels, g.Options, g.ExtendedOptions, columns, covariates.Count,
                    numPermutations, stopAfter, Threads(numThreads), g.Run.Progress, user, &fit, to, &done, &p);
                found = (fit, p, done);
                return status;
            }
        }));
        return new PermutationTestResult(found.Fit, permuted[..found.Done], found.P);
    }

    /// <summary>R's investigate_var_importance() of an ordinal response. Linear covariates and random intercepts are no features.</summary>
    /// <param name="data">The predictors.</param>
    /// <param name="response">The label of every row.</param>
    /// <param name="labels">The labels from the lowest to the highest, at least three, each of which occurs.</param>
    /// <param name="options">The settings of the models, but for the number of trees.</param>
    /// <param name="extendedOptions">Linear covariates, random intercepts and the link.</param>
    /// <param name="numReplicates">The number of models.</param>
    /// <param name="numTrees">The trees of each: few trees make the features compete.</param>
    /// <param name="type">Whether to count the splits on a feature or the trees that use it.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <returns>The shares.</returns>
    public static VariableImportance InvestigateVarImportance(BartData data, IReadOnlyList<string> response, IReadOnlyList<string> labels, BartOptions? options = null,
        ExtendedOptions? extendedOptions = null, int numReplicates = 5, int numTrees = 20, CountType type = CountType.Splits, int numThreads = 0,
        IProgress<double>? progress = null, CancellationToken cancellationToken = default)
    {
        VariableImportance? result = null;
        BartOptions settings = (options ?? new BartOptions()) with { NumTrees = numTrees };
        ExtendedModel.CallOrdinal(data, response, labels, settings, extendedOptions, progress, cancellationToken, g => result = new VariableImportance(g.FeatureNames(),
            g.Results((user, r) => Native.bart_ordinal_replicate_inclusion(g.Table, g.Level, g.Labels, g.NumLabels, g.Options, g.ExtendedOptions, numReplicates, (int)type,
                Threads(numThreads), g.Run.Progress, user, r)).Matrix("inclusion")));
        return result!;
    }

    /// <summary>R's interaction_investigator() of an ordinal response.</summary>
    /// <param name="data">The predictors.</param>
    /// <param name="response">The label of every row.</param>
    /// <param name="labels">The labels from the lowest to the highest, at least three, each of which occurs.</param>
    /// <param name="options">The settings of the models, but for the number of trees.</param>
    /// <param name="extendedOptions">Linear covariates, random intercepts and the link.</param>
    /// <param name="numReplicates">The number of models.</param>
    /// <param name="numTrees">The trees of each.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <returns>The counts.</returns>
    public static Interactions InteractionInvestigator(BartData data, IReadOnlyList<string> response, IReadOnlyList<string> labels, BartOptions? options = null,
        ExtendedOptions? extendedOptions = null, int numReplicates = 5, int numTrees = 20, int numThreads = 0,
        IProgress<double>? progress = null, CancellationToken cancellationToken = default)
    {
        Interactions? result = null;
        BartOptions settings = (options ?? new BartOptions()) with { NumTrees = numTrees };
        ExtendedModel.CallOrdinal(data, response, labels, settings, extendedOptions, progress, cancellationToken, g =>
        {
            NamedArrays r = g.Results((user, to) => Native.bart_ordinal_replicate_interactions(g.Table, g.Level, g.Labels, g.NumLabels, g.Options, g.ExtendedOptions,
                numReplicates, Threads(numThreads), g.Run.Progress, user, to));
            result = new Interactions(g.FeatureNames(), r.Matrix("mean"), r.Matrix("sd"), numReplicates);
        });
        return result!;
    }

    /// <summary>R's var_selection_by_permute() of an ordinal response. The selection is among the features of the trees: linear covariates and random
    /// intercepts are in every model. As in R, the models that select have one chain per thread, so the result depends on <paramref name="numThreads"/>.</summary>
    /// <param name="data">The predictors.</param>
    /// <param name="response">The label of every row.</param>
    /// <param name="labels">The labels from the lowest to the highest, at least three, each of which occurs.</param>
    /// <param name="options">The settings of the models.</param>
    /// <param name="extendedOptions">Linear covariates, random intercepts and the link.</param>
    /// <param name="numReplicates">The models whose shares are averaged.</param>
    /// <param name="numPermutations">The models of permuted responses, at least 1 / alpha - 1.</param>
    /// <param name="numTrees">The trees of each model.</param>
    /// <param name="alpha">The level.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="verbose">Warn, as R does, if there are too few permutations for any selection.</param>
    /// <returns>The features that each rule chooses.</returns>
    public static VariableSelection VarSelectionByPermute(BartData data, IReadOnlyList<string> response, IReadOnlyList<string> labels, BartOptions options,
        ExtendedOptions? extendedOptions, int numReplicates, int numPermutations, int numTrees, double alpha, int numThreads = 0,
        IProgress<double>? progress = null, CancellationToken cancellationToken = default,
        bool verbose = false)
    {
        Native.Warning(verbose, (buffer, size) => Native.bart_permutations_warning(numPermutations, alpha, buffer, size));
        VariableSelection? result = null;
        ExtendedModel.CallOrdinal(data, response, labels, options, extendedOptions, progress, cancellationToken, g =>
        {
            NamedArrays r = g.Results((user, to) => Native.bart_ordinal_select_variables(g.Table, g.Level, g.Labels, g.NumLabels, g.Options, g.ExtendedOptions, numReplicates,
                numPermutations, numTrees, alpha, Threads(numThreads), g.Run.Progress, user, to));
            IReadOnlyList<string> features = g.FeatureNames();
            double[,] chosen = r.Matrix("chosen");
            string[] Rule(int rule) => features.Where((_, j) => chosen[j, rule] != 0).ToArray();
            result = new VariableSelection(features, r.Vector("inclusion"), Rule(0), Rule(2), Rule(1), r.Vector("local_cutoffs"), r.Vector("global_se_cutoffs"),
                r.Scalar("global_max_cutoff")); // the engine's order: local, max, SE
        });
        return result!;
    }

    /// <summary>R's var_selection_by_permute_cv() of an ordinal response, whose rules are compared by the ranked probability score. The selection is among the features of the trees: linear covariates and random
    /// intercepts are in every model. As in R, the models that select have one chain per thread, so the result depends on <paramref name="numThreads"/>.</summary>
    /// <param name="data">The predictors.</param>
    /// <param name="response">The label of every row.</param>
    /// <param name="labels">The labels from the lowest to the highest, at least three, each of which occurs.</param>
    /// <param name="options">The settings of the models.</param>
    /// <param name="extendedOptions">Linear covariates, random intercepts and the link.</param>
    /// <param name="kFolds">The number of random folds.</param>
    /// <param name="foldsVec">The fold of every row, from 0; null for random folds.</param>
    /// <param name="numReplicates">The models whose shares are averaged.</param>
    /// <param name="numPermutations">The models of permuted responses, at least 1 / alpha - 1.</param>
    /// <param name="numTrees">The trees of the models that select.</param>
    /// <param name="alpha">The level.</param>
    /// <param name="numTreesFinal">The trees of the models that predict with the selected features.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="verbose">Warn, as R does, if there are too few permutations for any selection.</param>
    /// <returns>The best rule and the features it chooses.</returns>
    public static VariableSelectionCv VarSelectionByPermuteCv(BartData data, IReadOnlyList<string> response, IReadOnlyList<string> labels, BartOptions? options = null,
        ExtendedOptions? extendedOptions = null, int kFolds = 5, IReadOnlyList<int>? foldsVec = null, int numReplicates = 5, int numPermutations = 100, int numTrees = 20,
        double alpha = 0.05, int numTreesFinal = 50, int numThreads = 0,
        IProgress<double>? progress = null, CancellationToken cancellationToken = default, bool verbose = false)
    {
        ArgumentNullException.ThrowIfNull(data);
        Native.Warning(verbose, (buffer, size) => Native.bart_permutations_warning(numPermutations, alpha, buffer, size));
        int[]? fromOne = foldsVec == null ? null : FoldsFromOne(foldsVec, data.Rows);
        VariableSelectionCv? result = null;
        ExtendedModel.CallOrdinal(data, response, labels, options, extendedOptions, progress, cancellationToken, g =>
        {
            NamedArrays r = g.Results((user, to) =>
            {
                fixed (int* fold = fromOne)
                {
                    return Native.bart_ordinal_select_variables_cv(g.Table, g.Level, g.Labels, g.NumLabels, g.Options, g.ExtendedOptions, fold, fromOne?.Max() ?? kFolds,
                        numReplicates, numPermutations, numTrees, alpha, numTreesFinal, Threads(numThreads), g.Run.Progress, user, to);
                }
            });
            result = SelectionCv(r, g.FeatureNames());
        });
        return result!;
    }

    private static VariableSelectionCv SelectionCv(NamedArrays results, IReadOnlyList<string> features)
    {
        NamedArrays found = results.Shifted(-1, "folds");
        double[,] chosen = found.Matrix("chosen");
        return new VariableSelectionCv((SelectionRule)(int)found.Scalar("best_method"), found.Integers("important_vars_cv").Select(j => features[j]).ToArray(),
            found.Matrix("error_by_method"), found.Integers("folds"), features, found.Vector("inclusion"),
            Enum.GetValues<SelectionRule>().ToDictionary(rule => rule, rule => (IReadOnlyList<string>)features.Where((_, j) => chosen[j, (int)rule] != 0).ToArray()));
    }
}
