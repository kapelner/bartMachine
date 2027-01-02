namespace BartMachine;

/// <summary>R's checks of fitted models, as methods of every kind of model (<see cref="ISavedModel"/>): <c>model.CheckCalibration(x)</c>. The engine refuses the kinds that a check is not for, with R's
/// reasons. The result of each is a <see cref="ModelCheck"/>.</summary>
public static unsafe class ModelChecks
{
    /// <summary>R's <c>check_calibration()</c>: whether the predictive distributions fit the responses of rows that the model did not see: the folds of the training data, or new data. For numbers it tests
    /// the probability integral transform and gives the coverage of the prediction intervals, for classes it compares the predicted probabilities with the shares observed. Of regressions, classifications,
    /// ordinal, multiclass, count and hurdle models, not of quantiles.
    /// The tests but "coverage" are averages over the records: prediction intervals that are too wide for small
    /// predictions and too narrow for large ones can pass them. "coverage" and the table <see
    /// cref="ModelCheck.CoverageByPrediction"/> look at groups of records by the size of the held-out prediction (4,
    /// <see cref="CheckOptions.NumGroups"/>): whether the 90% intervals (<see cref="CheckOptions.CoverageLevel"/>)
    /// contain 90% of the responses in each. If they do not, fit a heteroskedastic model, whose intervals follow the
    /// noise.</summary>
    /// <param name="model">The model.</param>
    /// <param name="training">The data the model was fitted to, as for the fit; null is possible with new data, as for a loaded model.</param>
    /// <param name="options"><see cref="CheckOptions.NewData"/>, <see cref="CheckOptions.NewY"/>, <see cref="CheckOptions.NewExposure"/>, <see cref="CheckOptions.NewYUpper"/>, <see cref="CheckOptions.KFolds"/>, <see cref="CheckOptions.FoldsVec"/>, <see cref="CheckOptions.NumBins"/>, <see cref="CheckOptions.NumGroups"/>, <see cref="CheckOptions.CoverageLevel"/>, <see cref="CheckOptions.ConfLevel"/>, <see cref="CheckOptions.Seed"/>, <see cref="CheckOptions.Plot"/>; null: R's defaults.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <returns>The check.</returns>
    /// <exception cref="ArgumentException">If the check does not support the model or an argument is wrong, with R's reason.</exception>
    public static ModelCheck CheckCalibration(this ISavedModel model, BartData? training, CheckOptions? options = null, int numThreads = 0, IProgress<double>? progress = null,
        CancellationToken cancellationToken = default)
    {
        CheckOptions o = options ?? new CheckOptions();
        o.Require(nameof(CheckCalibration), nameof(CheckOptions.NewData), nameof(CheckOptions.NewY), nameof(CheckOptions.NewExposure), nameof(CheckOptions.NewYUpper), nameof(CheckOptions.KFolds), nameof(CheckOptions.FoldsVec), nameof(CheckOptions.NumBins), nameof(CheckOptions.NumGroups), nameof(CheckOptions.CoverageLevel), nameof(CheckOptions.ConfLevel), nameof(CheckOptions.Seed), nameof(CheckOptions.Plot));
        return Run(Native.bart_check_calibration, model, training, o, numThreads, progress, cancellationToken);
    }

    /// <summary>R's <c>log_predictive_density()</c>: the log density of the responses of rows that the model did not see, a measure to compare models with; larger is better. Of the models that
    /// <see cref="CheckCalibration"/> takes.</summary>
    /// <param name="model">The model.</param>
    /// <param name="training">The data the model was fitted to, as for the fit; null is possible with new data, as for a loaded model.</param>
    /// <param name="options"><see cref="CheckOptions.NewData"/>, <see cref="CheckOptions.NewY"/>, <see cref="CheckOptions.NewExposure"/>, <see cref="CheckOptions.NewYUpper"/>, <see cref="CheckOptions.KFolds"/>, <see cref="CheckOptions.FoldsVec"/>, <see cref="CheckOptions.Seed"/>; null: R's defaults.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <returns>The check.</returns>
    /// <exception cref="ArgumentException">If the check does not support the model or an argument is wrong, with R's reason.</exception>
    public static ModelCheck LogPredictiveDensity(this ISavedModel model, BartData? training, CheckOptions? options = null, int numThreads = 0, IProgress<double>? progress = null,
        CancellationToken cancellationToken = default)
    {
        CheckOptions o = options ?? new CheckOptions();
        o.Require(nameof(LogPredictiveDensity), nameof(CheckOptions.NewData), nameof(CheckOptions.NewY), nameof(CheckOptions.NewExposure), nameof(CheckOptions.NewYUpper), nameof(CheckOptions.KFolds), nameof(CheckOptions.FoldsVec), nameof(CheckOptions.Seed));
        return Run(Native.bart_log_predictive_density, model, training, o, numThreads, progress, cancellationToken);
    }

    /// <summary>R's <c>check_posterior_predictive()</c>: whether statistics of the responses, also your own (<see cref="Statistic"/>), are like those of responses that the model simulates. Of regressions,
    /// counts and hurdle models without censored responses.</summary>
    /// <param name="model">The model.</param>
    /// <param name="training">The data the model was fitted to, as for the fit. A loaded model is refused.</param>
    /// <param name="options"><see cref="CheckOptions.Statistics"/>, <see cref="CheckOptions.Predictions"/>, <see cref="CheckOptions.KFolds"/>, <see cref="CheckOptions.FoldsVec"/>, <see cref="CheckOptions.NumDraws"/>, <see cref="CheckOptions.ConfLevel"/>, <see cref="CheckOptions.Seed"/>, <see cref="CheckOptions.Plot"/>; null: R's defaults.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <returns>The check.</returns>
    /// <exception cref="ArgumentException">If the check does not support the model or an argument is wrong, with R's reason.</exception>
    public static ModelCheck CheckPosteriorPredictive(this ISavedModel model, BartData? training, CheckOptions? options = null, int numThreads = 0, IProgress<double>? progress = null,
        CancellationToken cancellationToken = default)
    {
        CheckOptions o = options ?? new CheckOptions();
        o.Require(nameof(CheckPosteriorPredictive), nameof(CheckOptions.Statistics), nameof(CheckOptions.Predictions), nameof(CheckOptions.KFolds), nameof(CheckOptions.FoldsVec), nameof(CheckOptions.NumDraws), nameof(CheckOptions.ConfLevel), nameof(CheckOptions.Seed), nameof(CheckOptions.Plot));
        return Run(Native.bart_check_posterior_predictive, model, training, o, numThreads, progress, cancellationToken);
    }

    /// <summary>R's <c>check_survival_predictions()</c>: discrimination, calibration by groups of risk and Brier scores of predicted survival. Of survival models with one type of event and of regressions
    /// of times with right-censored ones.</summary>
    /// <param name="model">The model.</param>
    /// <param name="training">The data the model was fitted to, as for the fit; null is possible with new data, as for a loaded model.</param>
    /// <param name="options"><see cref="CheckOptions.NewData"/>, <see cref="CheckOptions.NewTime"/>, <see cref="CheckOptions.NewEvent"/>, <see cref="CheckOptions.Times"/>, <see cref="CheckOptions.NumGroups"/>, <see cref="CheckOptions.LogScale"/>, <see cref="CheckOptions.KFolds"/>, <see cref="CheckOptions.FoldsVec"/>, <see cref="CheckOptions.ConfLevel"/>, <see cref="CheckOptions.Seed"/>, <see cref="CheckOptions.Plot"/>; null: R's defaults.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <returns>The check.</returns>
    /// <exception cref="ArgumentException">If the check does not support the model or an argument is wrong, with R's reason.</exception>
    public static ModelCheck CheckSurvivalPredictions(this ISavedModel model, BartData? training, CheckOptions? options = null, int numThreads = 0, IProgress<double>? progress = null,
        CancellationToken cancellationToken = default)
    {
        CheckOptions o = options ?? new CheckOptions();
        o.Require(nameof(CheckSurvivalPredictions), nameof(CheckOptions.NewData), nameof(CheckOptions.NewTime), nameof(CheckOptions.NewEvent), nameof(CheckOptions.Times), nameof(CheckOptions.NumGroups), nameof(CheckOptions.LogScale), nameof(CheckOptions.KFolds), nameof(CheckOptions.FoldsVec), nameof(CheckOptions.ConfLevel), nameof(CheckOptions.Seed), nameof(CheckOptions.Plot));
        return Run(Native.bart_check_survival_predictions, model, training, o, numThreads, progress, cancellationToken);
    }

    /// <summary>R's <c>check_causal_assumptions()</c>: the overlap of the propensity scores, the balance of the covariates before and after weighting, and how strong an unmeasured confounder would have to be
    /// to explain the effect. Of causal models and Bayesian causal forests.</summary>
    /// <param name="model">The model.</param>
    /// <param name="training">The covariates the model was fitted to, as for the fit. A loaded model is refused.</param>
    /// <param name="options"><see cref="CheckOptions.Estimand"/>, <see cref="CheckOptions.Propensity"/>, <see cref="CheckOptions.KFolds"/>, <see cref="CheckOptions.FoldsVec"/>, <see cref="CheckOptions.ConfLevel"/>, <see cref="CheckOptions.Seed"/>, <see cref="CheckOptions.Plot"/>; null: R's defaults.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <returns>The check.</returns>
    /// <exception cref="ArgumentException">If the check does not support the model or an argument is wrong, with R's reason.</exception>
    public static ModelCheck CheckCausalAssumptions(this ISavedModel model, BartData? training, CheckOptions? options = null, int numThreads = 0, IProgress<double>? progress = null,
        CancellationToken cancellationToken = default)
    {
        CheckOptions o = options ?? new CheckOptions();
        o.Require(nameof(CheckCausalAssumptions), nameof(CheckOptions.Estimand), nameof(CheckOptions.Propensity), nameof(CheckOptions.KFolds), nameof(CheckOptions.FoldsVec), nameof(CheckOptions.ConfLevel), nameof(CheckOptions.Seed), nameof(CheckOptions.Plot));
        return Run(Native.bart_check_causal_assumptions, model, training, o, numThreads, progress, cancellationToken);
    }

    /// <summary>R's <c>check_systematic_error_regions()</c>: searches for regions of the predictors in which the errors of prediction do not average to zero. Of regressions, classifications of two classes,
    /// counts and hurdle models; with censored responses only at new data.</summary>
    /// <param name="model">The model.</param>
    /// <param name="training">The data the model was fitted to, as for the fit; null is possible with new data, as for a loaded model.</param>
    /// <param name="options"><see cref="CheckOptions.NewData"/>, <see cref="CheckOptions.NewY"/>, <see cref="CheckOptions.NewExposure"/>, <see cref="CheckOptions.SearchIn"/>, <see cref="CheckOptions.MaxDepth"/>, <see cref="CheckOptions.MinSize"/>, <see cref="CheckOptions.NumSignFlips"/>, <see cref="CheckOptions.KFolds"/>, <see cref="CheckOptions.FoldsVec"/>, <see cref="CheckOptions.ConfLevel"/>, <see cref="CheckOptions.Seed"/>, <see cref="CheckOptions.Plot"/>; null: R's defaults.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <returns>The check.</returns>
    /// <exception cref="ArgumentException">If the check does not support the model or an argument is wrong, with R's reason.</exception>
    public static ModelCheck CheckSystematicErrorRegions(this ISavedModel model, BartData? training, CheckOptions? options = null, int numThreads = 0, IProgress<double>? progress = null,
        CancellationToken cancellationToken = default)
    {
        CheckOptions o = options ?? new CheckOptions();
        o.Require(nameof(CheckSystematicErrorRegions), nameof(CheckOptions.NewData), nameof(CheckOptions.NewY), nameof(CheckOptions.NewExposure), nameof(CheckOptions.SearchIn), nameof(CheckOptions.MaxDepth), nameof(CheckOptions.MinSize), nameof(CheckOptions.NumSignFlips), nameof(CheckOptions.KFolds), nameof(CheckOptions.FoldsVec), nameof(CheckOptions.ConfLevel), nameof(CheckOptions.Seed), nameof(CheckOptions.Plot));
        return Run(Native.bart_check_systematic_error_regions, model, training, o, numThreads, progress, cancellationToken);
    }

    /// <summary>R's <c>check_extrapolation()</c>: which rows of new data are so unlike the training data that their predictions are extrapolations. Of regressions, classifications, ordinal and multiclass
    /// models.</summary>
    /// <param name="model">The model.</param>
    /// <param name="training">The data the model was fitted to, as for the fit. A loaded model is refused.</param>
    /// <param name="newData">The rows to check.</param>
    /// <param name="plot">Whether the result has R's figure.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <returns>The check.</returns>
    /// <exception cref="ArgumentException">If the check does not support the model or an argument is wrong, with R's reason.</exception>
    public static ModelCheck CheckExtrapolation(this ISavedModel model, BartData? training, BartData? newData, bool plot = true, int numThreads = 0, CancellationToken cancellationToken = default) =>
        Run((type, pointer, table, o, threads, _, _, results) => Native.bart_check_extrapolation(type, pointer, table, o, threads, results), model, training,
            new CheckOptions { NewData = newData, Plot = plot }, numThreads, null, cancellationToken);

    /// <summary>The classes of the model in the order of their codes; null: its response is of numbers.</summary>
    private static IReadOnlyList<string>? Classes(ISavedModel model) => model switch
    {
        BartModel m => m.Labels is ClassLabels labels ? [labels.Negative, labels.Positive] : null,
        ExtendedModel m => m.CodedClasses,
        MulticlassModel m => m.ClassLabels,
        _ => null,
    };

    private delegate int Check(int modelType, nint model, nint training, Native.CheckOptions* options, int numThreads, delegate* unmanaged[Cdecl]<double, nint, int> progress, nint user, nint* results);

    private static ModelCheck Run(Check check, ISavedModel model, BartData? training, CheckOptions options, int numThreads, IProgress<double>? progress, CancellationToken cancel)
    {
        ArgumentNullException.ThrowIfNull(model);
        (int type, System.Runtime.InteropServices.SafeHandle handle) = model switch // BART_OF_MODEL and the values after it
        {
            BartModel m => (0, (System.Runtime.InteropServices.SafeHandle)m.model),
            ExtendedModel m => (1, m.model),
            MulticlassModel m => (2, m.model),
            WrapperModel m => (3, m.model),
            BcfModel m => (4, m.model),
            _ => throw new ArgumentException("not a model of this package", nameof(model)),
        };
        int threads = Bart.Threads(numThreads);
        nint found = 0;
        bool held = false;
        try
        {
            handle.DangerousAddRef(ref held); // refuses a model that is disposed of
            CheckOptions.UseTable(training, table => options.Use(Classes(model), o =>
            {
                var run = new Native.Run(progress, cancel);
                run.Make(user =>
                {
                    nint r = 0;
                    int status = check(type, handle.DangerousGetHandle(), table, o, threads, run.Progress, user, &r);
                    found = r;
                    return status;
                });
            }));
        }
        finally
        {
            if (held)
            {
                handle.DangerousRelease();
            }
        }
        Func<double[], double>[] functions = options.Statistics?.Where(s => s.Function != null).Select(s => s.Function!).ToArray() ?? [];
        return new ModelCheck(functions.Length == 0 ? found : Finish(found, functions), options.Plot ?? true);
    }

    /// <summary>Applies the user's statistics to the responses and to every simulated set of them, and frees the unfinished results.</summary>
    private static nint Finish(nint unfinished, Func<double[], double>[] functions)
    {
        try
        {
            NamedArrays r = NamedArrays.CopyOf(unfinished);
            double[] y = r.Vector("y"), simulated = r.Vector("replicates");
            int n = y.Length, sets = (int)r["replicates"].Dims[1];
            double[] observed = Array.ConvertAll(functions, f => f([.. y]));
            double[] replicated = functions.SelectMany(f => Enumerable.Range(0, sets).Select(s => f(simulated[(s * n)..((s + 1) * n)]))).ToArray();
            nint finished = 0;
            fixed (double* ofData = observed, ofSets = replicated)
            {
                Native.Check(Native.bart_finish_posterior_predictive(unfinished, ofData, ofSets, functions.Length, &finished));
            }
            return finished;
        }
        finally
        {
            Native.bart_results_free(unfinished);
        }
    }
}
