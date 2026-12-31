namespace BartMachine;

/// <summary>How far a <see cref="BartMachineBuild{TModel}"/> is: what R's <c>bart_machine_progress()</c> returns.</summary>
public sealed class BuildProgress
{
    private readonly NamedArrays results;

    internal BuildProgress(NamedArrays results, IReadOnlyList<string>? models, BuildConvergence? convergence) =>
        (this.results, Models, Convergence) = (results, models, convergence);

    private double? Known(string name) => results.ContainsKey(name) && Number(name) is var value && !double.IsNaN(value) ? value : null;

    private double Number(string name) => results[name].ToScalar();

    /// <summary>The names of the models that belong together, if the build has several: propensity scores and outcome, the types of event, the two parts of a hurdle model, the binary
    /// models of the sequential multiclass method. They are the columns of <see cref="IterationsByModel"/>; null for a single model.</summary>
    public IReadOnlyList<string>? Models { get; }

    /// <summary>How many iterations each chain has done, burn-in included; with several <see cref="Models"/>, those of every chain of the first one, then of the second, ...</summary>
    public int[] Iterations => Array.ConvertAll(results["iterations"].Values, v => (int)v);

    /// <summary>How many iterations each chain (first index) of each model (second index) has done, burn-in included.</summary>
    public int[,] IterationsByModel
    {
        get
        {
            int[] all = Iterations;
            int columns = Models?.Count ?? 1, rows = all.Length / columns;
            int[,] byModel = new int[rows, columns];
            for (int i = 0; i < all.Length; i++)
            {
                byModel[i % rows, i / rows] = all[i];
            }
            return byModel;
        }
    }

    /// <summary>How many each will do; with several <see cref="Models"/>, the sum of <see cref="NumIterationsByModel"/>.</summary>
    public int NumIterations => (int)results["num_iterations"].Values.Sum();

    /// <summary>How many iterations a chain of each model will do; one number for a single model.</summary>
    public int[] NumIterationsByModel => Array.ConvertAll(results["num_iterations"].Values, v => (int)v);

    /// <summary>The draws after the burn-in so far, of all chains; with several <see cref="Models"/>, those that all of them have, and for causal effects those of the outcome model.</summary>
    public int NumSamplesCompleted => (int)Number("num_samples_completed");

    /// <summary>The draws that were asked for.</summary>
    public int NumSamples => (int)Number("num_samples");

    /// <summary>The share of the iterations that is done; with several <see cref="Models"/> or a cross-validation, about the share of all the work.</summary>
    public double Progress => Number("progress");

    /// <summary>Whether nothing runs any more.</summary>
    public bool Done => Number("done") != 0;

    /// <summary>Whether <see cref="BartMachineBuild{TModel}.BartMachineStop"/> ended the build.</summary>
    public bool Stopped => Number("stopped") != 0;

    /// <summary>Whether it ended by an error, which <see cref="BartMachineBuild{TModel}.BartMachineWait"/> throws.</summary>
    public bool Failed => Number("failed") != 0;

    /// <summary>The minutes since the build began, or that it took.</summary>
    public double TimeElapsedInMin => Number("time_elapsed_in_min");

    /// <summary>In minutes; null before the first iteration, after a stop and when done.</summary>
    public double? TimeRemainingEstimate => Known("time_remaining_estimate");

    /// <summary>About the share of the cross-validation that is done; null if the build has none. <see cref="Iterations"/> and <see cref="NumSamplesCompleted"/> are those of the
    /// model after it.</summary>
    public double? CrossValidated => Known("cross_validated");

    /// <summary>The convergence of the draws after the burn-in so far, if it was asked for, also when its numbers are not known yet; null for the kinds of model that do not show
    /// their draws.</summary>
    public BuildConvergence? Convergence { get; }

    /// <summary>The sampling error of the mean prediction so far, as a share of the variance of y, if the convergence was asked for. It falls as chains or draws are added and is no
    /// sign of convergence. Null if it is not known, and for the kinds of model that do not show their draws or are ordinal.</summary>
    public double? SamplingError => Known("sampling_error");
}

/// <summary>The convergence of the draws after the burn-in that a <see cref="BartMachineBuild{TModel}"/> has so far, the same number from every chain: the list
/// <c>convergence</c> of R's <c>bart_machine_progress()</c>.</summary>
/// <param name="Diagnostics">Of "f(x)", the largest R-hat and the smallest effective sizes of <c>NumRows</c> training rows, and, if the model has a single one, of "sigma^2".</param>
/// <param name="NumRows">The training rows at which f(x) was looked at.</param>
/// <param name="NumChains">The chains that were compared.</param>
/// <param name="NumDrawsPerChain">The draws of each.</param>
/// <param name="Every">If more than 1, only 1 of every so many of these draws was used.</param>
/// <param name="Reason">Why the numbers are not known (they are NaN then); null if they are.</param>
public sealed record BuildConvergence(IReadOnlyList<QuantityConvergence> Diagnostics, int NumRows, int NumChains, int NumDrawsPerChain, int Every, string? Reason)
{
    internal static BuildConvergence Of(NamedArrays now, string[] quantities, string reason)
    {
        double[] rhat = now["convergence_rhat"].Values, bulk = now["convergence_ess_bulk"].Values, tail = now["convergence_ess_tail"].Values;
        int Number(string name) => (int)now["convergence_" + name].ToScalar();
        return new BuildConvergence(quantities.Select((q, i) => new QuantityConvergence(q, rhat[i], bulk[i], tail[i])).ToArray(), Number("num_rows"), Number("num_chains"),
            Number("num_draws_per_chain"), Number("every"), reason.Length == 0 ? null : reason);
    }
}

/// <summary>The convergence of one quantity.</summary>
/// <param name="Quantity">"f(x)" or "sigma^2".</param>
/// <param name="Rhat">Split R-hat: near 1 if the chains agree.</param>
/// <param name="EssBulk">The effective sample size for the middle of the distribution.</param>
/// <param name="EssTail">The effective sample size for its tails.</param>
public sealed record QuantityConvergence(string Quantity, double Rhat, double EssBulk, double EssTail);

/// <summary>A model that the engine is building in the background, on threads of its own, made by <see cref="Bart.BartMachineNoWait"/> and the other
/// methods of <see cref="Bart"/> whose names end in NoWait (R's <c>wait = FALSE</c>). It is no model yet: <see cref="BartMachineWait"/> returns that.
/// <see cref="ToString"/> is what R prints of it. The engine has a copy of the data and the settings. Several threads can use the build at once. <see cref="Dispose"/>, or the garbage
/// collector some time after the last use, gives it up; a model that it returned stays. While a thread is in <see cref="BartMachineWait"/>, the build is in use: it is given up when that
/// call is done.</summary>
/// <typeparam name="TModel">What <see cref="BartMachineWait"/> returns: a model or, of a cross-validation, a <see cref="CvFit{TModel}"/>.</typeparam>
public sealed unsafe class BartMachineBuild<TModel> : IDisposable where TModel : class, IDisposable
{
    private readonly Native.BuildHandle build;
    private readonly bool verbose;
    private readonly Func<Native.BuildHandle, TModel> complete;
    private readonly object first = new();
    private TModel? model;

    internal BartMachineBuild(nint build, bool verbose, Func<Native.BuildHandle, TModel> complete)
    {
        this.build = new Native.BuildHandle(build);
        this.verbose = verbose;
        this.complete = complete;
    }

    private BuildProgress Now(bool convergence, bool whole, bool withText, out string text)
    {
        ObjectDisposedException.ThrowIf(build.IsClosed, this);
        nint results = 0;
        Native.Check(convergence ? Native.bart_build_progress_convergence(build, &results) : Native.bart_build_progress(build, &results));
        nint taken = results; // as an address is taken of the other
        string printed = "";
        string[]? models = null, quantities = null, reason = null;
        NamedArrays now = NamedArrays.After(taken, () =>
        {
            printed = withText ? Native.TextOf((buffer, size) => Native.bart_build_text(taken, whole ? 1 : 0, buffer, size)) : "";
            (models, quantities, reason) = (NamedArrays.Texts(taken, "models"), NamedArrays.Texts(taken, "convergence_quantity"), NamedArrays.Texts(taken, "convergence_reason"));
        });
        text = printed;
        return new BuildProgress(now, models, quantities == null ? null : BuildConvergence.Of(now, quantities, reason![0]));
    }

    /// <summary>How far the model is, and how well its chains agree so far (R's <c>bart_machine_progress()</c>). If the build was started with verbose, it is also printed, as R
    /// does.</summary>
    /// <param name="convergence">Whether to calculate <see cref="BuildProgress.Convergence"/> and <see cref="BuildProgress.SamplingError"/>, which can take a second or two when there are
    /// many draws: not for a loop that only looks whether the build is done. Only the builds of <see cref="Bart.BartMachineNoWait"/>, <see cref="Bart.BartMachineExtendedNoWait"/> and
    /// <see cref="Bart.BartMachineOrdinalNoWait"/> have them. They only inform: a small R-hat does not prove convergence, and stopping when it looks good makes it too optimistic.</param>
    /// <returns>The progress.</returns>
    public BuildProgress BartMachineProgress(bool convergence = true)
    {
        BuildProgress now = Now(convergence, false, verbose, out string text);
        Console.Out.Write(text);
        return now;
    }

    /// <summary>Ends the build early, and returns at once (R's <c>bart_machine_stop()</c>). <see cref="BartMachineWait"/> then gives the model with the draws that were made after the
    /// burn-in, the same number from every chain: the chains behind the furthest one first catch up with it, and the last ones that are less than half as far are left out. It is the model
    /// that a run with its seed, chains and samples gives. A build that has ended stays as it is.</summary>
    /// <remarks>The forests of all classes, of all types of event and of both parts of a hurdle model have the same draws after a stop. Causal effects need the propensity scores, and
    /// the model of a cross-validation the best setting: a stop before these are complete leaves no model, and one after them only shortens the outcome model, or the last
    /// model.</remarks>
    /// <returns>This build.</returns>
    public BartMachineBuild<TModel> BartMachineStop()
    {
        ObjectDisposedException.ThrowIf(build.IsClosed, this);
        int wasRunning = 0;
        Native.Check(Native.bart_build_stop(build, &wasRunning));
        if (verbose)
        {
            Console.Out.Write(Native.Text(Native.bart_build_stop_text(wasRunning)));
        }
        return this;
    }

    /// <summary>Waits until the model is built and returns it (R's <c>bart_machine_wait()</c>), the same object every time. With a seed it is the model of the method without
    /// NoWait, and of a cross-validation the <see cref="CvFit{TModel}"/> of that method.</summary>
    /// <param name="cancellationToken">Ends the waiting, not the build.</param>
    /// <returns>The model, to be disposed of.</returns>
    /// <exception cref="BartException">The build failed, or was stopped before there was a model: before the burn-in was over, while propensity scores were estimated or
    /// during a cross-validation.</exception>
    public TModel BartMachineWait(CancellationToken cancellationToken = default)
    {
        ObjectDisposedException.ThrowIf(build.IsClosed, this);
        new Native.Run(null, cancellationToken).Make(_ => Native.bart_build_wait(build, -1, null));
        lock (first)
        {
            return model ??= complete(build);
        }
    }

    /// <summary>Gives the build up, if it still runs, and frees it, without waiting for that. A model that it returned stays.</summary>
    public void Dispose() => build.Dispose();

    /// <summary>What R prints of the build: how far it is.</summary>
    /// <returns>Two or three lines.</returns>
    public override string ToString()
    {
        if (build.IsClosed)
        {
            return "BartMachineBuild (disposed of)";
        }
        Now(true, true, true, out string text);
        return text.TrimEnd();
    }
}

/// <summary>What the methods that start a build share.</summary>
internal static unsafe class Builds
{
    internal delegate int Call(nint* result);

    /// <summary>Runs a function of the engine that gives a build, or one that takes something from a build that is done.</summary>
    internal static nint Take(Call call)
    {
        nint result = 0;
        Native.Check(call(&result));
        return result;
    }

    /// <summary>The statistics of the cross-validation of a build that is done. They come before its model, as an error is then known before there is a model to free.</summary>
    internal static NamedArrays Stats(Native.BuildHandle done) => new(Take(result => Native.bart_build_stats(done, result)));

    /// <summary>The handle of a cross-validation. R prints only this when it starts, not the settings that it tries.</summary>
    internal static BartMachineBuild<TModel> CrossValidating<TModel>(nint build, bool verbose, Func<Native.BuildHandle, TModel> complete) where TModel : class, IDisposable
    {
        if (verbose)
        {
            Console.Out.Write("bartMachine cross-validates in the background...\n");
        }
        return new BartMachineBuild<TModel>(build, verbose, complete);
    }
}
