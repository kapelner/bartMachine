namespace BartMachine;

/// <summary>How far a <see cref="BartMachineBuild{TModel}"/> is: what R's <c>bart_machine_progress()</c> returns.</summary>
public sealed class BuildProgress
{
    private readonly NamedArrays results;

    internal BuildProgress(NamedArrays results) => this.results = results;

    private double Number(string name) => results[name].ToScalar();

    /// <summary>How many iterations each chain has done, burn-in included.</summary>
    public int[] Iterations => Array.ConvertAll(results["iterations"].Values, v => (int)v);

    /// <summary>How many each will do.</summary>
    public int NumIterations => (int)Number("num_iterations");

    /// <summary>The draws after the burn-in so far, of all chains.</summary>
    public int NumSamplesCompleted => (int)Number("num_samples_completed");

    /// <summary>The draws that were asked for.</summary>
    public int NumSamples => (int)Number("num_samples");

    /// <summary>The share of the iterations that is done.</summary>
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
    public double? TimeRemainingEstimate => Number("time_remaining_estimate") is var t && double.IsNaN(t) ? null : t;
}

/// <summary>A model that the engine is building in the background, on threads of its own, made by <see cref="Bart.BartMachineNoWait"/>, <see cref="Bart.BartMachineExtendedNoWait"/>
/// or <see cref="Bart.BartMachineOrdinalNoWait"/> (R's <c>bartMachine(wait = FALSE)</c>). It is no model yet: <see cref="BartMachineWait"/> returns that.
/// <see cref="ToString"/> is what R prints of it. Several threads can use it at once. <see cref="Dispose"/>, or the garbage collector some time after the last use, gives
/// the build up; a model that it returned stays.</summary>
/// <typeparam name="TModel"><see cref="BartModel"/> or <see cref="ExtendedModel"/>.</typeparam>
public sealed unsafe class BartMachineBuild<TModel> : IDisposable where TModel : class, ISavedModel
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

    private NamedArrays Now(bool whole, bool withText, out string text)
    {
        ObjectDisposedException.ThrowIf(build.IsClosed, this);
        nint results = 0;
        Native.Check(Native.bart_build_progress(build, &results));
        nint taken = results; // as an address is taken of the other
        string printed = "";
        NamedArrays now = NamedArrays.After(taken, () =>
            printed = withText ? Native.TextOf((buffer, size) => Native.bart_build_text(taken, whole ? 1 : 0, buffer, size)) : "");
        text = printed;
        return now;
    }

    /// <summary>How far the model is (R's <c>bart_machine_progress()</c>). If the build was started with verbose, it is also printed, as R does.</summary>
    /// <returns>The progress.</returns>
    public BuildProgress BartMachineProgress()
    {
        NamedArrays now = Now(false, verbose, out string text);
        Console.Out.Write(text);
        return new BuildProgress(now);
    }

    /// <summary>Ends the build early, and returns at once (R's <c>bart_machine_stop()</c>). <see cref="BartMachineWait"/> then gives the model with the draws that were made after the
    /// burn-in, the same number from every chain: the chains behind the furthest one first catch up with it, and the last ones that are less than half as far are left out. It is the model
    /// that a run with its seed, chains and samples gives. A build that has ended stays as it is.</summary>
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
    /// NoWait.</summary>
    /// <param name="cancellationToken">Ends the waiting, not the build.</param>
    /// <returns>The model, to be disposed of.</returns>
    /// <exception cref="BartException">The build failed, or was stopped before the burn-in was over, as there are no draws then.</exception>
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
        Now(true, true, out string text);
        return text.TrimEnd();
    }
}
