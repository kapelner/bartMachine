namespace BartMachine;

/// <summary>What builds models, each function by R's name: the fits of every kind, reading a model file, cross-validation, the choice of the settings by it, the
/// covariate importance test and variable selection.</summary>
public static unsafe partial class Bart
{
    /// <summary>The version of the engine, which is not that of this package.</summary>
    public static string EngineVersion => Native.Text(Native.bart_version())!;

    /// <summary>How the engine's library was built (what R's bart_machine_build_info() gives of it): "version", "compiler", "openmp" (true or false), "kernels"
    /// (the vectorized version of the inner loops in use on this processor) and "fast_math" (always false).</summary>
    /// <returns>The values by name.</returns>
    public static IReadOnlyDictionary<string, string> BartMachineBuildInfo() => Native.TextOf((buffer, size) => Native.bart_build_info(buffer, size))
        .Split('\n', StringSplitOptions.RemoveEmptyEntries).Select(line => line.Split('=', 2)).ToDictionary(pair => pair[0], pair => pair[1]);

    /// <summary>Chooses whether predictions, posterior draws and credible intervals are computed on a GPU, for all models of the process (R's set_bart_machine_gpu()).
    /// It needs the GPU library, whose path is the environment variable BARTMACHINE_GPU_LIBRARY that the process was started with. The CPU does the work whenever a
    /// GPU cannot: <see cref="BartMachineGpuStatus"/> says why.</summary>
    /// <param name="gpu">"auto" for the best one there is, "nvidia", "amd", "intel", "apple", or "off", with which a process starts.</param>
    public static void SetBartMachineGpu(string gpu = "auto")
    {
        ArgumentNullException.ThrowIfNull(gpu);
        Native.Check(Native.bart_set_gpu(gpu));
    }

    /// <summary>The GPU that predictions use (R's bart_machine_gpu_status()).</summary>
    /// <returns>The GPU that predicted last, or CPU and why; before the first prediction, what would be used.</returns>
    public static string BartMachineGpuStatus() => Native.TextOf((buffer, size) => Native.bart_gpu_status(buffer, size));

    /// <summary>The GPUs of this computer (R's bart_machine_gpu_devices()).</summary>
    /// <returns>The best first; none without the GPU library.</returns>
    public static IReadOnlyList<GpuDevice> BartMachineGpuDevices() => Native.TextOf((buffer, size) => Native.bart_gpu_devices(buffer, size))
        .Split('\n', StringSplitOptions.RemoveEmptyEntries).Select(line => line.Split('\t'))
        .Select(v => new GpuDevice(v[0], v[1], v[2], v[3], v[4] == "true", long.Parse(v[5], System.Globalization.CultureInfo.InvariantCulture))).ToList();

    /// <summary>The mean of numbers as R's summaries compute it, such as the average of the draws of sigma^2: a plain sum in order, divided once by the
    /// count (the engine's reduction, the same bits as R on every platform).</summary>
    /// <param name="values">The numbers.</param>
    /// <returns>Their mean.</returns>
    public static double Mean(IReadOnlyList<double> values)
    {
        ArgumentNullException.ThrowIfNull(values);
        return Native.Reduce(values.ToArray(), values.Count, 1, false, true, false)[0];
    }

    /// <summary>The average of every row of a matrix, as R's summaries compute it, such as the curve of partial dependence over its draws.</summary>
    /// <param name="matrix">The matrix.</param>
    /// <returns>An average per row.</returns>
    public static double[] RowMeans(double[,] matrix)
    {
        ArgumentNullException.ThrowIfNull(matrix);
        return Native.Reduce(ColumnMajor(matrix), matrix.GetLength(0), matrix.GetLength(1), true, true, false);
    }

    /// <summary>The average of every column of a matrix, as R's summaries compute it; with <paramref name="skipNaN"/>, as R's
    /// <c>colMeans(x, na.rm = TRUE)</c>, such as for the errors of <see cref="RmseByNumTrees"/>.</summary>
    /// <param name="matrix">The matrix.</param>
    /// <param name="skipNaN">Whether NaN is left out of the sum and the count; a column of NaN only then gives NaN.</param>
    /// <returns>An average per column.</returns>
    public static double[] ColumnMeans(double[,] matrix, bool skipNaN = false)
    {
        ArgumentNullException.ThrowIfNull(matrix);
        return Native.Reduce(ColumnMajor(matrix), matrix.GetLength(0), matrix.GetLength(1), false, true, skipNaN);
    }

    /// <summary>More models of the same data with the same settings, with other trees: with the model that <see cref="Bart.BartMachine"/> builds from these
    /// data and settings first, they are R's <c>bartMachineArr(model, R = numModels + 1)</c>, to the last bit (their seeds follow from the settings' seed).
    /// Average their predictions with <see cref="PredictBartMachineArr"/>.</summary>
    /// <param name="data">The predictors of the model.</param>
    /// <param name="response">Its response.</param>
    /// <param name="options">Its settings; null for the defaults.</param>
    /// <param name="numModels">How many more models: 9 by default, which with the model itself are R's default of 10.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <returns>The models, each to be disposed of.</returns>
    public static BartModel[] Replicates(BartData data, Response response, BartOptions? options = null, int numModels = 9, int numThreads = 0,
        IProgress<double>? progress = null, CancellationToken cancellationToken = default)
    {
        ArgumentNullException.ThrowIfNull(response);
        if (numModels < 1)
        {
            throw new ArgumentOutOfRangeException(nameof(numModels), "numModels must be at least 1");
        }
        if (response.ManyClasses != null)
        {
            throw new ArgumentException($"replicates are of regression and classification models, not of {response.ManyClasses.Length} classes");
        }
        nint[] handles = new nint[numModels];
        Call(data, response, options, progress, cancellationToken, (table, y, o, run) => run.Make(user =>
        {
            fixed (nint* to = handles)
            {
                return Native.bart_replicates(table, y, o, numModels, Threads(numThreads), run.Progress, user, to);
            }
        }));
        return Array.ConvertAll(handles, h => BartModel.Of(h, response.Labels));
    }

    /// <summary>R's bartMachineArr: the model of these data and settings and numModels - 1 more with other trees, to the last bit R's
    /// <c>bartMachineArr(bartMachine(...), R = numModels)</c>. Average their predictions with <see cref="PredictBartMachineArr"/>. With a model already built,
    /// <see cref="Replicates"/> gives the others.</summary>
    /// <param name="data">The predictors.</param>
    /// <param name="response">The response.</param>
    /// <param name="options">The settings.</param>
    /// <param name="numModels">The number of models, at least 2 (R's default is 10).</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <returns>The models, each to be disposed of.</returns>
    public static BartModel[] BartMachineArr(BartData data, Response response, BartOptions? options, int numModels = 10, int numThreads = 0) =>
        [BartMachine(data, response, options, numThreads), .. Replicates(data, response, options, numModels - 1, numThreads)];

    /// <summary>The average of the posterior means of several models at every row, as R's predict() of a bartMachineArr computes it (by the engine): for
    /// example of models of the same data built with different seeds, which average over the modes of the posterior that each sampler visits.</summary>
    /// <param name="models">Models with the same columns, all for regression or all for classification.</param>
    /// <param name="data">New data.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <returns>A value per row.</returns>
    public static double[] PredictBartMachineArr(IReadOnlyList<BartModel> models, BartData data, int numThreads = 0)
    {
        ArgumentNullException.ThrowIfNull(models);
        ArgumentNullException.ThrowIfNull(data);
        if (models.Count == 0)
        {
            throw new ArgumentException("there are no models to average");
        }
        int threads = Threads(numThreads);
        nint[] handles = new nint[models.Count];
        int added = 0;
        try
        {
            foreach (BartModel model in models)
            {
                bool success = false;
                model.Handle.DangerousAddRef(ref success);
                handles[added++] = model.Handle.DangerousGetHandle();
            }
            double[] result = new double[Math.Max(1, data.Rows)];
            data.Use(table =>
            {
                fixed (nint* h = handles)
                fixed (double* to = result)
                {
                    Native.Check(Native.bart_average_prediction(h, handles.Length, table, threads, to));
                }
            });
            return result[..data.Rows];
        }
        finally
        {
            for (int i = 0; i < added; i++)
            {
                models[i].Handle.DangerousRelease();
            }
        }
    }

    /// <summary>The errors of predictions of a numeric response, computed by the engine as R's summary() (in sample) and k_fold_cv() (out of fold) compute
    /// them.</summary>
    /// <param name="y">The response.</param>
    /// <param name="prediction">A prediction per value of the response.</param>
    /// <returns>L1, L2, RMSE and pseudo-R^2.</returns>
    public static global::BartMachine.RegressionErrors RegressionErrors(IReadOnlyList<double> y, IReadOnlyList<double> prediction)
    {
        double[] ys = Same(y, prediction), ps = [.. prediction, 0];
        double[] result = new double[4];
        fixed (double* a = ys, b = ps, to = result)
        {
            Native.Check(Native.bart_regression_errors(a, b, y.Count, to));
        }
        return new global::BartMachine.RegressionErrors(result[0], result[1], result[2], result[3]);
    }

    internal static global::BartMachine.QuantileErrors QuantileErrors(IReadOnlyList<double> y, IReadOnlyList<double> prediction, double quantile)
    {
        double[] ys = Same(y, prediction), ps = [.. prediction, 0];
        double[] result = new double[3];
        fixed (double* a = ys, b = ps, to = result)
        {
            Native.Check(Native.bart_quantile_errors(a, b, y.Count, quantile, to));
        }
        return new global::BartMachine.QuantileErrors(result[0], result[1], result[2]);
    }

    /// <summary>The errors of predicted probabilities of a binary response, computed by the engine as R's summary() (in sample) and k_fold_cv() (out of
    /// fold) compute them.</summary>
    /// <param name="y">1 for the class whose probability is given (R's first level, the target), 0 for the other.</param>
    /// <param name="probability">The probability of that class per row.</param>
    /// <param name="probRuleClass">The class is predicted where its probability is above this (R's prob_rule_class).</param>
    /// <returns>The counts of actual and predicted classes, the misclassified share, the Brier score and the log loss.</returns>
    public static global::BartMachine.ClassificationErrors ClassificationErrors(IReadOnlyList<double> y, IReadOnlyList<double> probability, double probRuleClass = 0.5)
    {
        double[] ys = Same(y, probability), ps = [.. probability, 0];
        int[] counts = new int[4];
        double[] result = new double[3];
        fixed (double* a = ys, b = ps, to = result)
        fixed (int* c = counts)
        {
            Native.Check(Native.bart_classification_errors(a, b, y.Count, probRuleClass, c, to));
        }
        return new global::BartMachine.ClassificationErrors(new int[,] { { counts[0], counts[1] }, { counts[2], counts[3] } }, result[0], result[1], result[2]);
    }

    private static double[] Same(IReadOnlyList<double> y, IReadOnlyList<double> prediction)
    {
        ArgumentNullException.ThrowIfNull(y);
        ArgumentNullException.ThrowIfNull(prediction);
        if (y.Count != prediction.Count)
        {
            throw new ArgumentException($"there are {y.Count} responses and {prediction.Count} predictions");
        }
        return [.. y, 0]; // never empty, so that there is an address
    }

    /// <summary>The engine's name of a kind of model, which is R's.</summary>
    /// <param name="kind">A kind.</param>
    /// <returns>Such as "competing_risks"; "unknown" for a code that the engine does not know.</returns>
    public static string KindName(ModelKind kind) => Native.Text(Native.bart_kind_name((int)kind))!;

    /// <summary>The kind of model that the content of a model file holds, without reading the model.</summary>
    /// <param name="bytes">The content of a model file.</param>
    /// <returns>The kind; a code that this package does not know as a number of <see cref="ModelKind"/>.</returns>
    public static ModelKind KindOf(ReadOnlySpan<byte> bytes)
    {
        int kind;
        byte none = 0;
        fixed (byte* buffer = bytes)
        {
            Native.Check(Native.bart_kind_of(buffer == null ? &none : buffer, (nuint)bytes.Length, &kind));
        }
        return (ModelKind)kind;
    }

    /// <summary>R's bartMachine() for numbers or two classes; <see cref="Bart.BartMachineClasses"/> also takes more.</summary>
    /// <param name="data">The predictors.</param>
    /// <param name="response">What to predict, one value per row: an array of numbers, or <see cref="Response.Classes(IEnumerable{string}, string?)"/>.</param>
    /// <param name="options">The settings; null for the defaults.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="verbose">Whether to print to the standard output what R prints with <c>verbose = TRUE</c>, line for line.</param>
    /// <param name="printTreeIllustrations">Whether to also draw the trees to PNG files in the working directory, a file per posterior sample with its trees
    /// side by side: BART_sample_00001.png, BART_sample_00002.png, ... At a split is its rule, which sends a row to the left, at a leaf its value. This is slow,
    /// and there are as many files as samples: use it with few trees and samples.</param>
    /// <returns>The model.</returns>
    public static BartModel BartMachine(BartData data, Response response, BartOptions? options = null, int numThreads = 0,
        IProgress<double>? progress = null, CancellationToken cancellationToken = default, bool verbose = false, bool printTreeIllustrations = false) =>
        BartModel.Fit(data, response, options, numThreads, progress, cancellationToken, verbose, printTreeIllustrations);

    /// <summary><see cref="BartMachine"/> in the background (R's <c>bartMachine(wait = FALSE)</c>): returns at once, while threads of the engine build the model. It has a name of
    /// its own as it returns another type. The other kinds of models and the cross-validations have theirs too; <see cref="BartMachineClasses"/> and
    /// <see cref="BartMachineClassesCV"/> have none: use that of the kind.</summary>
    /// <param name="data">The predictors, which the engine copies.</param>
    /// <param name="response">What to predict, one value per row.</param>
    /// <param name="options">The settings; null for the defaults.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="verbose">Whether to print what R prints with <c>verbose = TRUE</c>, now and when the build is asked or stopped.</param>
    /// <param name="printTreeIllustrations">As for <see cref="BartMachine"/>, when the model is there.</param>
    /// <returns>The build, whose <see cref="BartMachineBuild{TModel}.BartMachineWait"/> returns the model.</returns>
    public static BartMachineBuild<BartModel> BartMachineNoWait(BartData data, Response response, BartOptions? options = null, int numThreads = 0, bool verbose = false,
        bool printTreeIllustrations = false) => BartModel.Start(data, response, options, numThreads, verbose, printTreeIllustrations);

    /// <summary><see cref="BartMachineExtended"/> in the background, as <see cref="BartMachineNoWait"/>.</summary>
    /// <param name="data">The predictors, with the linear covariates and the groups among them.</param>
    /// <param name="response">Numbers or two classes, one value per row.</param>
    /// <param name="options">The settings of the trees and the sampler; null for the defaults.</param>
    /// <param name="extendedOptions">The parts.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="verbose">As for <see cref="BartMachineNoWait"/>.</param>
    /// <param name="printTreeIllustrations">As for <see cref="BartMachineNoWait"/>.</param>
    /// <returns>The build.</returns>
    public static BartMachineBuild<ExtendedModel> BartMachineExtendedNoWait(BartData data, Response response, BartOptions? options, ExtendedOptions extendedOptions,
        int numThreads = 0, bool verbose = false, bool printTreeIllustrations = false) =>
        ExtendedModel.Start(data, response, options, extendedOptions, numThreads, verbose, printTreeIllustrations);

    /// <summary><see cref="BartMachineOrdinal"/> in the background, as <see cref="BartMachineNoWait"/>.</summary>
    /// <param name="data">The predictors.</param>
    /// <param name="response">The label of every row.</param>
    /// <param name="labels">The labels from the lowest to the highest, at least three, each of which occurs.</param>
    /// <param name="options">The settings of the trees and the sampler; null for the defaults.</param>
    /// <param name="extendedOptions">The link, and a linear part or random intercepts, if any; null for the probit link and neither.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="verbose">As for <see cref="BartMachineNoWait"/>.</param>
    /// <param name="printTreeIllustrations">As for <see cref="BartMachineNoWait"/>.</param>
    /// <returns>The build.</returns>
    public static BartMachineBuild<ExtendedModel> BartMachineOrdinalNoWait(BartData data, IReadOnlyList<string> response, IReadOnlyList<string> labels,
        BartOptions? options = null, ExtendedOptions? extendedOptions = null, int numThreads = 0, bool verbose = false, bool printTreeIllustrations = false) =>
        ExtendedModel.StartOrdinal(data, response, labels, options, extendedOptions, numThreads, verbose, printTreeIllustrations);

    /// <summary>R's bartMachineCV(): tries settings by cross-validation and builds the model of all rows with the best one. Where the options have heteroskedastic
    /// models to try (<see cref="CvOptions.HeteroskedasticCvs"/> or <see cref="CvOptions.Heteroskedastic"/>) and one of them is chosen, the Model of the result is
    /// null and Extended has the model, as also with <see cref="ResponseTransform.Log"/>.</summary>
    /// <param name="data">The predictors.</param>
    /// <param name="response">Numbers or two classes, one value per row.</param>
    /// <param name="options">The settings that the cross-validation does not choose; null for the defaults.</param>
    /// <param name="cvOptions">The settings to try, the folds, the loss and the search; null for the defaults.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="verbose">Whether to print to the standard output what R prints with <c>verbose = TRUE</c>, line for line.</param>
    /// <param name="printTreeIllustrations">Whether to also draw the trees to PNG files in the working directory, a file per posterior sample with its trees
    /// side by side: BART_sample_00001.png, BART_sample_00002.png, ... At a split is its rule, which sends a row to the left, at a leaf its value. This is slow,
    /// and there are as many files as samples: use it with few trees and samples. Of the model that is built.</param>
    /// <returns>The model and what the cross-validation found; dispose of it, or of its model.</returns>
    public static CvFit<BartModel> BartMachineCV(BartData data, Response response, BartOptions? options = null, CvOptions? cvOptions = null,
        int numThreads = 0, IProgress<double>? progress = null, CancellationToken cancellationToken = default, bool verbose = false, bool printTreeIllustrations = false) =>
        BartModel.FitCv(data, response, options, cvOptions, numThreads, progress, cancellationToken, verbose, printTreeIllustrations);

    /// <summary><c>BartMachineCV</c> in the background, as <see cref="BartMachineNoWait"/>. A stop while it cross-validates leaves no
    /// model; one after that only shortens the last model.</summary>
    /// <param name="data">The predictors.</param>
    /// <param name="response">Numbers or two classes, one value per row.</param>
    /// <param name="options">The settings that the cross-validation does not choose; null for the defaults.</param>
    /// <param name="cvOptions">The settings to try, the folds, the loss and the search; null for the defaults.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="verbose">Whether to print what R prints with <c>verbose = TRUE</c>, now and when the build is asked or stopped.</param>
    /// <param name="printTreeIllustrations">Whether to also draw the trees to PNG files in the working directory, a file per posterior sample with its trees
    /// side by side: BART_sample_00001.png, BART_sample_00002.png, ... At a split is its rule, which sends a row to the left, at a leaf its value. This is slow,
    /// and there are as many files as samples: use it with few trees and samples. Of the model that is built.</param>
    /// <returns>The build, whose <see cref="BartMachineBuild{TModel}.BartMachineWait"/> returns the model and what the cross-validation found.</returns>
    public static BartMachineBuild<CvFit<BartModel>> BartMachineCVNoWait(BartData data, Response response, BartOptions? options = null, CvOptions? cvOptions = null,
        int numThreads = 0, bool verbose = false, bool printTreeIllustrations = false) =>
        BartModel.StartCv(data, response, options, cvOptions, numThreads, verbose, printTreeIllustrations, fit => fit);

    /// <summary><see cref="Bart.BartMachine"/> on a thread of its own.</summary>
    /// <param name="data">The predictors.</param>
    /// <param name="response">What to predict, one value per row.</param>
    /// <param name="options">The settings; null for the defaults.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="verbose">Whether to print to the standard output what R prints with <c>verbose = TRUE</c>, line for line.</param>
    /// <param name="printTreeIllustrations">Whether to also draw the trees to PNG files in the working directory, a file per posterior sample with its trees
    /// side by side: BART_sample_00001.png, BART_sample_00002.png, ... At a split is its rule, which sends a row to the left, at a leaf its value. This is slow,
    /// and there are as many files as samples: use it with few trees and samples.</param>
    /// <returns>The model.</returns>
    public static Task<BartModel> BartMachineAsync(BartData data, Response response, BartOptions? options = null, int numThreads = 0,
        IProgress<double>? progress = null, CancellationToken cancellationToken = default, bool verbose = false, bool printTreeIllustrations = false) =>
        BartModel.FitAsync(data, response, options, numThreads, progress, cancellationToken, verbose, printTreeIllustrations);

    /// <summary>Builds a model of three or more classes, as R's bartMachine() with a factor of more than two levels.</summary>
    /// <param name="data">The predictors.</param>
    /// <param name="response"><see cref="Response.Classes(IEnumerable{string}, string?)"/> of three or more classes.</param>
    /// <param name="options">The settings of the fits; null for the defaults.</param>
    /// <param name="multiclassOptions">The method and its settings; null for the defaults.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="verbose">Whether to print to the standard output what R prints with <c>verbose = TRUE</c>, line for line.</param>
    /// <returns>The model.</returns>
    public static MulticlassModel BartMachineMulticlass(BartData data, Response response, BartOptions? options = null,
        MulticlassOptions? multiclassOptions = null, int numThreads = 0, IProgress<double>? progress = null,
        CancellationToken cancellationToken = default, bool verbose = false) =>
        MulticlassModel.Fit(data, response, options, multiclassOptions, numThreads, progress, cancellationToken, verbose);

    /// <summary><see cref="BartMachineMulticlass"/> in the background, as <see cref="BartMachineNoWait"/>.</summary>
    /// <param name="data">The predictors.</param>
    /// <param name="response"><see cref="Response.Classes(IEnumerable{string}, string?)"/> of three or more classes.</param>
    /// <param name="options">The settings of the fits; null for the defaults.</param>
    /// <param name="multiclassOptions">The method and its settings; null for the defaults.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="verbose">Whether to print what R prints with <c>verbose = TRUE</c>, now and when the build is asked or stopped.</param>
    /// <returns>The build, whose <see cref="BartMachineBuild{TModel}.BartMachineWait"/> returns the model.</returns>
    public static BartMachineBuild<MulticlassModel> BartMachineMulticlassNoWait(BartData data, Response response, BartOptions? options = null,
        MulticlassOptions? multiclassOptions = null, int numThreads = 0, bool verbose = false) =>
        MulticlassModel.Start(data, response, options, multiclassOptions, numThreads, verbose);

    /// <summary>R's bartMachineCV() for three or more classes: tries every combination of numbers of trees, k and alpha by cross-validation and builds the model of
    /// all rows with the best one. The other values of <see cref="CvOptions"/> and the searches are for regression and two classes. The models of the folds have
    /// the settings of the model that is then built, so k is fixed unless <see cref="BartOptions.SampleK"/> is true.</summary>
    /// <param name="data">The predictors.</param>
    /// <param name="response"><see cref="Response.Classes(IEnumerable{string}, string?)"/> of three or more classes.</param>
    /// <param name="options">The settings that the cross-validation does not choose; null for the defaults.</param>
    /// <param name="multiclassOptions">The method and its settings; null for the defaults.</param>
    /// <param name="cvOptions">The settings to try, the folds and the loss; null for the defaults.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="verbose">Whether to print to the standard output what R prints with <c>verbose = TRUE</c>, line for line.</param>
    /// <returns>The model and what the cross-validation found; dispose of it, or of its model.</returns>
    public static CvFit<MulticlassModel> BartMachineMulticlassCV(BartData data, Response response, BartOptions? options = null,
        MulticlassOptions? multiclassOptions = null, CvOptions? cvOptions = null, int numThreads = 0, IProgress<double>? progress = null,
        CancellationToken cancellationToken = default, bool verbose = false) =>
        MulticlassModel.FitCv(data, response, options, multiclassOptions, cvOptions, numThreads, progress, cancellationToken, verbose);

    /// <summary><see cref="BartMachineMulticlassCV"/> in the background, as <see cref="BartMachineNoWait"/>. A stop while it cross-validates leaves no
    /// model; one after that only shortens the last model.</summary>
    /// <param name="data">The predictors.</param>
    /// <param name="response"><see cref="Response.Classes(IEnumerable{string}, string?)"/> of three or more classes.</param>
    /// <param name="options">The settings that the cross-validation does not choose; null for the defaults.</param>
    /// <param name="multiclassOptions">The method and its settings; null for the defaults.</param>
    /// <param name="cvOptions">The settings to try, the folds and the loss; null for the defaults.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="verbose">Whether to print what R prints with <c>verbose = TRUE</c>, now and when the build is asked or stopped.</param>
    /// <returns>The build, whose <see cref="BartMachineBuild{TModel}.BartMachineWait"/> returns the model and what the cross-validation found.</returns>
    public static BartMachineBuild<CvFit<MulticlassModel>> BartMachineMulticlassCVNoWait(BartData data, Response response, BartOptions? options = null,
        MulticlassOptions? multiclassOptions = null, CvOptions? cvOptions = null, int numThreads = 0, bool verbose = false) =>
        MulticlassModel.StartCv(data, response, options, multiclassOptions, cvOptions, numThreads, verbose);

    /// <summary><c>BartMachineCV</c> of a model of log(y): the options must have <see cref="ResponseTransform.Log"/>, unless all models to try are heteroskedastic
    /// (<see cref="CvOptions.Heteroskedastic"/>). The errors of the settings are those of log(y), as in R, but <see cref="CvLoss.LogDensity"/> is of the density
    /// of y; the predictions of the model are on the scale of y. The other parts of <see cref="ExtendedOptions"/> are not cross-validated.</summary>
    /// <param name="data">The predictors.</param>
    /// <param name="response">Numbers above 0, one per row.</param>
    /// <param name="options">The settings that the cross-validation does not choose, with <see cref="ResponseTransform.Log"/>.</param>
    /// <param name="cvOptions">The settings to try, the folds and the search; null for the defaults.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="verbose">Whether to print to the standard output what R prints with <c>verbose = TRUE</c>, line for line.</param>
    /// <param name="printTreeIllustrations">Whether to also draw the trees to PNG files in the working directory, a file per posterior sample with its trees
    /// side by side, as <see cref="BartMachineExtended"/> does.</param>
    /// <returns>The model and what the cross-validation found; dispose of it, or of its model.</returns>
    public static CvFit<ExtendedModel> BartMachineExtendedCV(BartData data, Response response, BartOptions options, CvOptions? cvOptions = null,
        int numThreads = 0, IProgress<double>? progress = null, CancellationToken cancellationToken = default, bool verbose = false, bool printTreeIllustrations = false) =>
        ExtendedModel.FitCv(data, response, options, cvOptions, numThreads, progress, cancellationToken, verbose, printTreeIllustrations);

    /// <summary><see cref="BartMachineExtendedCV"/> in the background, as <see cref="BartMachineNoWait"/>. A stop while it cross-validates leaves no
    /// model; one after that only shortens the last model.</summary>
    /// <param name="data">The predictors.</param>
    /// <param name="response">Numbers above 0, one per row.</param>
    /// <param name="options">The settings that the cross-validation does not choose, with <see cref="ResponseTransform.Log"/>.</param>
    /// <param name="cvOptions">The settings to try, the folds and the search; null for the defaults.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="verbose">Whether to print what R prints with <c>verbose = TRUE</c>, now and when the build is asked or stopped.</param>
    /// <param name="printTreeIllustrations">Whether to also draw the trees to PNG files in the working directory, a file per posterior sample with its trees
    /// side by side, as <see cref="BartMachineExtended"/> does.</param>
    /// <returns>The build, whose <see cref="BartMachineBuild{TModel}.BartMachineWait"/> returns the model and what the cross-validation found.</returns>
    public static BartMachineBuild<CvFit<ExtendedModel>> BartMachineExtendedCVNoWait(BartData data, Response response, BartOptions options, CvOptions? cvOptions = null,
        int numThreads = 0, bool verbose = false, bool printTreeIllustrations = false) =>
        ExtendedModel.StartCv(data, response, options, cvOptions, numThreads, verbose, printTreeIllustrations);

    /// <summary>Builds a model of numbers or two classes with at least one of the parts of <see cref="ExtendedOptions"/>, or with <see cref="ResponseTransform.Log"/> in the
    /// options, which combines with all of them but censoring, or with <see cref="BartOptions.Quantile"/>, which combines with linear covariates and random intercepts,
    /// or with <see cref="BartOptions.NonparametricErrors"/>, which combines with linear covariates only.</summary>
    /// <param name="data">The predictors, with the linear covariates and the groups among them.</param>
    /// <param name="response">Numbers or two classes, one value per row.</param>
    /// <param name="options">The settings of the trees and the sampler, whose weights and interaction constraints are by the columns of the data; null for the
    /// defaults.</param>
    /// <param name="extendedOptions">The parts.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="verbose">Whether to print to the standard output what R prints with <c>verbose = TRUE</c>, line for line.</param>
    /// <param name="printTreeIllustrations">Whether to also draw the trees to PNG files in the working directory, a file per posterior sample with its trees
    /// side by side: BART_sample_00001.png, BART_sample_00002.png, ... At a split is its rule, which sends a row to the left, at a leaf its value. This is slow,
    /// and there are as many files as samples: use it with few trees and samples. The trees of f(x), without the other parts of the model.</param>
    /// <returns>The model.</returns>
    public static ExtendedModel BartMachineExtended(BartData data, Response response, BartOptions? options, ExtendedOptions extendedOptions,
        int numThreads = 0, IProgress<double>? progress = null, CancellationToken cancellationToken = default, bool verbose = false, bool printTreeIllustrations = false) =>
        ExtendedModel.Fit(data, response, options, extendedOptions, numThreads, progress, cancellationToken, verbose, printTreeIllustrations);

    /// <summary>Builds a model of an ordinal response, as R's bartMachine() with an ordered factor: a cumulative probit or cloglog model of the level.</summary>
    /// <param name="data">The predictors.</param>
    /// <param name="response">The label of every row.</param>
    /// <param name="labels">The labels from the lowest to the highest, at least three, each of which occurs.</param>
    /// <param name="options">The settings of the trees and the sampler; null for the defaults.</param>
    /// <param name="extendedOptions">The link, and a linear part or random intercepts, if any; null for the probit link and neither.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="verbose">Whether to print to the standard output what R prints with <c>verbose = TRUE</c>, line for line.</param>
    /// <param name="printTreeIllustrations">Whether to also draw the trees to PNG files in the working directory, a file per posterior sample with its trees
    /// side by side: BART_sample_00001.png, BART_sample_00002.png, ... At a split is its rule, which sends a row to the left, at a leaf its value. This is slow,
    /// and there are as many files as samples: use it with few trees and samples. The trees of f(x), without the other parts of the model.</param>
    /// <returns>The model.</returns>
    public static ExtendedModel BartMachineOrdinal(BartData data, IReadOnlyList<string> response, IReadOnlyList<string> labels,
        BartOptions? options = null, ExtendedOptions? extendedOptions = null, int numThreads = 0, IProgress<double>? progress = null,
        CancellationToken cancellationToken = default, bool verbose = false, bool printTreeIllustrations = false) =>
        ExtendedModel.FitOrdinal(data, response, labels, options, extendedOptions, numThreads, progress, cancellationToken, verbose, printTreeIllustrations);

    /// <summary>
    /// Causal effects of a binary treatment on a response (R's bart_machine_causal()): BART models of the outcome and, by default, of the propensity score; the
    /// conditional effect of every row (CATE) and the average effects ATE, ATT and ATC.
    /// </summary>
    /// <param name="covariates">The covariates.</param>
    /// <param name="treatment">0 or 1 per row.</param>
    /// <param name="y">The response.</param>
    /// <param name="options">The settings of the fits (classification is not one of them; Sparse is false here unless it is given); null for the defaults.</param>
    /// <param name="wrapperOptions">The settings of the model; null for the defaults.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="verbose">Has no effect: as in R, these models print nothing when they are built.</param>
    /// <returns>The model.</returns>
    public static WrapperModel BartMachineCausal(BartData covariates, IReadOnlyList<double> treatment, IReadOnlyList<double> y,
        BartOptions? options = null, WrapperOptions? wrapperOptions = null, int numThreads = 0, IProgress<double>? progress = null,
        CancellationToken cancellationToken = default, bool verbose = false) =>
        WrapperModel.FitCausal(covariates, treatment, y, options, wrapperOptions, numThreads, progress, cancellationToken, verbose);

    /// <summary><see cref="BartMachineCausal"/> in the background, as <see cref="BartMachineNoWait"/>. A stop while the propensity scores are estimated leaves
    /// no model; one after that only shortens the outcome model.</summary>
    /// <param name="covariates">The covariates.</param>
    /// <param name="treatment">0 or 1 per row.</param>
    /// <param name="y">The response.</param>
    /// <param name="options">The settings of the fits (classification is not one of them; Sparse is false here unless it is given); null for the defaults.</param>
    /// <param name="wrapperOptions">The settings of the model; null for the defaults.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="verbose">Whether to print what R prints with <c>verbose = TRUE</c>, now and when the build is asked or stopped.</param>
    /// <returns>The build, whose <see cref="BartMachineBuild{TModel}.BartMachineWait"/> returns the model.</returns>
    public static BartMachineBuild<WrapperModel> BartMachineCausalNoWait(BartData covariates, IReadOnlyList<double> treatment, IReadOnlyList<double> y,
        BartOptions? options = null, WrapperOptions? wrapperOptions = null, int numThreads = 0, bool verbose = false) =>
        WrapperModel.StartCausal(covariates, treatment, y, options, wrapperOptions, numThreads, verbose);

    /// <summary>Survival (R's bart_machine_survival()): a discrete-time BART model of the hazard on a grid of times.</summary>
    /// <param name="covariates">The covariates.</param>
    /// <param name="time">The positive time of every row.</param>
    /// <param name="events">1 for an event, 0 for censoring, per row.</param>
    /// <param name="options">The settings of the fit; null for the defaults.</param>
    /// <param name="wrapperOptions">The settings of the model, such as <see cref="WrapperOptions.NumTimePoints"/>; null for the defaults.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="verbose">Has no effect: as in R, these models print nothing when they are built.</param>
    /// <returns>The model.</returns>
    public static WrapperModel BartMachineSurvival(BartData covariates, IReadOnlyList<double> time, IReadOnlyList<int> events,
        BartOptions? options = null, WrapperOptions? wrapperOptions = null, int numThreads = 0, IProgress<double>? progress = null,
        CancellationToken cancellationToken = default, bool verbose = false) =>
        WrapperModel.FitSurvival(covariates, time, events, options, wrapperOptions, numThreads, progress, cancellationToken, verbose);

    /// <summary><see cref="BartMachineSurvival"/> in the background, as <see cref="BartMachineNoWait"/>.</summary>
    /// <param name="covariates">The covariates.</param>
    /// <param name="time">The positive time of every row.</param>
    /// <param name="events">1 for an event, 0 for censoring, per row.</param>
    /// <param name="options">The settings of the fit; null for the defaults.</param>
    /// <param name="wrapperOptions">The settings of the model, such as <see cref="WrapperOptions.NumTimePoints"/>; null for the defaults.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="verbose">Whether to print what R prints with <c>verbose = TRUE</c>, now and when the build is asked or stopped.</param>
    /// <returns>The build, whose <see cref="BartMachineBuild{TModel}.BartMachineWait"/> returns the model.</returns>
    public static BartMachineBuild<WrapperModel> BartMachineSurvivalNoWait(BartData covariates, IReadOnlyList<double> time, IReadOnlyList<int> events,
        BartOptions? options = null, WrapperOptions? wrapperOptions = null, int numThreads = 0, bool verbose = false) =>
        WrapperModel.StartSurvival(covariates, time, events, options, wrapperOptions, numThreads, verbose);

    /// <summary>Competing risks (R's bart_machine_competing_risks()): a discrete-time BART model of the cause-specific hazards on a grid of times.</summary>
    /// <param name="covariates">The covariates.</param>
    /// <param name="time">The positive time of every row.</param>
    /// <param name="events">The type of event, 1, 2, ..., or 0 for censoring, per row; at least two types.</param>
    /// <param name="options">The settings of the fits; null for the defaults.</param>
    /// <param name="wrapperOptions">The settings of the model, such as <see cref="WrapperOptions.NumTimePoints"/>; null for the defaults.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="verbose">Has no effect: as in R, these models print nothing when they are built.</param>
    /// <returns>The model.</returns>
    public static WrapperModel BartMachineCompetingRisks(BartData covariates, IReadOnlyList<double> time, IReadOnlyList<int> events,
        BartOptions? options = null, WrapperOptions? wrapperOptions = null, int numThreads = 0, IProgress<double>? progress = null,
        CancellationToken cancellationToken = default, bool verbose = false) =>
        WrapperModel.FitCompetingRisks(covariates, time, events, options, wrapperOptions, numThreads, progress, cancellationToken, verbose);

    /// <summary><see cref="BartMachineCompetingRisks"/> in the background, as <see cref="BartMachineNoWait"/>.</summary>
    /// <param name="covariates">The covariates.</param>
    /// <param name="time">The positive time of every row.</param>
    /// <param name="events">The type of event, 1, 2, ..., or 0 for censoring, per row; at least two types.</param>
    /// <param name="options">The settings of the fits; null for the defaults.</param>
    /// <param name="wrapperOptions">The settings of the model, such as <see cref="WrapperOptions.NumTimePoints"/>; null for the defaults.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="verbose">Whether to print what R prints with <c>verbose = TRUE</c>, now and when the build is asked or stopped.</param>
    /// <returns>The build, whose <see cref="BartMachineBuild{TModel}.BartMachineWait"/> returns the model.</returns>
    public static BartMachineBuild<WrapperModel> BartMachineCompetingRisksNoWait(BartData covariates, IReadOnlyList<double> time, IReadOnlyList<int> events,
        BartOptions? options = null, WrapperOptions? wrapperOptions = null, int numThreads = 0, bool verbose = false) =>
        WrapperModel.StartCompetingRisks(covariates, time, events, options, wrapperOptions, numThreads, verbose);

    /// <summary>Recurrent events (R's bart_machine_recurrent()): a BART model of the intensity of events given the history of each subject.</summary>
    /// <param name="covariates">The covariates, a row per subject.</param>
    /// <param name="eventTimes">The times of the events of every subject, increasing and not after its end time; empty for none.</param>
    /// <param name="endTime">The end of the observation of every subject.</param>
    /// <param name="options">The settings of the fit; null for the defaults.</param>
    /// <param name="wrapperOptions">The settings of the model, such as <see cref="WrapperOptions.NumTimePoints"/>; null for the defaults.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="verbose">Has no effect: as in R, these models print nothing when they are built.</param>
    /// <returns>The model.</returns>
    public static WrapperModel BartMachineRecurrent(BartData covariates, IReadOnlyList<IReadOnlyList<double>> eventTimes,
        IReadOnlyList<double> endTime, BartOptions? options = null, WrapperOptions? wrapperOptions = null, int numThreads = 0,
        IProgress<double>? progress = null, CancellationToken cancellationToken = default, bool verbose = false) =>
        WrapperModel.FitRecurrent(covariates, eventTimes, endTime, options, wrapperOptions, numThreads, progress, cancellationToken, verbose);

    /// <summary><see cref="BartMachineRecurrent"/> in the background, as <see cref="BartMachineNoWait"/>.</summary>
    /// <param name="covariates">The covariates, a row per subject.</param>
    /// <param name="eventTimes">The times of the events of every subject, increasing and not after its end time; empty for none.</param>
    /// <param name="endTime">The end of the observation of every subject.</param>
    /// <param name="options">The settings of the fit; null for the defaults.</param>
    /// <param name="wrapperOptions">The settings of the model, such as <see cref="WrapperOptions.NumTimePoints"/>; null for the defaults.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="verbose">Whether to print what R prints with <c>verbose = TRUE</c>, now and when the build is asked or stopped.</param>
    /// <returns>The build, whose <see cref="BartMachineBuild{TModel}.BartMachineWait"/> returns the model.</returns>
    public static BartMachineBuild<WrapperModel> BartMachineRecurrentNoWait(BartData covariates, IReadOnlyList<IReadOnlyList<double>> eventTimes, IReadOnlyList<double> endTime,
        BartOptions? options = null, WrapperOptions? wrapperOptions = null, int numThreads = 0, bool verbose = false) =>
        WrapperModel.StartRecurrent(covariates, eventTimes, endTime, options, wrapperOptions, numThreads, verbose);

    /// <summary>
    /// A hurdle model (R's bart_machine_hurdle()) of a response that is zero or positive: a BART model of whether it is zero and one of its positive values.
    /// </summary>
    /// <param name="covariates">The covariates.</param>
    /// <param name="y">The response, not negative, with zeros and at least 5 positive values.</param>
    /// <param name="options">The settings of the fits; null for the defaults.</param>
    /// <param name="wrapperOptions">The settings of the model; null for the defaults.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="verbose">Has no effect: as in R, these models print nothing when they are built.</param>
    /// <returns>The model.</returns>
    public static WrapperModel BartMachineHurdle(BartData covariates, IReadOnlyList<double> y, BartOptions? options = null,
        WrapperOptions? wrapperOptions = null, int numThreads = 0, IProgress<double>? progress = null, CancellationToken cancellationToken = default,
        bool verbose = false) =>
        WrapperModel.FitHurdle(covariates, y, options, wrapperOptions, numThreads, progress, cancellationToken, verbose);

    /// <summary><see cref="BartMachineHurdle"/> in the background, as <see cref="BartMachineNoWait"/>.</summary>
    /// <param name="covariates">The covariates.</param>
    /// <param name="y">The response, not negative, with zeros and at least 5 positive values.</param>
    /// <param name="options">The settings of the fits; null for the defaults.</param>
    /// <param name="wrapperOptions">The settings of the model; null for the defaults.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="verbose">Whether to print what R prints with <c>verbose = TRUE</c>, now and when the build is asked or stopped.</param>
    /// <returns>The build, whose <see cref="BartMachineBuild{TModel}.BartMachineWait"/> returns the model.</returns>
    public static BartMachineBuild<WrapperModel> BartMachineHurdleNoWait(BartData covariates, IReadOnlyList<double> y, BartOptions? options = null,
        WrapperOptions? wrapperOptions = null, int numThreads = 0, bool verbose = false) =>
        WrapperModel.StartHurdle(covariates, y, options, wrapperOptions, numThreads, verbose);

    /// <summary>
    /// Poisson or negative binomial regression of counts with log-linear BART (Murray 2021; R's bart_machine_count()): the logarithm of the rate is a sum of trees, and
    /// the mean of a row is its exposure times its rate.
    /// </summary>
    /// <param name="covariates">The covariates.</param>
    /// <param name="y">The counts: whole numbers, not negative and not all 0.</param>
    /// <param name="options">The settings of the fit; null for the defaults. A count model does not have SampleK = true, NumWarmStart, DispersedStarts and the settings of the
    /// error variance (Q, Nu, VarianceEstimate, SigSqEst).</param>
    /// <param name="wrapperOptions">Family, Exposure, PriorSd, DispersionPrior and ConfLevel; null for the defaults.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="verbose">Has no effect: as in R, these models print nothing when they are built.</param>
    /// <returns>The model, which predicts by <see cref="WrapperModel.PredictCount"/>.</returns>
    public static WrapperModel BartMachineCount(BartData covariates, IReadOnlyList<double> y, BartOptions? options = null,
        WrapperOptions? wrapperOptions = null, int numThreads = 0, IProgress<double>? progress = null, CancellationToken cancellationToken = default,
        bool verbose = false) =>
        WrapperModel.FitCount(covariates, y, options, wrapperOptions, numThreads, progress, cancellationToken);

    /// <summary><see cref="BartMachineCount"/> in the background, as <see cref="BartMachineNoWait"/>.</summary>
    /// <param name="covariates">The covariates.</param>
    /// <param name="y">The counts: whole numbers, not negative and not all 0.</param>
    /// <param name="options">The settings of the fit; null for the defaults. A count model does not have SampleK = true, NumWarmStart, DispersedStarts and the settings of the
    /// error variance (Q, Nu, VarianceEstimate, SigSqEst).</param>
    /// <param name="wrapperOptions">Family, Exposure, PriorSd, DispersionPrior and ConfLevel; null for the defaults.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="verbose">Whether to print what R prints with <c>verbose = TRUE</c>, now and when the build is asked or stopped.</param>
    /// <returns>The build, whose <see cref="BartMachineBuild{TModel}.BartMachineWait"/> returns the model.</returns>
    public static BartMachineBuild<WrapperModel> BartMachineCountNoWait(BartData covariates, IReadOnlyList<double> y, BartOptions? options = null,
        WrapperOptions? wrapperOptions = null, int numThreads = 0, bool verbose = false) =>
        WrapperModel.StartCount(covariates, y, options, wrapperOptions, numThreads, verbose);

    /// <summary>Builds a Bayesian causal forest, R's bart_machine_bcf().</summary>
    /// <param name="covariates">The covariates; missing values are imputed unless <see cref="BcfOptions.Impute"/> is false.</param>
    /// <param name="treatment">0 or 1 per row, both present.</param>
    /// <param name="y">The response.</param>
    /// <param name="options">The settings of the forest of mu and of the sampler; null for <see cref="BcfModel.DefaultOptions"/>, from which others should start.</param>
    /// <param name="bcfOptions">The settings of the forest of the effect, the propensity scores and the average effects; null for the defaults.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="verbose">Whether to print to the standard output what R prints with <c>verbose = TRUE</c>, line for line.</param>
    /// <returns>The model.</returns>
    public static BcfModel BartMachineBcf(BartData covariates, IReadOnlyList<double> treatment, IReadOnlyList<double> y, BartOptions? options = null,
        BcfOptions? bcfOptions = null, int numThreads = 0, IProgress<double>? progress = null, CancellationToken cancellationToken = default,
        bool verbose = false) =>
        BcfModel.Fit(covariates, treatment, y, options, bcfOptions, numThreads, progress, cancellationToken, verbose);

    /// <summary><see cref="BartMachineBcf"/> in the background, as <see cref="BartMachineNoWait"/>. A stop while the propensity scores are estimated leaves
    /// no model; one after that only shortens the outcome model.</summary>
    /// <param name="covariates">The covariates; missing values are imputed unless <see cref="BcfOptions.Impute"/> is false.</param>
    /// <param name="treatment">0 or 1 per row, both present.</param>
    /// <param name="y">The response.</param>
    /// <param name="options">The settings of the forest of mu and of the sampler; null for <see cref="BcfModel.DefaultOptions"/>, from which others should start.</param>
    /// <param name="bcfOptions">The settings of the forest of the effect, the propensity scores and the average effects; null for the defaults.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="verbose">Whether to print what R prints with <c>verbose = TRUE</c>, now and when the build is asked or stopped.</param>
    /// <returns>The build, whose <see cref="BartMachineBuild{TModel}.BartMachineWait"/> returns the model.</returns>
    public static BartMachineBuild<BcfModel> BartMachineBcfNoWait(BartData covariates, IReadOnlyList<double> treatment, IReadOnlyList<double> y,
        BartOptions? options = null, BcfOptions? bcfOptions = null, int numThreads = 0, bool verbose = false) =>
        BcfModel.Start(covariates, treatment, y, options, bcfOptions, numThreads, verbose);

    /// <summary>Reads a model file of any kind: a <see cref="BartModel"/> for regression and classification, a <see cref="WrapperModel"/> for the models built on
    /// the fits, a <see cref="MulticlassModel"/> for three or more classes, an <see cref="ExtendedModel"/> for those with more than trees, a
    /// <see cref="BcfModel"/> for causal forests. Use a switch on the result, or <see cref="ISavedModel.Kind"/>.</summary>
    /// <param name="path">A file that a package of bartMachine (any language, or R's bart_machine_save()) wrote.</param>
    /// <param name="labels">The names of the classes, for the file of a classification model of two classes that has none (of bartMachine 2.2, or of version 1 or 2). If the
    /// file has names, these must be the same in the same order. null: those of the file.</param>
    /// <returns>The model.</returns>
    public static ISavedModel BartMachineLoad(string path, ClassLabels? labels = null)
    {
        byte[] bytes = File.ReadAllBytes(path);
        if (labels == null)
        {
            return FromBytes(bytes);
        }
        ModelKind kind = KindOf(bytes);
        return kind is ModelKind.Regression or ModelKind.Classification ? BartModel.FromBytes(bytes, labels)
            : throw new ArgumentException($"labels are for the file of a classification model of two classes; this one is of kind {KindName(kind)}", nameof(labels));
    }

    /// <summary>Builds a model as R's bartMachine() does: a <see cref="BartModel"/> for numbers or two classes, a <see cref="MulticlassModel"/> (with the
    /// default method) for three or more classes.</summary>
    /// <param name="data">The predictors.</param>
    /// <param name="response">What to predict, one value per row.</param>
    /// <param name="options">The settings; null for the defaults.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="verbose">Whether to print to the standard output what R prints with <c>verbose = TRUE</c>, line for line.</param>
    /// <param name="printTreeIllustrations">Whether to also draw the trees to PNG files in the working directory, a file per posterior sample with its trees
    /// side by side: BART_sample_00001.png, BART_sample_00002.png, ... At a split is its rule, which sends a row to the left, at a leaf its value. This is slow,
    /// and there are as many files as samples: use it with few trees and samples. Not for three or more classes, as in R.</param>
    /// <returns>The model.</returns>
    public static ISavedModel BartMachineClasses(BartData data, Response response, BartOptions? options = null, int numThreads = 0, IProgress<double>? progress = null,
        CancellationToken cancellationToken = default, bool verbose = false, bool printTreeIllustrations = false)
    {
        BartModel.RefuseTreeIllustrations(printTreeIllustrations && response?.ManyClasses != null);
        return response?.ManyClasses != null ? BartMachineMulticlass(data, response, options, null, numThreads, progress, cancellationToken, verbose)
            : BartMachine(data, response!, options, numThreads, progress, cancellationToken, verbose, printTreeIllustrations);
    }

    /// <summary>Reads a model of any kind from the content of its file.</summary>
    /// <param name="bytes">The content of a model file.</param>
    /// <returns>The model.</returns>
    public static ISavedModel FromBytes(ReadOnlySpan<byte> bytes) => KindOf(bytes) switch
    {
        ModelKind.Regression or ModelKind.Classification => BartModel.FromBytes(bytes),
        ModelKind.MulticlassSequential or ModelKind.MulticlassProbitIndependent or ModelKind.MulticlassProbit or ModelKind.MulticlassLogit => MulticlassModel.FromBytes(bytes),
        ModelKind.Causal or ModelKind.Survival or ModelKind.CompetingRisks or ModelKind.Recurrent or ModelKind.Hurdle or ModelKind.Count => WrapperModel.FromBytes(bytes),
        ModelKind.LinearPart or ModelKind.RandomIntercepts or ModelKind.Ordinal or ModelKind.Heteroskedastic or ModelKind.Censored or ModelKind.LogResponse
            or ModelKind.Quantile or ModelKind.NonparametricErrors =>
            ExtendedModel.FromBytes(bytes),
        ModelKind.Bcf => BcfModel.FromBytes(bytes),
        ModelKind other => throw new ArgumentException($"the model is of kind {(int)other} ({KindName(other)}), which this version of the package does not know"),
    };

    /// <summary>R's k_fold_cv() at every point of a grid: predicts every row by models that did not see it, with random folds. With a seed, the folds are always
    /// the same. As in R, a fold's model of a regression has one chain unless <see cref="BartOptions.NumChains"/> is set.</summary>
    /// <param name="data">The predictors.</param>
    /// <param name="response">What to predict.</param>
    /// <param name="options">The settings that the grid does not change.</param>
    /// <param name="grid">The settings to compare.</param>
    /// <param name="kFolds">The number of folds.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="lossFunction">The error that <see cref="CrossValidation.OosError"/> has and <see cref="CrossValidation.Best"/> minimizes; for regression
    /// <see cref="CvLoss.Rmse"/>, the default, or <see cref="CvLoss.LogDensity"/>, with which the folds' models have other seeds, as in R.</param>
    /// <param name="probRuleClass">The probability above which the positive class is predicted.</param>
    /// <param name="heteroskedastic">Whether the noise of the models has a standard deviation that depends on the predictors, as in <see cref="ExtendedOptions"/>:
    /// regression only. Nu and q have no effect on such models.</param>
    /// <param name="numVarianceTrees">The number of trees of the forest of the variance; null: 50.</param>
    /// <param name="variancePriorSd">The prior of that forest, <see cref="ExtendedOptions.VariancePriorSd"/>; null: 1.5. Heteroskedastic models only.</param>
    /// <param name="summarizePosteriorVia">What the predictions of a regression are of the posterior draws; the errors are those of these predictions. Classification takes only the mean.</param>
    /// <param name="verbose">Whether to print to the standard error R's warning about means of models of log(y) that a few extreme draws rule.</param>
    /// <returns>The predictions and their errors.</returns>
    public static CrossValidation KFoldCv(BartData data, Response response, BartOptions options, Grid grid, int kFolds, int numThreads = 0,
        IProgress<double>? progress = null, CancellationToken cancellationToken = default, CvLoss lossFunction = CvLoss.Brier, double probRuleClass = 0.5,
        bool heteroskedastic = false, int? numVarianceTrees = null, double? variancePriorSd = null,
        SummarizePosteriorVia summarizePosteriorVia = SummarizePosteriorVia.Mean, bool verbose = false) =>
        RunFolds(data, response, options, grid, null, kFolds, numThreads, progress, cancellationToken, lossFunction, probRuleClass, heteroskedastic, numVarianceTrees, variancePriorSd,
            summarizePosteriorVia, verbose);

    /// <summary>R's k_fold_cv() at every point of a grid, with given folds.</summary>
    /// <param name="data">The predictors.</param>
    /// <param name="response">What to predict.</param>
    /// <param name="options">The settings that the grid does not change.</param>
    /// <param name="grid">The settings to compare.</param>
    /// <param name="foldsVec">The fold of every row, from 0 to the number of folds - 1.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="lossFunction">The error that <see cref="CrossValidation.OosError"/> has and <see cref="CrossValidation.Best"/> minimizes; for regression
    /// <see cref="CvLoss.Rmse"/>, the default, or <see cref="CvLoss.LogDensity"/>, with which the folds' models have other seeds, as in R.</param>
    /// <param name="probRuleClass">The probability above which the positive class is predicted.</param>
    /// <param name="heteroskedastic">Whether the noise of the models has a standard deviation that depends on the predictors, as in <see cref="ExtendedOptions"/>:
    /// regression only. Nu and q have no effect on such models.</param>
    /// <param name="numVarianceTrees">The number of trees of the forest of the variance; null: 50.</param>
    /// <param name="variancePriorSd">The prior of that forest, <see cref="ExtendedOptions.VariancePriorSd"/>; null: 1.5. Heteroskedastic models only.</param>
    /// <param name="summarizePosteriorVia">What the predictions of a regression are of the posterior draws; the errors are those of these predictions. Classification takes only the mean.</param>
    /// <param name="verbose">Whether to print to the standard error R's warning about means of models of log(y) that a few extreme draws rule.</param>
    /// <returns>The predictions and their errors.</returns>
    public static CrossValidation KFoldCv(BartData data, Response response, BartOptions options, Grid grid, int[] foldsVec, int numThreads = 0,
        IProgress<double>? progress = null, CancellationToken cancellationToken = default, CvLoss lossFunction = CvLoss.Brier, double probRuleClass = 0.5,
        bool heteroskedastic = false, int? numVarianceTrees = null, double? variancePriorSd = null,
        SummarizePosteriorVia summarizePosteriorVia = SummarizePosteriorVia.Mean, bool verbose = false)
    {
        int[] fromOne = FoldsFromOne(foldsVec, data.Rows);
        return RunFolds(data, response, options, grid, fromOne, fromOne.Max(), numThreads, progress, cancellationToken, lossFunction, probRuleClass, heteroskedastic, numVarianceTrees, variancePriorSd,
            summarizePosteriorVia, verbose);
    }

    /// <summary>Folds are numbered from 0 here and from 1 in the engine (as R's).</summary>
    internal static int[] FoldsFromOne(IReadOnlyList<int> folds, int rows)
    {
        ArgumentNullException.ThrowIfNull(folds);
        if (folds.Count != rows)
        {
            throw new ArgumentException("there must be one fold per row", nameof(folds));
        }
        if (folds.Any(f => f < 0))
        {
            throw new ArgumentException("the folds are numbered from 0", nameof(folds));
        }
        return folds.Select(f => f + 1).ToArray();
    }

    private static CrossValidation RunFolds(BartData data, Response response, BartOptions options, Grid grid, int[]? folds, int numFolds, int numThreads,
        IProgress<double>? progress, CancellationToken cancellationToken, CvLoss loss, double probRuleClass, bool heteroskedastic, int? numVarianceTrees,
        double? variancePriorSd, SummarizePosteriorVia summarizePosteriorVia, bool verbose)
    {
        bool ofNoise = heteroskedastic || variancePriorSd != null; // the engine refuses the prior without heteroskedastic models
        if (ofNoise && (response.Labels != null || response.ManyClasses != null))
        {
            throw new ArgumentException("heteroskedastic needs a numeric response");
        }
        List<BartOptions> points = grid.Points(options);
        if (points.Count == 0)
        {
            throw new ArgumentException("the grid has no points", nameof(grid));
        }
        double[] k = points.Select(o => o.K ?? double.NaN).ToArray(), q = points.Select(o => o.Q).ToArray(), nu = points.Select(o => o.Nu).ToArray(),
            alpha = points.Select(o => o.Alpha).ToArray();
        int[] numTrees = points.Select(o => o.NumTrees).ToArray();
        nint results = 0;
        void WithNoise(ExtendedOptions.Use use)
        {
            if (ofNoise)
            {
                ExtendedOptions.OfNoise(heteroskedastic, numVarianceTrees, variancePriorSd).ForCall(null, data.Rows, use);
            }
            else
            {
                use(null);
            }
        }
        Call(data, response, options, progress, cancellationToken, (table, y, o, run) => WithNoise(e => run.Make(user =>
        {
            nint r = 0;
            fixed (double* ks = k, qs = q, nus = nu, alphas = alpha)
            fixed (int* trees = numTrees, fold = folds)
            {
                var g = new Native.NativeGrid { NumPoints = points.Count, K = ks, Q = qs, Nu = nus, Alpha = alphas, NumTrees = trees };
                int status = Native.bart_k_fold_cv_via(table, y, o, e, &g, fold, numFolds, (int)loss, probRuleClass, (int)summarizePosteriorVia, Threads(numThreads),
                    run.Progress, user, &r);
                results = r;
                return status;
            }
        })));
        var found = new NamedArrays(results);
        WarnOfUnreliableMeans(found, data.Rows, verbose);
        return new CrossValidation(found, response.Labels);
    }

    /// <summary>R's warning about means of a model of log(y) that a few extreme draws rule.</summary>
    internal static void WarnOfUnreliableMeans(NamedArrays results, int rows, bool verbose)
    {
        if (verbose && results.VectorOrNull("unreliable_means") is double[] counts)
        {
            Native.Warning(true, (buffer, size) => Native.bart_unreliable_means_warning((int)counts.Max(), rows, buffer, size));
        }
    }

    /// <summary>R's bartMachineCV(): tries settings by cross-validation and builds the model of all rows with the best one: a <see cref="BartModel"/> for
    /// numbers or two classes, an <see cref="ExtendedModel"/> if a heteroskedastic one is chosen, a <see cref="MulticlassModel"/> (with the default method) for
    /// three or more classes. <c>Bart.BartMachineCV</c> and
    /// <see cref="Bart.BartMachineMulticlassCV"/> do the same for one kind.</summary>
    /// <param name="data">The predictors.</param>
    /// <param name="response">What to predict, one value per row.</param>
    /// <param name="options">The settings that the cross-validation does not choose; null for the defaults.</param>
    /// <param name="cvOptions">The settings to try, the folds, the loss and the search; null for the defaults.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="verbose">Whether to print to the standard output what R prints with <c>verbose = TRUE</c>, line for line.</param>
    /// <param name="printTreeIllustrations">Whether to also draw the trees to PNG files in the working directory, a file per posterior sample with its trees
    /// side by side: BART_sample_00001.png, BART_sample_00002.png, ... At a split is its rule, which sends a row to the left, at a leaf its value. This is slow,
    /// and there are as many files as samples: use it with few trees and samples. Of the model that is built; not for three or more classes, as in R.</param>
    /// <returns>The model and what the cross-validation found; dispose of it, or of its model.</returns>
    public static CvFit<ISavedModel> BartMachineClassesCV(BartData data, Response response, BartOptions? options = null, CvOptions? cvOptions = null, int numThreads = 0,
        IProgress<double>? progress = null, CancellationToken cancellationToken = default, bool verbose = false, bool printTreeIllustrations = false)
    {
        BartModel.RefuseTreeIllustrations(printTreeIllustrations && response?.ManyClasses != null);
        static CvFit<ISavedModel> Any<TModel>(CvFit<TModel> f) where TModel : ISavedModel =>
            new((ISavedModel?)f.Extended ?? f.Model, f.CvStats, f.Folds, f.CvTrials);
        return response?.ManyClasses != null ? Any(BartMachineMulticlassCV(data, response, options, null, cvOptions, numThreads, progress, cancellationToken, verbose))
            : Any(BartMachineCV(data, response!, options, cvOptions, numThreads, progress, cancellationToken, verbose, printTreeIllustrations));
    }

    /// <summary>
    /// Tests whether some columns help to predict the response: the model is compared with models of data whose rows of these columns are permuted together.
    /// This is the test for whether a column matters given the others; a factor is permuted as a whole. The p-value does not say
    /// how much it matters: for that, compare the error out of sample (KFoldCv) with and without the column.
    /// </summary>
    /// <param name="data">The predictors.</param>
    /// <param name="response">What to predict.</param>
    /// <param name="options">The settings of the models.</param>
    /// <param name="covariates">The names of the columns to test; none for all of them, by permuting the response.</param>
    /// <param name="numPermutations">The number of models of permuted data; the p-value is at least 1 / (numPermutations + 1).</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="stopAlpha">R's <c>stop_alpha</c> of <c>cov_importance_test()</c>: stop as soon as the p-value is above it whatever the remaining
    /// permutations give (the sequential p-value of Besag and Clifford 1991); the permuted fits are then those done. NaN (default): never stop.</param>
    /// <returns>The fits and the p-value.</returns>
    public static PermutationTestResult CovImportanceTest(BartData data, Response response, BartOptions options, IReadOnlyList<string> covariates,
        int numPermutations, int numThreads = 0, IProgress<double>? progress = null, CancellationToken cancellationToken = default, double stopAlpha = double.NaN)
    {
        if (response?.ManyClasses != null)
        {
            return double.IsNaN(stopAlpha) ? MulticlassModel.CovImportanceTest(data, response, options, null, covariates, numPermutations, numThreads, progress, cancellationToken)
                : throw new ArgumentException("a test for three or more classes has no early stop, as in R");
        }
        int stopAfter = PermutationStopAfter(stopAlpha, numPermutations);
        int[] at = covariates.Select(data.IndexOf).Append(0).ToArray(); // never empty, so that there is an address
        double[] permuted = new double[Math.Max(1, numPermutations)];
        double fit = 0, pValue = 0;
        int numDone = 0;
        Call(data, response!, options, progress, cancellationToken, (table, y, o, run) => run.Make(user =>
        {
            double f, p;
            int done, status;
            fixed (int* c = at)
            fixed (double* fits = permuted)
            {
                status = Native.bart_permutation_test_ex(table, y, o, c, covariates.Count, numPermutations, stopAfter,
                    Threads(numThreads), run.Progress, user, &f, fits, &done, &p);
            }
            (fit, pValue, numDone) = (f, p, done);
            return status;
        }));
        return new PermutationTestResult(fit, permuted[..numDone], pValue);
    }

    /// <summary>The number of permuted models at least as good as the model after which a permutation test with R's <c>stop_alpha</c> stops:
    /// max(1, floor(stopAlpha * (numPermutations + 1))), or 0 (never) for NaN.</summary>
    /// <param name="stopAlpha">Between 0 and 1, or NaN.</param>
    /// <param name="numPermutations">The number of permutations.</param>
    /// <returns>The count.</returns>
    public static int PermutationStopAfter(double stopAlpha, int numPermutations)
    {
        int stopAfter;
        Native.Check(Native.bart_permutation_stop_after(stopAlpha, numPermutations, &stopAfter));
        return stopAfter;
    }

    /// <summary>The residuals of the least-squares regression of y on the model matrix of the data (<see cref="DummifyData"/> with the default
    /// settings), as R's <c>linearity_test()</c> computes them; NaN for rows with missing values, which the regression leaves out.</summary>
    /// <param name="data">The predictors.</param>
    /// <param name="y">The response.</param>
    /// <returns>A residual per row.</returns>
    public static double[] OlsResiduals(BartData data, IReadOnlyList<double> y)
    {
        ArgumentNullException.ThrowIfNull(data);
        if (y.Count != data.Rows)
        {
            throw new ArgumentException($"y has {y.Count} values, the data {data.Rows} rows", nameof(y));
        }
        double[] values = y.ToArray(), residuals = new double[data.Rows];
        data.Use(table =>
        {
            fixed (double* v = values, r = residuals)
            {
                Native.Check(Native.bart_ols_residuals(table, v, r));
            }
        });
        return residuals;
    }

    /// <summary>R's <c>linearity_test()</c>: whether BART finds anything in what a linear model leaves. A model of the residuals of
    /// <see cref="OlsResiduals"/> is compared with models of null draws of them; a small p-value says that the response is not linear in the
    /// predictors.</summary>
    /// <remarks>The null draws are sign flips, not permutations: each residual keeps its record and its size, divided by sqrt(1 - h_i) (h_i its
    /// leverage), and gets a random sign, and the residuals of the same regression are taken again. If the noise is independent and symmetric about
    /// 0, a random sign does not change its distribution whatever its variance, so the test keeps its level under heteroskedastic noise, which
    /// permuting did not (the wild bootstrap: Wu 1986, Liu 1988, Mammen 1993; a sign-flip test: Hemerik, Goeman &amp; Finos 2020; leverage scaling:
    /// Davidson &amp; Flachaire 2008; re-projection: Freedman &amp; Lane 1983). It is exact for the noise and approximately so for the residuals, the
    /// more so the smaller the leverages; strongly skewed noise can still look like non-linearity. In simulations (100 data sets, 19 draws) linear
    /// data were rejected at 5% in 5% (n = 100) and 3% (n = 500) of data sets, heteroskedastic linear data in 7% and 8%.</remarks>
    /// <param name="data">The predictors, without missing values.</param>
    /// <param name="y">The response (not the residuals).</param>
    /// <param name="options">The settings of the models; null for the defaults.</param>
    /// <param name="numPermutations">The most models of null draws.</param>
    /// <param name="stopAlpha">R's <c>stop_alpha</c>: stop once the p-value is above it whatever the rest gives; NaN never to stop.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <returns>The test.</returns>
    public static PermutationTestResult LinearityTest(BartData data, IReadOnlyList<double> y, BartOptions? options = null, int numPermutations = 100,
        double stopAlpha = double.NaN, int numThreads = 0, IProgress<double>? progress = null, CancellationToken cancellationToken = default)
    {
        ArgumentNullException.ThrowIfNull(data);
        ArgumentNullException.ThrowIfNull(y);
        if (y.Count != data.Rows)
        {
            throw new ArgumentException($"y has {y.Count} values, the data {data.Rows} rows", nameof(y));
        }
        int stopAfter = PermutationStopAfter(stopAlpha, numPermutations);
        double[] permuted = new double[Math.Max(1, numPermutations)];
        double fit = 0, pValue = 0;
        int numDone = 0;
        Call(data, Response.Numeric(y), options ?? new BartOptions(), progress, cancellationToken, (table, values, o, run) => run.Make(user =>
        {
            double f, p;
            int done, status;
            fixed (double* fits = permuted)
            {
                status = Native.bart_linearity_test(table, values, o, numPermutations, stopAfter, Threads(numThreads), run.Progress, user, &f, fits,
                    &done, &p);
            }
            (fit, pValue, numDone) = (f, p, done);
            return status;
        }));
        return new PermutationTestResult(fit, permuted[..numDone], pValue);
    }

    /// <summary>The model matrix that the trees of a model of these data and settings split on (R's <c>dummify_data()</c> with the default settings): the
    /// numeric columns, an indicator per level of every factor and, with UseMissingData and MissingIndicators, the indicators of missing values. Its
    /// columns are <see cref="FeatureNames"/>; NaN where a value is missing.</summary>
    /// <param name="data">The predictors.</param>
    /// <param name="options">The settings; null for the defaults.</param>
    /// <returns>A row per row of the data and a column per feature.</returns>
    public static double[,] DummifyData(BartData data, BartOptions? options = null)
    {
        ArgumentNullException.ThrowIfNull(data);
        BartOptions settings = options ?? new BartOptions();
        int p = FeatureNames(data, settings).Count;
        double[] values = new double[CheckedSize((long)data.Rows * p)];
        data.Use(table => settings.ForCall(data, false, o =>
        {
            fixed (double* to = values)
            {
                Native.Check(Native.bart_model_matrix(table, o, to));
            }
        }));
        return Matrix(data.Rows, p, values);
    }

    /// <summary>Selects features by comparing how often the trees split on them with how often they do when the response is permuted (Bleich et al. 2014).
    /// Not selected does not mean unimportant. The proportions sum to 1, so a few strong features, which take most of the splits,
    /// push the others below their own proportions under permuted responses, however much they matter; and every level of a
    /// factor is judged by itself. To ask whether a column matters, use CovImportanceTest.</summary>
    /// <remarks>
    /// <para>
    /// As in R, the models have one chain for a regression and one per thread for a classification, whatever <c>NumChains</c> says, at most 250
    /// iterations of burn-in and at least 100 samples; so the result for a classification depends on <paramref name="numThreads"/>, also with a seed.
    /// The models always have uniform split probabilities, so <c>Sparse</c> in <paramref name="options"/> is ignored: the sparse prior piles the
    /// splits of every model, null ones included, onto a few features, which raises the cutoffs until hardly anything is selected.
    /// </para>
    /// <para>
    /// How much the rules find depends on the data, and not always in the expected direction. In the package's calibration study
    /// (calibration/inference/var_selection_study.R, 50 data sets per setting) the local rule found all five useful features of Friedman's function
    /// with 250 and with 500 records, but the global max rule found 95% of them with 250 records and 89% with 500: with more records the weakest
    /// useful feature fell below the global cutoff more often. With small linear effects the global rules found 30-40% of the useful features and in
    /// classification 40-65%, where the local rule found 60-90%. The error rates kept to <paramref name="alpha"/> in every setting. This is a
    /// property of the procedures, not of their implementation (run with the models of the R package dbarts they found the same): the global rules
    /// guard against any false selection, which costs power for weak effects, so the local rule is the one to use when weak effects matter.
    /// </para>
    /// </remarks>
    /// <param name="data">The predictors.</param>
    /// <param name="response">What to predict.</param>
    /// <param name="options">The settings of the models, except for the number of trees.</param>
    /// <param name="numReplicates">The number of models whose shares of splits are averaged.</param>
    /// <param name="numPermutations">The number of models of a permuted response; nothing can be chosen if 1 / (numPermutations + 1) is larger than alpha.</param>
    /// <param name="numTrees">The number of trees of every model: few, so that the features compete.</param>
    /// <param name="alpha">The level of the rules, such as 0.05.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="verbose">Whether to print to the standard error R's warning about too few permutations to select anything.</param>
    /// <returns>The features chosen by each of three rules.</returns>
    public static VariableSelection VarSelectionByPermute(BartData data, Response response, BartOptions options, int numReplicates, int numPermutations, int numTrees,
        double alpha, int numThreads = 0, IProgress<double>? progress = null, CancellationToken cancellationToken = default, bool verbose = false)
    {
        Native.Warning(verbose, (buffer, size) => Native.bart_permutations_warning(numPermutations, alpha, buffer, size));
        IReadOnlyList<string> features = FeatureNames(data, options, response.Labels != null);
        int p = features.Count;
        double[] inclusion = new double[p], local = new double[p], globalSe = new double[p];
        int[] chosen = new int[3 * p];
        double globalMax = 0;
        Call(data, response, options, progress, cancellationToken, (table, y, o, run) => run.Make(user =>
        {
            double max;
            int status;
            fixed (double* shares = inclusion, l = local, g = globalSe)
            fixed (int* to = chosen)
            {
                status = Native.bart_select_variables_with_cutoffs(table, y, o, numReplicates, numPermutations, numTrees, alpha, Threads(numThreads),
                    run.Progress, user, shares, to, l, &max, g);
            }
            globalMax = max;
            return status;
        }));
        string[] Rule(int rule) => features.Where((_, j) => chosen[rule * p + j] != 0).ToArray();
        return new VariableSelection(features, inclusion, Rule(0), Rule(2), Rule(1), local, globalSe, globalMax); // the engine's order: local, max, SE
    }

    /// <summary>R's var_selection_by_permute_cv(): which of the three rules of <c>VarSelectionByPermute</c> selects the features that predict best out of fold,
    /// and what this rule selects from all rows. The models that select have R's settings: one chain for regression, at most 250 iterations of burn-in, at
    /// least 100 samples, no sparse prior. For classification they have a chain per thread, as in R, so the result can depend on the number of
    /// threads.</summary>
    /// <param name="data">The predictors.</param>
    /// <param name="response">What to predict.</param>
    /// <param name="options">The settings of the models, except for the numbers of trees; null for the defaults.</param>
    /// <param name="kFolds">The number of random folds, which follow from the seed; ignored with <paramref name="foldsVec"/>.</param>
    /// <param name="foldsVec">The fold of every row, from 0 to the number of folds - 1; null for random ones.</param>
    /// <param name="numReplicates">The number of models whose shares of splits are averaged.</param>
    /// <param name="numPermutations">The number of models of a permuted response.</param>
    /// <param name="numTrees">The number of trees of the models that select.</param>
    /// <param name="alpha">The level of the rules.</param>
    /// <param name="numTreesFinal">The number of trees of the models that predict.</param>
    /// <param name="probRuleClass">Classification: the probability above which the positive class is predicted.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="verbose">Whether to print to the standard error R's warning about too few permutations to select anything.</param>
    /// <returns>The best rule, its features and the errors of the rules.</returns>
    public static VariableSelectionCv VarSelectionByPermuteCv(BartData data, Response response, BartOptions? options = null, int kFolds = 5,
        IReadOnlyList<int>? foldsVec = null, int numReplicates = 5, int numPermutations = 100, int numTrees = 20, double alpha = 0.05, int numTreesFinal = 50,
        double probRuleClass = 0.5, int numThreads = 0, IProgress<double>? progress = null, CancellationToken cancellationToken = default, bool verbose = false)
    {
        ArgumentNullException.ThrowIfNull(data);
        ArgumentNullException.ThrowIfNull(response);
        Native.Warning(verbose, (buffer, size) => Native.bart_permutations_warning(numPermutations, alpha, buffer, size));
        int[]? fromOne = foldsVec == null ? null : FoldsFromOne(foldsVec, data.Rows);
        nint results = 0;
        Call(data, response, options, progress, cancellationToken, (table, y, o, run) => run.Make(user =>
        {
            nint r = 0;
            fixed (int* fold = fromOne)
            {
                int status = Native.bart_select_variables_cv(table, y, o, fold, fromOne?.Max() ?? kFolds, numReplicates, numPermutations, numTrees, alpha,
                    numTreesFinal, probRuleClass, Threads(numThreads), run.Progress, user, &r);
                results = r;
                return status;
            }
        }));
        return SelectionCv(new NamedArrays(results), FeatureNames(data, options, response.Labels != null));
    }

    /// <summary>The features that a model of these data would have.</summary>
    /// <param name="data">The predictors.</param>
    /// <param name="options">The settings, of which those about missing values and factors matter; null for the defaults.</param>
    /// <param name="classification">Whether the model would be one for classification.</param>
    /// <returns>Their names, in the order of the model.</returns>
    public static IReadOnlyList<string> FeatureNames(BartData data, BartOptions? options = null, bool classification = false)
    {
        byte[] names = [];
        data.Use(table => (options ?? new BartOptions()).ForCall(data, classification, o =>
        {
            nuint size = 0;
            Native.Check(Native.bart_feature_names_of(table, o, null, &size));
            names = new byte[size];
            fixed (byte* to = &System.Runtime.InteropServices.MemoryMarshal.GetArrayDataReference(names))
            {
                Native.Check(Native.bart_feature_names_of(table, o, to, &size));
            }
        }));
        return names.Length == 0 ? [] : System.Text.Encoding.UTF8.GetString(names, 0, names.Length - 1).Split('\0');
    }

    /// <summary>How much models of the same data use each feature (R's investigate_var_importance()).
    /// The proportions say how the trees use the features, not whether a feature matters: a factor has a proportion per level
    /// (add them up for the column), and strong features take splits from the others. To ask whether a column matters, use
    /// CovImportanceTest.</summary>
    /// <param name="data">The predictors.</param>
    /// <param name="response">What to predict.</param>
    /// <param name="options">The settings of the models, except for the number of trees; null for the defaults.</param>
    /// <param name="numReplicates">The number of models.</param>
    /// <param name="numTrees">The number of trees of every model, in place of that of the options; the default is R's.</param>
    /// <param name="type">Whether to count the splits on a feature or the trees that split on it.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <returns>The share of every feature in every model.</returns>
    public static VariableImportance InvestigateVarImportance(BartData data, Response response, BartOptions? options = null, int numReplicates = 5, int numTrees = 20,
        CountType type = CountType.Splits, int numThreads = 0, IProgress<double>? progress = null, CancellationToken cancellationToken = default)
    {
        BartOptions settings = (options ?? new BartOptions()) with { NumTrees = numTrees };
        IReadOnlyList<string> features = FeatureNames(data, settings, response.Labels != null);
        double[] results = new double[CheckedSize((long)Math.Max(1, numReplicates) * features.Count)];
        Call(data, response, settings, progress, cancellationToken, (table, y, o, run) => run.Make(user =>
        {
            fixed (double* to = results)
            {
                return Native.bart_replicate_inclusion(table, y, o, numReplicates, (int)type, Threads(numThreads), run.Progress, user, to);
            }
        }));
        return new VariableImportance(features, Matrix(numReplicates, features.Count, results));
    }

    /// <summary>How often pairs of features interact in models of the same data (R's interaction_investigator()).</summary>
    /// <param name="data">The predictors.</param>
    /// <param name="response">What to predict.</param>
    /// <param name="options">The settings of the models, except for the number of trees; null for the defaults.</param>
    /// <param name="numReplicates">The number of models.</param>
    /// <param name="numTrees">The number of trees of every model, in place of that of the options; the default is R's.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <returns>The average and the standard deviation of the counts of every pair.</returns>
    public static Interactions InteractionInvestigator(BartData data, Response response, BartOptions? options = null, int numReplicates = 5, int numTrees = 20, int numThreads = 0,
        IProgress<double>? progress = null, CancellationToken cancellationToken = default)
    {
        BartOptions settings = (options ?? new BartOptions()) with { NumTrees = numTrees };
        IReadOnlyList<string> features = FeatureNames(data, settings, response.Labels != null);
        int p = features.Count;
        double[] mean = new double[CheckedSize((long)p * p)], sd = new double[p * p];
        Call(data, response, settings, progress, cancellationToken, (table, y, o, run) => run.Make(user =>
        {
            fixed (double* m = mean, s = sd)
            {
                return Native.bart_replicate_interactions(table, y, o, numReplicates, Threads(numThreads), run.Progress, user, m, s);
            }
        }));
        return new Interactions(features, Matrix(p, p, mean), Matrix(p, p, sd), numReplicates);
    }

    /// <summary>The error of models with different numbers of trees (R's rmse_by_num_trees()). Regression only.</summary>
    /// <param name="data">The predictors.</param>
    /// <param name="response">What to predict.</param>
    /// <param name="options">The settings of the models, except for the number of trees.</param>
    /// <param name="numTrees">The numbers of trees to compare; null for R's: 5, 10, 20, 30, 40, 50, 100, 150 and 200.</param>
    /// <param name="numReplicates">The number of models of every size.</param>
    /// <param name="inSample">Whether the error is that on the training data; otherwise on rows held out at random.</param>
    /// <param name="holdoutShare">The share of the rows that is held out.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <returns>The root mean squared error of every replicate (first index) for every number of trees (second index).</returns>
    public static double[,] RmseByNumTrees(BartData data, Response response, BartOptions? options = null, int[]? numTrees = null, int numReplicates = 4,
        bool inSample = false, double holdoutShare = 0.3, int numThreads = 0, IProgress<double>? progress = null, CancellationToken cancellationToken = default)
    {
        numTrees ??= [5, 10, 20, 30, 40, 50, 100, 150, 200];
        double[] results = new double[CheckedSize((long)Math.Max(1, numReplicates) * Math.Max(1, numTrees.Length))];
        Call(data, response, options, progress, cancellationToken, (table, y, o, run) => run.Make(user =>
        {
            fixed (int* counts = numTrees)
            fixed (double* to = results)
            {
                return Native.bart_rmse_by_num_trees(table, y, o, counts, numTrees.Length, numReplicates, inSample ? 1 : 0, holdoutShare, Threads(numThreads),
                    run.Progress, user, to);
            }
        }));
        return Matrix(numReplicates, numTrees.Length, results);
    }

    /// <summary>The Shapiro-Wilk test of normality, for example of residuals.</summary>
    /// <param name="x">3 to 5000 numbers.</param>
    /// <returns>The statistic and the p-value.</returns>
    public static ShapiroWilk ShapiroWilk(double[] x)
    {
        double w, p;
        fixed (double* values = x)
        {
            Native.Check(Native.bart_shapiro_wilk(values, x.Length, &w, &p));
        }
        return new ShapiroWilk(w, p);
    }

    internal delegate void Build(Native.TableHandle table, double* y, Native.Options* options, Native.Run run);

    internal static void Call(BartData data, Response response, BartOptions? options, IProgress<double>? progress, CancellationToken cancellationToken, Build build)
    {
        ArgumentNullException.ThrowIfNull(data);
        ArgumentNullException.ThrowIfNull(response);
        if (response.Count != data.Rows)
        {
            throw new ArgumentException($"the response has {response.Count} values, the data {data.Rows} rows");
        }
        if (response.ManyClasses != null)
        {
            throw new ArgumentException($"this is for regression and two classes, not for a response of {response.ManyClasses.Length} classes");
        }
        data.Use(table => (options ?? new BartOptions()).ForCall(data, response.Labels != null, o =>
        {
            fixed (double* y = response.Values)
            {
                build(table, y, o, new Native.Run(progress, cancellationToken));
            }
        }));
    }

    internal static int Threads(int numThreads) => numThreads switch
    {
        < 0 => throw new ArgumentOutOfRangeException(nameof(numThreads), "the number of threads must not be negative"),
        0 => Environment.ProcessorCount,
        _ => numThreads,
    };

    internal static int CheckedSize(long size) => size <= Array.MaxLength ? (int)size
        : throw new ArgumentException($"the result has {size} elements, more than an array can hold: pass fewer rows at a time");

    /// <summary>A matrix as the engine wants it.</summary>
    internal static double[] ColumnMajor(double[,] matrix)
    {
        int rows = matrix.GetLength(0), columns = matrix.GetLength(1);
        double[] values = new double[rows * columns];
        for (int i = 0; i < rows; i++)
        {
            for (int j = 0; j < columns; j++)
            {
                values[i + rows * j] = matrix[i, j];
            }
        }
        return values;
    }

    /// <summary>The engine's matrices are column by column.</summary>
    internal static T[,] Matrix<T>(int rows, int columns, T[] values)
    {
        T[,] matrix = new T[rows, columns];
        for (int i = 0; i < rows; i++)
        {
            for (int j = 0; j < columns; j++)
            {
                matrix[i, j] = values[i + rows * j];
            }
        }
        return matrix;
    }
}
