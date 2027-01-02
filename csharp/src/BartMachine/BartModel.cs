using System.Runtime.InteropServices;

namespace BartMachine;

/// <summary>
/// A fitted model: draws from the posterior distribution of a sum of trees. Several threads can use it at once.
/// </summary>
/// <remarks>
/// <para><see cref="Dispose"/> frees its memory, which is outside the managed heap. The garbage collector does so too, but late. Afterwards, the methods throw
/// <see cref="ObjectDisposedException"/>.</para>
/// <para>Predictions are on the scale of the response or, for classification, the probability of the positive class. A number of threads of 0 means one per
/// processor. Every call that can take long has a <see cref="CancellationToken"/>, which the engine looks at about every 0.1 seconds.</para>
/// </remarks>
public sealed unsafe class BartModel : ISavedModel
{
    internal readonly Native.ModelHandle model;

    private BartModel(nint handle, ClassLabels? labels)
    {
        model = new Native.ModelHandle(handle);
        if (labels != null) // for the engine, which writes them into the file; an error if the file has others, or these in the other order
        {
            Native.WithTexts([labels.Positive, labels.Negative], names => Native.Check(Native.bart_set_labels(model, names)));
        }
        else if (Native.bart_num_labels(model) == 2)
        {
            labels = new ClassLabels(Native.Text(Native.bart_label(model, 1))!, Native.Text(Native.bart_label(model, 0))!);
        }
        Labels = labels;
        IsClassification = Native.bart_is_classification(model) != 0;
        NumDraws = Native.bart_num_samples(model);
        NumTrees = Native.bart_num_trees(model);
        string[] features = new string[Native.bart_num_features(model)];
        for (int j = 0; j < features.Length; j++)
        {
            features[j] = Native.Text(Native.bart_feature_name(model, j))!;
        }
        FeatureNames = features;
        TrainingColumn[] columns = new TrainingColumn[Native.bart_num_columns(model)];
        for (int j = 0; j < columns.Length; j++)
        {
            string[] levels = new string[Native.bart_column_num_levels(model, j)];
            for (int l = 0; l < levels.Length; l++)
            {
                levels[l] = Native.Text(Native.bart_column_level(model, j, l))!;
            }
            columns[j] = new TrainingColumn(Native.Text(Native.bart_column_name(model, j))!, levels);
        }
        TrainingColumns = columns;
    }

    /// <summary>Whether the model is one for classification.</summary>
    public bool IsClassification { get; }

    /// <summary>The names of the classes, or null for regression or a model from a file without them.</summary>
    public ClassLabels? Labels { get; }

    /// <summary>The number of posterior draws.</summary>
    public int NumDraws { get; }

    /// <summary>The number of trees in each draw.</summary>
    public int NumTrees { get; }

    /// <summary>The features that the trees split on: the columns of numbers, an indicator for every level of a factor, such as region_north, and, if asked for,
    /// indicators of missing values, such as M_age.</summary>
    public IReadOnlyList<string> FeatureNames { get; }

    /// <summary>The columns of the data that the model was built with, which new data need too.</summary>
    public IReadOnlyList<TrainingColumn> TrainingColumns { get; }

    /// <summary>Takes over a model that the engine built.</summary>
    internal static BartModel Of(nint handle, ClassLabels? labels) => new(handle, labels);

    /// <summary><see cref="Bart.BartMachine"/>.</summary>
    internal static BartModel Fit(BartData data, Response response, BartOptions? options = null, int numThreads = 0, IProgress<double>? progress = null,
        CancellationToken cancellationToken = default, bool verbose = false, bool printTreeIllustrations = false)
    {
        RefuseMulticlass(response);
        nint handle = 0;
        Bart.Call(data, response, options, progress, cancellationToken, (table, y, o, run) =>
        {
            Native.Message(verbose, (buffer, size) => Native.bart_fit_messages(table, o, response.Labels?.Positive, 0, buffer, size));
            run.Make(user =>
            {
                nint result;
                int status = Native.bart_fit(table, y, o, Bart.Threads(numThreads), run.Progress, user, &result);
                handle = result;
                return status;
            });
        });
        var built = new BartModel(handle, response.Labels);
        built.PrintTreeIllustrations(printTreeIllustrations, verbose, built, cancellationToken);
        return built;
    }

    private static void RefuseMulticlass(Response response)
    {
        ArgumentNullException.ThrowIfNull(response);
        if (response.ManyClasses != null)
        {
            throw new ArgumentException($"the response has {response.ManyClasses.Length} classes: use Bart.BartMachineMulticlass() or Bart.BartMachineClasses()");
        }
    }

    /// <summary><see cref="Bart.BartMachineNoWait"/>.</summary>
    internal static BartMachineBuild<BartModel> Start(BartData data, Response response, BartOptions? options, int numThreads, bool verbose, bool printTreeIllustrations)
    {
        RefuseMulticlass(response);
        nint build = 0;
        Bart.Call(data, response, options, null, default, (table, y, o, run) =>
        {
            Native.Message(verbose, (buffer, size) => Native.bart_fit_messages(table, o, response.Labels?.Positive, 0, buffer, size));
            nint result;
            Native.Check(Native.bart_fit_start(table, y, o, Bart.Threads(numThreads), &result));
            build = result;
        });
        ClassLabels? labels = response.Labels;
        return new BartMachineBuild<BartModel>(build, verbose, done => OfBuild(done, labels, verbose, printTreeIllustrations));
    }

    private static BartModel OfBuild(Native.BuildHandle done, ClassLabels? labels, bool verbose, bool printTreeIllustrations)
    {
        var built = new BartModel(Builds.Take(result => Native.bart_build_model(done, result)), labels);
        built.PrintTreeIllustrations(printTreeIllustrations, verbose, built, default);
        return built;
    }

    /// <summary><c>Bart.BartMachineCVNoWait</c>, and <see cref="Bart.BartMachineExtendedCVNoWait"/> where the choice is between kinds. shape: what the caller gets of the
    /// result.</summary>
    internal static BartMachineBuild<CvFit<TModel>> StartCv<TModel>(BartData data, Response response, BartOptions? options, CvOptions? cvOptions, int numThreads, bool verbose,
        bool printTreeIllustrations, Func<CvFit<BartModel>, CvFit<TModel>> shape) where TModel : ISavedModel
    {
        CvOptions tries = cvOptions ?? new CvOptions();
        ExtendedOptions? noise = NoiseOf(data, response, tries);
        nint build = 0;
        Bart.Call(data, response, options, null, default, (table, y, o, run) => tries.ForCall(data.Rows, cv =>
        {
            if (noise != null)
            {
                noise.ForCall(null, data.Rows, e => build = Builds.Take(result => Native.bart_fit_regression_cv_start(table, y, o, e, cv, Bart.Threads(numThreads), result)));
            }
            else
            {
                build = Builds.Take(result => Native.bart_fit_cv_start(table, y, o, cv, Bart.Threads(numThreads), result));
            }
        }));
        ClassLabels? labels = response.Labels;
        return Builds.CrossValidating(build, verbose, done =>
        {
            NamedArrays stats = Builds.Stats(done);
            return shape(Native.bart_build_is_extended(done) != 0
                ? CvFit<BartModel>.Of(null!, stats, ExtendedModel.OfBuild(done, verbose, printTreeIllustrations))
                : CvFit<BartModel>.Of(OfBuild(done, labels, verbose, printTreeIllustrations), stats));
        });
    }

    /// <summary>Draws the trees of a model that was just built to files in the working directory, if asked. A failure disposes of the model that would be returned.</summary>
    internal void PrintTreeIllustrations(bool wanted, bool verbose, IDisposable built, CancellationToken cancellationToken)
    {
        if (!wanted)
        {
            return;
        }
        try
        {
            Native.Message(verbose, (buffer, size) => Native.bart_tree_illustrations_message(model, buffer, size));
            var run = new Native.Run(null, cancellationToken);
            run.Make(user => Native.bart_print_tree_illustrations(model, null, run.Progress, user));
        }
        catch
        {
            built.Dispose();
            throw;
        }
    }

    /// <summary>For the models that R does not draw.</summary>
    internal static void RefuseTreeIllustrations(bool wanted)
    {
        if (wanted)
        {
            throw new ArgumentException("printTreeIllustrations is not available for models of three or more classes");
        }
    }

    /// <summary>Checks the arguments of a cross-validation. The settings of the noise if heteroskedastic models are tried, else null.</summary>
    private static ExtendedOptions? NoiseOf(BartData data, Response response, CvOptions tries)
    {
        ArgumentNullException.ThrowIfNull(data);
        ArgumentNullException.ThrowIfNull(response);
        if (response.ManyClasses != null)
        {
            throw new ArgumentException($"the response has {response.ManyClasses.Length} classes: use Bart.BartMachineMulticlassCV() or Bart.BartMachineClassesCV()");
        }
        if (tries.VariancePriorSd != null && response.Labels != null)
        {
            throw new ArgumentException("VariancePriorSd needs a numeric response");
        }
        // the engine refuses the prior without heteroskedastic models
        return response.Labels == null && (tries.NoiseKinds?.Contains(true) == true || tries.VariancePriorSd != null)
            ? ExtendedOptions.OfNoise(false, tries.NumVarianceTrees, tries.VariancePriorSd) : null;
    }

    /// <summary><c>Bart.BartMachineCV</c>.</summary>
    internal static CvFit<BartModel> FitCv(BartData data, Response response, BartOptions? options = null, CvOptions? cvOptions = null, int numThreads = 0,
        IProgress<double>? progress = null, CancellationToken cancellationToken = default, bool verbose = false, bool printTreeIllustrations = false)
    {
        CvOptions tries = cvOptions ?? new CvOptions();
        ExtendedOptions? noise = NoiseOf(data, response, tries);
        nint handle = 0, other = 0, stats = 0; // one of the first two is a model
        CvFit<BartModel>? result = null;
        Bart.Call(data, response, options, progress, cancellationToken, (table, y, o, run) => tries.ForCall(data.Rows, cv =>
        {
            Native.Message(verbose, (buffer, size) => Native.bart_cv_messages(o, cv, 0, buffer, size));
            run.Make(user =>
            {
                if (noise != null)
                {
                    int code = 0;
                    noise.ForCall(null, data.Rows, e =>
                    {
                        nint m1 = 0, m2 = 0, s1 = 0;
                        code = Native.bart_fit_regression_cv(table, y, o, e, cv, Bart.Threads(numThreads), run.Progress, user, &m1, &m2, &s1);
                        (handle, other, stats) = (m1, m2, s1);
                    });
                    return code;
                }
                nint m = 0, s = 0;
                int status = Native.bart_fit_cv(table, y, o, cv, Bart.Threads(numThreads), run.Progress, user, &m, &s);
                (handle, stats) = (m, s);
                return status;
            });
            BartModel? model = null;
            ExtendedModel? extended = null;
            NamedArrays found = NamedArrays.After(stats, () =>
            {
                if (other != 0)
                {
                    extended = new ExtendedModel(other);
                }
                else
                {
                    model = new BartModel(handle, response.Labels);
                }
                Native.Message(verbose, (buffer, size) => Native.bart_cv_messages(o, cv, stats, buffer, size));
            });
            result = CvFit<BartModel>.Of(model!, found, extended);
            if (verbose) // R's order: the settings, the chosen one, the messages of its model
            {
                (options ?? new BartOptions()).WithBest(result.CvStats, response.Labels == null).ForCall(data, response.Labels != null, best =>
                    Native.Message(true, (buffer, size) => Native.bart_fit_messages(table, best, response.Labels?.Positive, 0, buffer, size)));
            }
        }));
        if (result!.Extended != null)
        {
            result.Extended.Illustrated(printTreeIllustrations, verbose, cancellationToken);
        }
        else
        {
            result.Model.PrintTreeIllustrations(printTreeIllustrations, verbose, result.Model, cancellationToken);
        }
        return result;
    }

    /// <summary><see cref="Bart.BartMachineAsync"/>.</summary>
    internal static Task<BartModel> FitAsync(BartData data, Response response, BartOptions? options = null, int numThreads = 0,
        IProgress<double>? progress = null, CancellationToken cancellationToken = default, bool verbose = false,
        bool printTreeIllustrations = false) =>
        Task.Factory.StartNew(() => Fit(data, response, options, numThreads, progress, cancellationToken, verbose, printTreeIllustrations), cancellationToken,
            TaskCreationOptions.LongRunning | TaskCreationOptions.DenyChildAttach, TaskScheduler.Default);

    /// <summary>Reads a model from the bytes that <see cref="ToBytes()"/> gives.</summary>
    /// <param name="bytes">The content of a file of a model.</param>
    /// <param name="labels">The names of the classes, for the bytes of a classification model without them (of bartMachine 2.2, or of version 1 or 2). If the
    /// bytes have names, these must be the same in the same order.</param>
    /// <returns>The model.</returns>
    public static BartModel FromBytes(ReadOnlySpan<byte> bytes, ClassLabels? labels = null)
    {
        nint handle;
        byte none = 0;
        fixed (byte* buffer = bytes)
        {
            Native.Check(Native.bart_deserialize(buffer == null ? &none : buffer, (nuint)bytes.Length, &handle));
        }
        return new BartModel(handle, labels);
    }

    /// <summary>Which kind of model it is: <see cref="ModelKind.Regression"/> or <see cref="ModelKind.Classification"/>.</summary>
    public ModelKind Kind => IsClassification ? ModelKind.Classification : ModelKind.Regression;

    /// <summary>
    /// Saves the model in a file that the packages for all languages read: version 2 of the model file, or for a classification version 3, which has the names of the
    /// classes. It does not hold the training data.
    /// </summary>
    /// <param name="path">The file.</param>
    public void BartMachineSave(string path) => File.WriteAllBytes(path, ToBytes());

    /// <summary>Saves the model in a given version of the model file: 2 (compact trees) or 1 (the layout of bartMachine 2.2, for programs that read only
    /// that), which hold no names of classes (give them to <see cref="Bart.BartMachineLoad"/>), or 3 (a classification with them). 0 is the default: the version that holds
    /// all of the model. The engine reads all of them.</summary>
    /// <param name="path">The file.</param>
    /// <param name="version">0, 1, 2 or 3.</param>
    public void BartMachineSave(string path, int version) => File.WriteAllBytes(path, ToBytes(version));

    /// <summary>The content of the file that <see cref="BartMachineSave(string)"/> writes.</summary>
    /// <returns>The bytes.</returns>
    public byte[] ToBytes()
    {
        nuint size = 0;
        Native.Check(Native.bart_serialize(model, null, &size));
        byte[] bytes = new byte[size];
        fixed (byte* buffer = bytes)
        {
            Native.Check(Native.bart_serialize(model, buffer, &size));
        }
        return bytes;
    }

    /// <summary>The content of the file that <see cref="BartMachineSave(string, int)"/> writes.</summary>
    /// <param name="version">0, 1, 2 or 3.</param>
    /// <returns>The bytes.</returns>
    public byte[] ToBytes(int version)
    {
        nuint size = 0;
        Native.Check(Native.bart_serialize_version(model, version, null, &size));
        byte[] bytes = new byte[size];
        fixed (byte* buffer = bytes)
        {
            Native.Check(Native.bart_serialize_version(model, version, buffer, &size));
        }
        return bytes;
    }

    private delegate int Call(Native.TableHandle table, double* result);

    private double[] Results(BartData data, long perRow, bool verbose, CancellationToken cancellationToken, Call call)
    {
        ArgumentNullException.ThrowIfNull(data);
        ObjectDisposedException.ThrowIf(model.IsClosed, this);
        if (verbose)
        {
            data.Use(table => Native.Warning(true, (buffer, size) => Native.bart_new_data_warning(model, table, buffer, size)));
        }
        return ResultsOf(data, data.Rows * perRow, cancellationToken, call);
    }

    private double[] ResultsOf(BartData data, long size, CancellationToken cancellationToken, Call call)
    {
        ArgumentNullException.ThrowIfNull(data);
        ObjectDisposedException.ThrowIf(model.IsClosed, this);
        double[] results = new double[Bart.CheckedSize(size)];
        data.Use(table => new Native.Run(null, cancellationToken).Make(_ =>
        {
            fixed (double* to = &MemoryMarshal.GetArrayDataReference(results))
            {
                return call(table, to);
            }
        }));
        return results;
    }

    /// <summary>The posterior mean at every row or, of a regression, the median or the mode of its posterior draws.</summary>
    /// <param name="data">New data.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="verbose">Whether to print to the standard error R's warning about columns and levels that the training data did not have.</param>
    /// <param name="summarizePosteriorVia">What is given of the posterior draws of a regression; classification takes only the mean.</param>
    /// <returns>A value per row.</returns>
    public double[] Predict(BartData data, int numThreads = 0, CancellationToken cancellationToken = default, bool verbose = false,
        SummarizePosteriorVia summarizePosteriorVia = SummarizePosteriorVia.Mean) =>
        Results(data, 1, verbose, cancellationToken, (table, to) => Native.bart_predict_via(model, table, (int)summarizePosteriorVia, Bart.Threads(numThreads), to));

    /// <summary>The class of every row: the positive one if its probability is above <paramref name="probRuleClass"/>.</summary>
    /// <param name="data">New data.</param>
    /// <param name="probRuleClass">Between 0 and 1 (R's <c>prob_rule_class</c>).</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="verbose">Whether to print to the standard error R's warning about columns and levels that the training data did not have.</param>
    /// <returns>The name of a class per row.</returns>
    public string[] PredictClass(BartData data, double probRuleClass = 0.5, int numThreads = 0, CancellationToken cancellationToken = default, bool verbose = false)
    {
        ClassLabels labels = RequireLabels();
        return ClassesOf(Predict(data, numThreads, cancellationToken, verbose), labels, probRuleClass);
    }

    private ClassLabels RequireLabels()
    {
        if (!IsClassification)
        {
            throw new InvalidOperationException("a regression model has no classes");
        }
        return Labels ?? throw new InvalidOperationException("the file of the model has no names of its classes: give them to Bart.BartMachineLoad()");
    }

    private static string[] ClassesOf(double[] p, ClassLabels labels, double probRuleClass) =>
        Array.ConvertAll(p, v => v > probRuleClass ? labels.Positive : labels.Negative);

    /// <summary>R's bart_predict_for_test_data() of a regression: the predictions of new data and their errors.</summary>
    /// <param name="newData">New data.</param>
    /// <param name="newY">Their response.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="verbose">Whether to print to the standard error R's warning about columns and levels that the training data did not have.</param>
    /// <param name="summarizePosteriorVia">What the predictions are of the posterior draws; the errors are those of these predictions.</param>
    /// <returns><see cref="TestPredictions.YHat"/> and <see cref="TestPredictions.RegressionErrors"/>.</returns>
    public TestPredictions BartPredictForTestData(BartData newData, IReadOnlyList<double> newY, int numThreads = 0, CancellationToken cancellationToken = default,
        bool verbose = false, SummarizePosteriorVia summarizePosteriorVia = SummarizePosteriorVia.Mean)
    {
        if (IsClassification)
        {
            throw new ArgumentException("the response of a classification model is a list of labels", nameof(newY));
        }
        double[] yHat = Predict(newData, numThreads, cancellationToken, verbose, summarizePosteriorVia);
        RegressionErrors errors = Bart.RegressionErrors(newY, yHat);
        return new TestPredictions(yHat, null, null, newY.Zip(yHat, (y, p) => y - p).ToArray(), errors, null);
    }

    /// <summary>R's bart_predict_for_test_data() of a classification: the predictions of new data and their errors.</summary>
    /// <param name="newData">New data.</param>
    /// <param name="newY">Their classes, by the names of <see cref="Labels"/>.</param>
    /// <param name="probRuleClass">The positive class is predicted where its probability is above this.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="verbose">Whether to print to the standard error R's warning about columns and levels that the training data did not have.</param>
    /// <returns><see cref="TestPredictions.YHatLabels"/>, <see cref="TestPredictions.PHat"/> and <see cref="TestPredictions.ClassificationErrors"/>.</returns>
    public TestPredictions BartPredictForTestData(BartData newData, IReadOnlyList<string> newY, double probRuleClass = 0.5, int numThreads = 0,
        CancellationToken cancellationToken = default, bool verbose = false)
    {
        ClassLabels labels = RequireLabels();
        CheckClasses(newY, [labels.Positive, labels.Negative]);
        double[] pHat = Predict(newData, numThreads, cancellationToken, verbose);
        return new TestPredictions(null, ClassesOf(pHat, labels, probRuleClass), pHat, null, null,
            Bart.ClassificationErrors(newY.Select(label => label == labels.Positive ? 1.0 : 0.0).ToArray(), pHat, probRuleClass));
    }

    internal static void CheckClasses(IReadOnlyList<string> newY, IReadOnlyList<string> classes)
    {
        ArgumentNullException.ThrowIfNull(newY);
        string[] others = newY.Where(label => !classes.Contains(label)).Distinct().ToArray();
        if (others.Length > 0)
        {
            throw new ArgumentException($"new_y has levels the model was not trained on: {string.Join(", ", others)}. Drop those rows.", nameof(newY));
        }
    }

    /// <summary>Every posterior draw at every row.</summary>
    /// <param name="data">New data.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="verbose">Whether to print to the standard error R's warning about columns and levels that the training data did not have.</param>
    /// <returns>An element per row of the data (first index) and draw (second index).</returns>
    public double[,] BartMachineGetPosterior(BartData data, int numThreads = 0, CancellationToken cancellationToken = default, bool verbose = false)
    {
        double[] results = Results(data, NumDraws, verbose, cancellationToken, (table, to) => Native.bart_posterior(model, table, Bart.Threads(numThreads), to));
        return Bart.Matrix(data.Rows, NumDraws, results);
    }

    /// <summary>Central intervals for the expected response (or the probability), which say how well the model knows it.</summary>
    /// <param name="data">New data.</param>
    /// <param name="confLevel">The probability of each interval.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="verbose">Whether to print to the standard error R's warning about columns and levels that the training data did not have.</param>
    /// <returns>An interval per row.</returns>
    public Intervals CalcCredibleIntervals(BartData data, double confLevel = 0.95, int numThreads = 0, CancellationToken cancellationToken = default, bool verbose = false) =>
        Ends(Results(data, 2, verbose, cancellationToken, (table, to) => Native.bart_credible_intervals(model, table, confLevel, Bart.Threads(numThreads), to)));

    /// <summary>Central intervals for a new response, with its noise. Regression only.</summary>
    /// <param name="data">New data.</param>
    /// <param name="confLevel">The probability of each interval.</param>
    /// <param name="numDrawsPerRow">0 for the exact quantiles of the posterior predictive distribution, else the number of simulated responses per row whose
    /// quantiles are taken.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="verbose">Whether to print to the standard error R's warning about columns and levels that the training data did not have.</param>
    /// <returns>An interval per row.</returns>
    public Intervals CalcPredictionIntervals(BartData data, double confLevel = 0.95, int numDrawsPerRow = 0, int numThreads = 0,
        CancellationToken cancellationToken = default, bool verbose = false) =>
        Ends(Results(data, 2, verbose, cancellationToken,
            (table, to) => Native.bart_prediction_intervals(model, table, confLevel, numDrawsPerRow, Bart.Threads(numThreads), to)));

    private static Intervals Ends(double[] ends) => new(ends[..(ends.Length / 2)], ends[(ends.Length / 2)..]);

    /// <summary>R's pd_plot(): the partial dependence of the response on a feature, the average prediction over the rows of the data when the feature
    /// has each of the values in all rows. For classification it is on the probit scale.</summary>
    /// <param name="data">The data to average over, such as the training data.</param>
    /// <param name="j">One of <see cref="FeatureNames"/>.</param>
    /// <param name="values">The values of the feature.</param>
    /// <param name="confLevel">The probability of the credible band in the figure.</param>
    /// <param name="plot">Whether the result has the figure.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <returns>The averages and the figure.</returns>
    public PartialDependence PdPlot(BartData data, string j, IReadOnlyList<double> values, double confLevel = 0.95, bool plot = true, int numThreads = 0,
        CancellationToken cancellationToken = default)
    {
        double[,] averages = Averages(data, j, values, numThreads, cancellationToken);
        double[] given = values.ToArray();
        return new PartialDependence(given, averages, plot ? Plots.PartialDependence(given, averages, j, IsClassification, confLevel) : null);
    }

    private double[,] Averages(BartData data, string j, IReadOnlyList<double> values, int numThreads, CancellationToken cancellationToken)
    {
        int at = FeatureNames.ToList().IndexOf(j);
        if (at < 0)
        {
            throw new ArgumentException($"the model has no feature \"{j}\"; it has {string.Join(", ", FeatureNames)}", nameof(j));
        }
        double[] given = values.ToArray();
        double[] results = ResultsOf(data, (long)given.Length * NumDraws, cancellationToken, (table, to) =>
        {
            fixed (double* v = given)
            {
                return Native.bart_partial_dependence(model, table, at, v, given.Length, Bart.Threads(numThreads), to);
            }
        });
        return Bart.Matrix(given.Length, NumDraws, results);
    }

    /// <summary>The draws of the error variance. Regression only.</summary>
    /// <returns>A value per draw.</returns>
    public double[] GetSigsqs()
    {
        double[] results = new double[NumDraws];
        fixed (double* to = results)
        {
            Native.Check(Native.bart_sigsqs(model, to));
        }
        return results;
    }

    /// <summary>The number of splits on every feature in every draw, or the number of trees that split on it (R's get_var_counts_over_chain()).</summary>
    /// <param name="type">Whether to count the splits on a feature or the trees that split on it.</param>
    /// <returns>A count per draw (first index) and feature (second index).</returns>
    public int[,] GetVarCountsOverChain(CountType type = CountType.Splits)
    {
        int[] results = new int[Bart.CheckedSize((long)NumDraws * FeatureNames.Count)];
        fixed (int* to = results)
        {
            Native.Check(Native.bart_inclusion_counts(model, (int)type, to));
        }
        return Bart.Matrix(NumDraws, FeatureNames.Count, results);
    }

    /// <summary>The share of every feature among all splits: a measure of how much the model uses it (R's get_var_props_over_chain()).</summary>
    /// <param name="type">Whether to count the splits on a feature or the trees that split on it.</param>
    /// <returns>A share per feature.</returns>
    public double[] GetVarPropsOverChain(CountType type = CountType.Splits)
    {
        double[] results = new double[FeatureNames.Count];
        fixed (double* to = results)
        {
            Native.Check(Native.bart_inclusion_shares(model, (int)type, to));
        }
        return results;
    }

    /// <summary>The posterior means of the split probabilities of the sparse prior (R's split_probs).</summary>
    /// <returns>A probability per feature.</returns>
    /// <exception cref="ArgumentException">If the model has none: it was built without <see cref="BartOptions.Sparse"/>, or loaded from a file, which does not
    /// keep them.</exception>
    public double[] SplitProbabilities()
    {
        double[] results = new double[FeatureNames.Count];
        fixed (double* to = results)
        {
            Native.Check(Native.bart_split_probabilities(model, to));
        }
        return results;
    }

    /// <summary>The concentration of the Dirichlet distribution of the split probabilities after every iteration of every chain, the burn-in included (R's
    /// split_concentrations).</summary>
    /// <returns>An element per iteration, from the start at 0 (first index), and chain (second index).</returns>
    /// <exception cref="ArgumentException">If the model has none, as for <see cref="SplitProbabilities"/>.</exception>
    public double[,] SplitConcentrations() => Record(to => Native.bart_split_concentrations(model, to));

    /// <summary>How many trees split on one feature below a split on another, over all draws.</summary>
    /// <returns>A count for features i &lt;= j at [i, j]; 0 below the diagonal.</returns>
    public int[,] InteractionCounts()
    {
        int p = FeatureNames.Count;
        int[] results = new int[Bart.CheckedSize((long)p * p)];
        fixed (int* to = results)
        {
            Native.Check(Native.bart_interaction_counts(model, to));
        }
        return Bart.Matrix(p, p, results);
    }

    /// <summary>How well the chains mixed.</summary>
    /// <returns>The diagnostics of sigma^2 or, for classification, of the number of leaves.</returns>
    public Convergence Convergence()
    {
        double* results = stackalloc double[3];
        Native.Check(Native.bart_convergence(model, results));
        return new Convergence(results[0], results[1], results[2]);
    }

    internal Native.ModelHandle Handle => model;

    /// <summary>R's <c>bart_machine_convergence_diagnostics()</c> and its <c>print()</c>. Without the training data f(x) is not checked; a model that
    /// was loaded has the kept draws only, as in R.
    /// R-hat above 1.01 is usual for BART: with 4 chains of the default length, the largest one was typically 1.3 to 1.8 in
    /// regressions on real data and 1.15 in binary classification. No value separates good fits from bad ones. Worry if the
    /// predictions, or their error out of sample, change from seed to seed; then use more chains or draws.</summary>
    /// <param name="training">The data the model was fitted to (a model does not keep them), to check f(x) at training rows; null not to.</param>
    /// <param name="options">The rows, thresholds and Geweke fractions; null for R's defaults.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <returns>The diagnostics and R's text.</returns>
    public ConvergenceDiagnostics BartMachineConvergenceDiagnostics(BartData? training = null, ConvergenceOptions? options = null, int numThreads = 0)
    {
        ObjectDisposedException.ThrowIf(model.IsClosed, this);
        int threads = Bart.Threads(numThreads);
        return BartMachine.ConvergenceDiagnostics.Of(training, options ?? new ConvergenceOptions(), (o, table, numRows, rows, results) =>
            Native.bart_convergence_diagnostics(model, table, numRows, rows, o.RhatThreshold, o.GewekeFrac1, o.GewekeFrac2, o.GewekeZThreshold, threads, results),
            (o, results, buffer, size) => Native.bart_convergence_text(results, o.MaxRowsShown, buffer, size));
    }

    /// <summary>The leaf that every row reaches in every tree of every posterior draw, by its position in the tree (the "node" column of
    /// <see cref="ExtractRawNodeData"/>), from 0 for the root.</summary>
    /// <param name="data">Rows with the model's columns.</param>
    /// <returns>The leaf of row i, draw g and tree m at [i, g, m].</returns>
    public int[,,] Leaves(BartData data)
    {
        ArgumentNullException.ThrowIfNull(data);
        ObjectDisposedException.ThrowIf(model.IsClosed, this);
        int n = data.Rows;
        int[] flat = new int[Bart.CheckedSize((long)n * NumDraws * NumTrees)];
        data.Use(table =>
        {
            fixed (int* to = flat)
            {
                Native.Check(Native.bart_leaves(model, table, to));
            }
        });
        int[,,] leaves = new int[n, NumDraws, NumTrees];
        for (int m = 0; m < NumTrees; m++)
        {
            for (int g = 0; g < NumDraws; g++)
            {
                for (int i = 0; i < n; i++)
                {
                    leaves[i, g, m] = flat[i + n * (g + NumDraws * m)];
                }
            }
        }
        return leaves;
    }

    /// <summary>R's <c>node_prediction_training_data_indices()</c>: whether a row of new data and a training row reach the same leaf of each tree of
    /// each draw. <see cref="Leaves"/> gives the same in far less memory.</summary>
    /// <param name="training">The data the model was fitted to.</param>
    /// <param name="newData">Other rows with the model's columns, or null for the training rows.</param>
    /// <returns>For row s of the new data, draw g, tree m and training row i, at [s, g, m, i], whether they share the leaf.</returns>
    public bool[,,,] NodePredictionTrainingDataIndices(BartData training, BartData? newData = null)
    {
        ArgumentNullException.ThrowIfNull(training);
        ObjectDisposedException.ThrowIf(model.IsClosed, this);
        int n = training.Rows, nStar = newData?.Rows ?? n, g = NumDraws, m = NumTrees;
        byte[] flat = new byte[Bart.CheckedSize((long)nStar * g * m * n)];
        training.Use(table =>
        {
            void Run(nint other)
            {
                fixed (byte* to = flat)
                {
                    Native.Check(Native.bart_same_leaf(model, table, other, to));
                }
            }
            if (newData == null)
            {
                Run(0);
            }
            else
            {
                newData.Use(other => Run(other.DangerousGetHandle()));
            }
        });
        bool[,,,] same = new bool[nStar, g, m, n];
        long at = 0;
        for (int i = 0; i < n; i++)
        {
            for (int t = 0; t < m; t++)
            {
                for (int d = 0; d < g; d++)
                {
                    for (int s = 0; s < nStar; s++)
                    {
                        same[s, d, t, i] = flat[at++] != 0;
                    }
                }
            }
        }
        return same;
    }

    /// <summary>R's <c>get_projection_weights()</c>: for each row of new data, the weight of each training row in its prediction, averaged over the
    /// draws (the sum over the trees of 1 / (number of trees x the training rows in the leaf) for the training rows in the leaf). With the response, R's
    /// <c>regression_kludge = TRUE</c>: the weights times the slope of the least-squares line of the predictions at the new data on the averages of the response
    /// with these weights (regression only).</summary>
    /// <param name="training">The data the model was fitted to.</param>
    /// <param name="y">Their response, to scale the weights by; null not to.</param>
    /// <param name="newData">Other rows with the model's columns, or null for the training rows.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <returns>A row per row of the new data and a column per training row.</returns>
    public double[,] GetProjectionWeights(BartData training, IReadOnlyList<double>? y = null, BartData? newData = null, int numThreads = 0)
    {
        ArgumentNullException.ThrowIfNull(training);
        int threads = Bart.Threads(numThreads);
        if (y == null)
        {
            return Weights(training, newData, (table, other, to) => Native.bart_projection_weights(model, table, other, threads, to));
        }
        if (y.Count != training.Rows)
        {
            throw new ArgumentException($"y has {y.Count} values, the training data {training.Rows} rows", nameof(y));
        }
        double[] response = y.ToArray();
        return Weights(training, newData, (table, other, to) =>
        {
            fixed (double* v = response)
            {
                return Native.bart_scaled_projection_weights(model, table, v, other, threads, to);
            }
        });
    }

    private delegate int WeightsCall(Native.TableHandle training, nint newData, double* result);

    private double[,] Weights(BartData training, BartData? newData, WeightsCall call)
    {
        ArgumentNullException.ThrowIfNull(training);
        ObjectDisposedException.ThrowIf(model.IsClosed, this);
        int n = training.Rows, nStar = newData?.Rows ?? n;
        double[] flat = new double[Bart.CheckedSize((long)nStar * n)];
        training.Use(table =>
        {
            void Run(nint other)
            {
                fixed (double* to = flat)
                {
                    Native.Check(call(table, other, to));
                }
            }
            if (newData == null)
            {
                Run(0);
            }
            else
            {
                newData.Use(other => Run(other.DangerousGetHandle()));
            }
        });
        return Bart.Matrix(nStar, n, flat);
    }

    /// <summary>R's <c>extract_raw_node_data()</c> of one posterior draw as a table: a row per node of every tree, the trees in their order and the nodes
    /// of a tree root first. The columns, one number per node (NaN for none): "tree", "node" (the position in the tree, 0 for the root), "depth",
    /// "is_leaf", "left" (the left daughter; the right one is next), "split_feature" (0-based, as <see cref="FeatureNames"/>), "split_value",
    /// "missing_right", "leaf_value" (on the scale of the trees), "num_records", "y_avg" (with <see cref="BartOptions.KeepLeafYAvg"/>),
    /// "posterior_mean" and "posterior_variance" of a leaf value (they need the training data, the mean also y_avg; NaN for a loaded model).
    /// Trees, nodes, daughters and features are numbered from 0, as every index of this package; "depth" counts from 0 at the root.</summary>
    /// <param name="training">The data the model was fitted to, or null (no numbers of records, no posterior moments).</param>
    /// <param name="g">The posterior draw, from 0 (R counts its <c>g</c> from 1).</param>
    /// <returns>The table.</returns>
    public NamedArrays ExtractRawNodeData(BartData? training, int g)
    {
        ObjectDisposedException.ThrowIf(model.IsClosed, this);
        NamedArrays? result = null;
        void Run(nint table)
        {
            nint results = 0;
            Native.Check(Native.bart_node_table(model, table, g, &results));
            result = new NamedArrays(results);
        }
        if (training == null)
        {
            Run(0);
        }
        else
        {
            training.Use(table => Run(table.DangerousGetHandle()));
        }
        return result!;
    }

    /// <summary>
    /// The text R's <c>summary()</c> and <c>print()</c> show for the model, line for line: the settings, the size of the training data, how long the build
    /// took, sigma^2, the largest split R-hat of f(x) at 50 training rows and, for a model of <c>Fit</c>, how well it fits its training data (for classification the confusion
    /// matrix). A model that was loaded does not keep its training data, so its text says so, as in R. <see cref="ToString"/> stays one line.
    /// </summary>
    /// <param name="labels">The names of the classes; null: those of <see cref="Labels"/>, else "1" and "0". Ignored for regression.</param>
    /// <param name="probRuleClass">The probability above which the confusion matrix predicts the positive class (R's <c>prob_rule_class</c>).</param>
    /// <param name="test">Rows that the model was not fitted to and their responses, for the held-out errors, as R's summary(new_data = , new_y = ); null: none.</param>
    /// <param name="numThreads">The most threads of the predictions of these rows; 0 for one per processor.</param>
    /// <returns>The text, ending in a newline.</returns>
    public string Summary(ClassLabels? labels = null, double probRuleClass = 0.5, HeldOutData? test = null, int numThreads = 0)
    {
        ClassLabels? names = IsClassification ? labels ?? Labels : null;
        string text = Native.TextOf((buffer, size) => Native.bart_summary(model, names?.Positive, names?.Negative, probRuleClass, buffer, size));
        return test == null ? text : HeldOut(test, text, names, probRuleClass, numThreads).Text;
    }

    private (NamedArrays Errors, string Text) HeldOut(HeldOutData test, string text, ClassLabels? names, double probRuleClass, int numThreads)
    {
        ClassLabels? given = IsClassification ? names ?? RequireLabels() : null;
        return test.Of(text, given == null ? null : [given.Negative, given.Positive],
            (table, y, _, results) => Native.bart_held_out_errors(model, table, y, probRuleClass, Bart.Threads(numThreads), results));
    }

    /// <summary>The list that R's <c>summary()</c> returns, unrounded.</summary>
    /// <param name="probRuleClass">Classification: the probability above which the positive class is predicted.</param>
    /// <param name="test">Rows that the model was not fitted to and their responses, for the held-out errors, as R's summary(new_data = , new_y = ); null: none.</param>
    /// <param name="numThreads">The most threads of the predictions of these rows; 0 for one per processor.</param>
    /// <returns>The numbers behind <see cref="Summary"/>.</returns>
    public SummaryValues SummaryValues(double probRuleClass = 0.5, HeldOutData? test = null, int numThreads = 0)
    {
        SummaryValues s = BartMachine.SummaryValues.Of(IsClassification ? "classification" : "regression",
            Take(result => Native.bart_summary_values(model, probRuleClass, result)));
        return test == null ? s : s with { Values = s.Values.With(HeldOut(test, Summary(null, probRuleClass), Labels, probRuleClass, numThreads).Errors) };
    }

    /// <summary>R's <c>generics::glance()</c>: the size, fit and convergence of the model in one row.</summary>
    /// <returns>The row.</returns>
    public Glance Glance() => SummaryValues().Glance();

    /// <summary>R's <c>generics::tidy()</c>: how much the trees use every feature, the most used first.</summary>
    /// <param name="type">Whether to count the splits on a feature or the trees that split on it.</param>
    /// <returns>A row per feature.</returns>
    public IReadOnlyList<FeatureUse> Tidy(CountType type = CountType.Splits)
    {
        double[] shares = GetVarPropsOverChain(type);
        int[,] counts = GetVarCountsOverChain(type);
        return FeatureNames.Select((name, j) => new FeatureUse(name, shares[j], Enumerable.Range(0, NumDraws).Sum(g => (long)counts[g, j])))
            .OrderByDescending(f => f.InclusionProportion).ToArray(); // stable: ties in the order of the features
    }

    private delegate int ResultsCall(nint* results);

    private static NamedArrays Take(ResultsCall call)
    {
        nint results = 0;
        Native.Check(call(&results));
        return new NamedArrays(results);
    }

    /// <summary>R's <c>check_assumption_homoskedasticity()</c>: tests whether the noise has the same variance everywhere. "breusch_pagan" sees a variance that
    /// changes linearly with the predictors, "white" one that changes with the mean, and "bart", a permutation test of a BART model of the squared residuals, one
    /// that depends on the predictors in any way. The result has R's plot, the residuals against the fitted values. If a test rejects,
    /// <see cref="ExtendedOptions.Heteroskedastic"/> may give better intervals. Only for a regression that was fitted in this program.</summary>
    /// <param name="training">The data the model was fitted to.</param>
    /// <param name="options">The tests and their settings; null for R's defaults.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <returns>The tests and the residuals.</returns>
    public AssumptionChecks CheckAssumptionHomoskedasticity(BartData training, HomoskedasticityOptions? options = null, int numThreads = 0,
        IProgress<double>? progress = null, CancellationToken cancellationToken = default)
    {
        ArgumentNullException.ThrowIfNull(training);
        ObjectDisposedException.ThrowIf(model.IsClosed, this);
        HomoskedasticityOptions o = options ?? new HomoskedasticityOptions();
        if (o.HeteroPlot is not ("yhats" or "ys"))
        {
            throw new ArgumentException($"HeteroPlot must be \"yhats\" or \"ys\", not \"{o.HeteroPlot}\"");
        }
        if (o.Residuals is not ("in_sample" or "out_of_fold"))
        {
            throw new ArgumentException($"Residuals must be \"in_sample\" or \"out_of_fold\", not \"{o.Residuals}\"");
        }
        if (o.KFolds < 2)
        {
            throw new ArgumentException("KFolds must be at least 2");
        }
        int folds = o.Residuals == "out_of_fold" ? o.KFolds : 0;
        int[]? tests = AssumptionChecks.Codes(o.Tests);
        nint results = 0;
        training.Use(table =>
        {
            var run = new Native.Run(progress, cancellationToken);
            run.Make(user =>
            {
                nint r = 0;
                int seed = o.Seed ?? 0;
                fixed (int* t = tests)
                {
                    int status = Native.bart_check_homoskedasticity(model, table, t, tests?.Length ?? 0, folds, o.NumPermutations, o.NumTrees,
                        o.Seed == null ? null : &seed, Bart.Threads(numThreads), run.Progress, user, &r);
                    results = r;
                    return status;
                }
            });
        });
        AssumptionChecks checks = AssumptionChecks.Of(new NamedArrays(results));
        if (!o.Plot)
        {
            return checks;
        }
        bool fitted = o.HeteroPlot == "yhats"; // the response is the sum of the fitted values and the residuals
        double[] x = fitted ? checks.Fitted! : checks.Fitted!.Zip(checks.Residuals, (a, b) => a + b).ToArray();
        return checks with { Figure = Plots.CheckAssumptionHomoskedasticity(x, checks.Residuals, fitted) };
    }

    /// <summary>R's <c>check_assumption_independence()</c>: tests whether the noise of different rows is independent, along an order of the rows, groups of them
    /// or their places. If a test rejects: for groups, fit with <see cref="ExtendedOptions.RandomIntercepts"/>; for an order or places, add them to the predictors.
    /// Only for a regression that was fitted in this program.</summary>
    /// <param name="options">The structures, the tests and their settings.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <returns>The tests and the residuals.</returns>
    public AssumptionChecks CheckAssumptionIndependence(IndependenceOptions options, int numThreads = 0, IProgress<double>? progress = null,
        CancellationToken cancellationToken = default)
    {
        ArgumentNullException.ThrowIfNull(options);
        ObjectDisposedException.ThrowIf(model.IsClosed, this);
        int n = NumRows; // 0 for a loaded model, which the engine refuses with its reason
        void SameRows(string what, int? length)
        {
            if (n > 0 && length is int given && given != n)
            {
                throw new ArgumentException($"{what} must have a value per training row, {n}, not {given}");
            }
        }
        SameRows("Order", options.Order?.Count);
        SameRows("Groups", options.Groups?.Count);
        SameRows("Coordinates", options.Coordinates?.GetLength(0));
        int[]? tests = AssumptionChecks.Codes(options.Tests);
        double[]? order = options.Order?.ToArray(), coordinates = options.FlatCoordinates();
        int[]? groups = options.GroupCodes();
        nint results = 0;
        var run = new Native.Run(progress, cancellationToken);
        run.Make(user =>
        {
            nint r = 0;
            int seed = options.Seed ?? 0;
            fixed (int* t = tests, g = groups)
            fixed (double* o = order, at = coordinates)
            {
                int status = Native.bart_check_independence(model, o, g, at, options.Coordinates?.GetLength(1) ?? 0, t, tests?.Length ?? 0, options.MaxLag,
                    options.KNeighbors, options.NumPermutations, options.BartPermutations, options.NumTrees, options.Seed == null ? null : &seed,
                    Bart.Threads(numThreads), run.Progress, user, &r);
                results = r;
                return status;
            }
        });
        return AssumptionChecks.Of(new NamedArrays(results));
    }

    /// <summary>R's <c>check_assumption_error_normality()</c>: the Shapiro-Wilk test of the residuals and the t-test of their mean being zero, with R's plot, the
    /// normal QQ plot of the residuals. Only for a regression that was fitted in this program.</summary>
    /// <param name="plot">Whether the result has the figure.</param>
    /// <returns>The tests, the residuals and the figure.</returns>
    public AssumptionChecks CheckAssumptionErrorNormality(bool plot = true)
    {
        AssumptionChecks checks = AssumptionChecks.Of(Take(result => Native.bart_check_error_normality(model, result)));
        return plot ? checks with { Figure = Plots.CheckAssumptionErrorNormality(checks.Residuals) } : checks;
    }

    /// <summary>The number of rows of the training data of a model of <c>Fit</c>; 0 for a model that was loaded.</summary>
    public int NumRows => Native.bart_num_rows(model);

    /// <summary>The depth of the deepest leaf of every tree.</summary>
    /// <returns>A depth per draw (first index) and tree (second index).</returns>
    public int[,] TreeDepths() => Shapes(true);

    /// <summary>The number of nodes of every tree.</summary>
    /// <returns>A number per draw (first index) and tree (second index).</returns>
    public int[,] TreeNumNodes() => Shapes(false);

    private int[,] Shapes(bool depths)
    {
        int[] results = new int[Bart.CheckedSize((long)NumDraws * NumTrees)];
        fixed (int* to = results)
        {
            Native.Check(Native.bart_tree_shapes(model, depths ? to : null, depths ? null : to));
        }
        return Bart.Matrix(NumDraws, NumTrees, results);
    }

    /// <summary>
    /// The number of iterations of each chain, the burn-in included, or 0 if the model does not have the record of its sampler: it has it only in the program
    /// that built it, not after <see cref="Bart.BartMachineLoad"/>.
    /// </summary>
    public int NumIterations => Native.bart_num_iterations(model);

    /// <summary>The number of chains.</summary>
    public int NumChains => Native.bart_num_chains(model);

    /// <summary>The number of iterations of each chain that were thrown away.</summary>
    public int NumBurnIn => Native.bart_num_burn_in(model);

    /// <summary>sigma^2 after every iteration of every chain, the burn-in included. Regression only, and only with the record of the sampler.</summary>
    /// <returns>An element per iteration, from the start at 0 (first index), and chain (second index).</returns>
    public double[,] SigsqRecord() => Record(to => Native.bart_sigsq_record(model, to));

    /// <summary>The share of the trees whose proposal was accepted in every iteration of every chain. Only with the record of the sampler.</summary>
    /// <returns>An element per iteration, from the start at 0, where it is 0 (first index), and chain (second index).</returns>
    public double[,] AcceptanceRecord() => Record(to => Native.bart_acceptance_record(model, to));

    private delegate int RecordCall(double* result);

    private double[,] Record(RecordCall call)
    {
        int rows = NumIterations + 1, columns = NumChains;
        double[] results = new double[Bart.CheckedSize((long)rows * columns)];
        fixed (double* to = results)
        {
            Native.Check(call(to));
        }
        return Bart.Matrix(rows, columns, results);
    }

    /// <summary>Frees the model's memory, after the calls that still use it.</summary>
    public void Dispose() => model.Dispose();

    /// <summary>The kind and size of the model.</summary>
    /// <returns>A short description.</returns>
    public override string ToString() =>
        $"BartModel[{(IsClassification ? "classification" : "regression")}, {NumTrees} trees, {NumDraws} draws, {FeatureNames.Count} features]";
}
