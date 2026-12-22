using System.Runtime.InteropServices;

namespace BartMachine;

/// <summary>How a <see cref="MulticlassModel"/> models the classes.</summary>
public enum MulticlassMethod
{
    /// <summary>K - 1 sequential binary probit models.</summary>
    Sequential = 0,

    /// <summary>The multinomial probit with independent utilities (R's default).</summary>
    ProbitIndependent = 1,

    /// <summary>The multinomial probit with correlated utilities and their covariance.</summary>
    Probit = 2,
}

/// <summary>The settings of a <see cref="MulticlassModel"/> besides those of its fits (<see cref="BartOptions"/>). The defaults are the engine's.</summary>
public sealed unsafe record MulticlassOptions
{
    private Native.MulticlassOptions o;

    /// <summary>The engine's defaults.</summary>
    public MulticlassOptions()
    {
        fixed (Native.MulticlassOptions* to = &o)
        {
            Native.bart_multiclass_options_default(to, (nuint)sizeof(Native.MulticlassOptions));
        }
    }

    /// <summary>The method.</summary>
    public MulticlassMethod Method { get => (MulticlassMethod)o.Method; init => o.Method = (int)value; }

    /// <summary>Sequential: the classes in the order of the binary models (all, or all but the last); null: sorted.</summary>
    public IReadOnlyList<string>? ClassOrder { get; init; }

    /// <summary>Probit: the class whose utility is 0; null: the last.</summary>
    public string? ReferenceClass { get; init; }

    /// <summary>Probit: the prior variance of the covariance's parameters.</summary>
    public double GammaVariance { get => o.GammaVariance; init => o.GammaVariance = value; }

    /// <summary>Probit: the degrees of freedom of the prior of the covariance; NaN for the engine's.</summary>
    public double PhiDf { get => o.PhiDf; init => o.PhiDf = value; }

    /// <summary>Probit: the scale of the prior of the covariance; NaN for the engine's.</summary>
    public double PhiScale { get => o.PhiScale; init => o.PhiScale = value; }

    /// <summary>Probit: the normal vectors of the simulated probabilities of predictions.</summary>
    public int NumMc { get => o.NumMc; init => o.NumMc = value; }

    internal delegate void Use(Native.MulticlassOptions* options);

    /// <summary>Makes the struct for a call with these classes, in the order of their codes.</summary>
    internal void ForCall(string[] classes, Use use)
    {
        int Code(string label) => Array.IndexOf(classes, label) is int at and >= 0 ? at
            : throw new ArgumentException($"\"{label}\" is not a class of the response");
        Native.MulticlassOptions options = o;
        int[] order = ClassOrder?.Select(Code).Append(0).ToArray() ?? [0];
        if (ReferenceClass != null)
        {
            options.ReferenceClass = Code(ReferenceClass);
        }
        fixed (int* first = order)
        {
            options.ClassOrder = ClassOrder == null ? null : first;
            options.NumClassOrder = ClassOrder?.Count ?? 0;
            use(&options);
        }
    }
}

/// <summary>
/// A model of three or more classes, as R's bartMachine() with a factor of more than two levels: K - 1 sequential binary probit models, the multinomial probit
/// with independent utilities (R's default), or with correlated utilities. The file holds the class labels, so a loaded model has them. Several threads can use
/// it at once; <see cref="Dispose"/> frees its memory.
/// </summary>
public sealed unsafe class MulticlassModel : ISavedModel
{
    private readonly Native.MulticlassHandle model;
    private readonly string[] labels;

    private MulticlassModel(nint handle)
    {
        model = new Native.MulticlassHandle(handle);
        Kind = (ModelKind)Native.bart_multiclass_kind(model);
        Method = (MulticlassMethod)Native.bart_multiclass_method(model);
        labels = new string[Native.bart_multiclass_num_classes(model)];
        for (int k = 0; k < labels.Length; k++)
        {
            labels[k] = Native.Text(Native.bart_multiclass_class_label(model, k))!;
        }
        NumDraws = Native.bart_multiclass_num_samples(model);
        NumTrees = Native.bart_multiclass_num_trees(model);
        int[] order = new int[labels.Length];
        int n;
        fixed (int* to = order)
        {
            n = Native.bart_multiclass_class_order(model, to);
        }
        ClassOrder = order.Take(n).Select(k => labels[k]).ToArray();
        int reference = Native.bart_multiclass_reference_class(model);
        ReferenceClass = reference < 0 ? null : labels[reference];
        string[] features = new string[Native.bart_multiclass_num_features(model)];
        for (int j = 0; j < features.Length; j++)
        {
            features[j] = Native.Text(Native.bart_multiclass_feature_name(model, j))!;
        }
        FeatureNames = features;
        TrainingColumn[] columns = new TrainingColumn[Native.bart_multiclass_num_columns(model)];
        for (int j = 0; j < columns.Length; j++)
        {
            string[] levels = new string[Native.bart_multiclass_column_num_levels(model, j)];
            for (int l = 0; l < levels.Length; l++)
            {
                levels[l] = Native.Text(Native.bart_multiclass_column_level(model, j, l))!;
            }
            columns[j] = new TrainingColumn(Native.Text(Native.bart_multiclass_column_name(model, j))!, levels);
        }
        TrainingColumns = columns;
    }

    /// <summary>Which kind of model it is: one of the kinds Multiclass....</summary>
    public ModelKind Kind { get; }

    /// <summary>The method.</summary>
    public MulticlassMethod Method { get; }

    /// <summary>The classes, in the order of the columns of the probabilities (sorted).</summary>
    public IReadOnlyList<string> ClassLabels => labels;

    /// <summary>The number of posterior draws.</summary>
    public int NumDraws { get; }

    /// <summary>The number of trees of every forest.</summary>
    public int NumTrees { get; }

    /// <summary>The class of every forest and then the last class: sequential, the order of the binary models; probit, the classes of the utilities and
    /// then the reference class.</summary>
    public IReadOnlyList<string> ClassOrder { get; }

    /// <summary>Probit: the class whose utility is 0; null for the other methods.</summary>
    public string? ReferenceClass { get; }

    /// <summary>The features that the trees split on.</summary>
    public IReadOnlyList<string> FeatureNames { get; }

    /// <summary>The columns of the data that the model was built with, which new data need too.</summary>
    public IReadOnlyList<TrainingColumn> TrainingColumns { get; }

    /// <summary>Builds a model.</summary>
    /// <param name="data">The predictors.</param>
    /// <param name="response"><see cref="Response.Classes(IEnumerable{string}, string?)"/> of three or more classes.</param>
    /// <param name="options">The settings of the fits; null for the defaults.</param>
    /// <param name="multiclassOptions">The method and its settings; null for the defaults.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <returns>The model.</returns>
    public static MulticlassModel Fit(BartData data, Response response, BartOptions? options = null, MulticlassOptions? multiclassOptions = null,
        int numThreads = 0, IProgress<double>? progress = null, CancellationToken cancellationToken = default)
    {
        ArgumentNullException.ThrowIfNull(data);
        ArgumentNullException.ThrowIfNull(response);
        string[] classes = response.ManyClasses ?? throw new ArgumentException("a multiclass model needs three or more classes; use BartModel.Fit() for two");
        if (response.Count != data.Rows)
        {
            throw new ArgumentException($"the response has {response.Count} values, the data {data.Rows} rows");
        }
        int[] y = Array.ConvertAll(response.Values, v => (int)v);
        nint handle = 0;
        nint[] texts = new nint[classes.Length];
        try
        {
            for (int k = 0; k < classes.Length; k++)
            {
                texts[k] = Marshal.StringToCoTaskMemUTF8(classes[k]);
            }
            data.Use(table => (options ?? new BartOptions()).ForCall(data, false, o => (multiclassOptions ?? new MulticlassOptions()).ForCall(classes, m =>
            {
                var run = new Native.Run(progress, cancellationToken);
                run.Make(user =>
                {
                    nint result;
                    fixed (int* codes = y)
                    fixed (nint* names = texts)
                    {
                        int status = Native.bart_fit_multiclass(table, codes, (byte**)names, classes.Length, o, m, Bart.Threads(numThreads), run.Progress, user,
                            &result);
                        handle = result;
                        return status;
                    }
                });
            })));
        }
        finally
        {
            Array.ForEach(texts, Marshal.FreeCoTaskMem);
        }
        return new MulticlassModel(handle);
    }

    /// <summary>Reads a multiclass model that this or any other package of bartMachine's engine, or R's bart_machine_save(), saved.</summary>
    /// <param name="path">The file.</param>
    /// <returns>The model.</returns>
    public static MulticlassModel Load(string path) => FromBytes(File.ReadAllBytes(path));

    /// <summary>Reads a model from the bytes that <see cref="ToBytes"/> gives.</summary>
    /// <param name="bytes">The content of a model file.</param>
    /// <returns>The model.</returns>
    public static MulticlassModel FromBytes(ReadOnlySpan<byte> bytes)
    {
        nint handle;
        byte none = 0;
        fixed (byte* buffer = bytes)
        {
            Native.Check(Native.bart_multiclass_deserialize(buffer == null ? &none : buffer, (nuint)bytes.Length, &handle));
        }
        return new MulticlassModel(handle);
    }

    /// <summary>Saves the model (version 3 of the model file, with the class labels), which the packages of every language and R read.</summary>
    /// <param name="path">The file.</param>
    public void Save(string path) => File.WriteAllBytes(path, ToBytes());

    /// <summary>The content of the file that <see cref="Save"/> writes.</summary>
    /// <returns>The bytes.</returns>
    public byte[] ToBytes()
    {
        nuint size = 0;
        Native.Check(Native.bart_multiclass_serialize(model, null, &size));
        byte[] bytes = new byte[size];
        fixed (byte* buffer = bytes)
        {
            Native.Check(Native.bart_multiclass_serialize(model, buffer, &size));
        }
        return bytes;
    }

    private delegate int Call(Native.TableHandle table, double* result);

    private double[] Results(BartData data, long size, CancellationToken cancellationToken, Call call)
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

    /// <summary>The posterior mean probability of every class at every row.</summary>
    /// <param name="data">New data.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <returns>An element per row (first index) and class (second index, as <see cref="ClassLabels"/>).</returns>
    public double[,] Probabilities(BartData data, int numThreads = 0, CancellationToken cancellationToken = default)
    {
        ArgumentNullException.ThrowIfNull(data);
        double[] mean = Results(data, (long)data.Rows * labels.Length, cancellationToken,
            (table, to) => Native.bart_multiclass_probabilities(model, table, Bart.Threads(numThreads), to, null));
        return Bart.Matrix(data.Rows, labels.Length, mean);
    }

    /// <summary>Every posterior draw of the probability of every class.</summary>
    /// <param name="data">New data.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <returns>An element per row (first index), draw (second index) and class (third index).</returns>
    public double[,,] ProbabilityDraws(BartData data, int numThreads = 0, CancellationToken cancellationToken = default)
    {
        ArgumentNullException.ThrowIfNull(data);
        int n = data.Rows, s = NumDraws, k = labels.Length;
        double[] draws = Results(data, (long)n * s * k, cancellationToken,
            (table, to) => Native.bart_multiclass_probabilities(model, table, Bart.Threads(numThreads), null, to));
        double[,,] out3 = new double[n, s, k];
        for (int c = 0; c < k; c++)
        {
            for (int g = 0; g < s; g++)
            {
                for (int i = 0; i < n; i++)
                {
                    out3[i, g, c] = draws[i + n * (g + s * c)];
                }
            }
        }
        return out3;
    }

    /// <summary>Central intervals of the probability of every class.</summary>
    /// <param name="data">New data.</param>
    /// <param name="confLevel">The probability of each interval.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <returns>By class, an interval per row.</returns>
    public IReadOnlyDictionary<string, Intervals> CredibleIntervals(BartData data, double confLevel = 0.95, int numThreads = 0,
        CancellationToken cancellationToken = default)
    {
        ArgumentNullException.ThrowIfNull(data);
        int n = data.Rows;
        double[] ends = Results(data, 2L * n * labels.Length, cancellationToken,
            (table, to) => Native.bart_multiclass_credible_intervals(model, table, confLevel, Bart.Threads(numThreads), to));
        return labels.Select((label, k) => (label, new Intervals(ends[(2 * n * k)..(2 * n * k + n)], ends[(2 * n * k + n)..(2 * n * (k + 1))])))
            .ToDictionary(p => p.label, p => p.Item2);
    }

    /// <summary>The most probable class of every row.</summary>
    /// <param name="data">New data.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <returns>A class per row.</returns>
    public string[] Classify(BartData data, int numThreads = 0, CancellationToken cancellationToken = default)
    {
        double[,] p = Probabilities(data, numThreads, cancellationToken);
        return Enumerable.Range(0, p.GetLength(0))
            .Select(i => labels[Enumerable.Range(0, labels.Length).Aggregate((best, k) => p[i, k] > p[i, best] ? k : best)]).ToArray();
    }

    /// <summary>The text R's <c>summary()</c> and <c>print()</c> show for the model, line for line: the method, the order of the classes or the reference
    /// class and the mean covariance of the utilities, the size of the training data, how long the build took and the in-sample confusion matrix. A model
    /// that was loaded does not keep its training data, so its text says so, as in R. <see cref="ToString"/> stays one line.</summary>
    /// <returns>The text, ending in a newline.</returns>
    public string Summary()
    {
        nuint size = 0;
        Native.Check(Native.bart_multiclass_summary(model, null, &size));
        byte[] text = new byte[size];
        fixed (byte* to = &MemoryMarshal.GetArrayDataReference(text))
        {
            Native.Check(Native.bart_multiclass_summary(model, to, &size));
        }
        return System.Text.Encoding.UTF8.GetString(text, 0, text.Length - 1);
    }

    /// <summary>What fitting gives (none after loading): "p_hat_train" (n x K), "counts" (K x K, actual by predicted), "misclassified", "brier",
    /// "log_loss" of the in-sample probabilities, "num_leaves_1", ... per forest and, for the probit, "sigma22".</summary>
    /// <returns>The results.</returns>
    public NamedArrays FitResults()
    {
        nint result = 0;
        Native.Check(Native.bart_multiclass_fit_results(model, &result));
        return new NamedArrays(result);
    }

    /// <summary>Probit: the covariance of the utilities of every kept draw, in the order of <see cref="ClassOrder"/>.</summary>
    /// <returns>An element per row, column (K - 1 each) and draw.</returns>
    /// <exception cref="InvalidOperationException">For the other methods, which have none.</exception>
    public double[,,] Covariances()
    {
        if (Method != MulticlassMethod.Probit)
        {
            throw new InvalidOperationException($"a model of the method {Method} has no covariances; only the probit has"); // the engine gives none
        }
        int d = labels.Length - 1;
        double[] all = new double[d * d * NumDraws];
        fixed (double* to = all)
        {
            Native.Check(Native.bart_multiclass_covariances(model, to));
        }
        double[,,] out3 = new double[d, d, NumDraws];
        for (int s = 0; s < NumDraws; s++)
        {
            for (int j = 0; j < d; j++)
            {
                for (int i = 0; i < d; i++)
                {
                    out3[i, j, s] = all[i + d * (j + d * s)];
                }
            }
        }
        return out3;
    }

    /// <summary>The errors of probabilities for the classes: "counts" (K x K, actual by predicted), "misclassified", "brier", "log_loss".</summary>
    /// <param name="y">The class of every row.</param>
    /// <param name="probabilities">An element per row and class, as <see cref="Probabilities"/> gives.</param>
    /// <param name="classLabels">The classes of the columns.</param>
    /// <returns>The results.</returns>
    public static NamedArrays Errors(IReadOnlyList<string> y, double[,] probabilities, IReadOnlyList<string> classLabels)
    {
        ArgumentNullException.ThrowIfNull(probabilities);
        if (y.Count != probabilities.GetLength(0) || classLabels.Count != probabilities.GetLength(1))
        {
            throw new ArgumentException("the probabilities must have a row per class given and a column per class label");
        }
        int[] codes = y.Select(v => classLabels.ToList().IndexOf(v) is int at and >= 0 ? at
            : throw new ArgumentException($"\"{v}\" is not one of the classes")).Append(0).ToArray();
        double[] prob = Bart.ColumnMajor(probabilities).Append(0).ToArray();
        nint result = 0;
        fixed (int* c = codes)
        fixed (double* p = prob)
        {
            Native.Check(Native.bart_multiclass_errors(c, p, y.Count, classLabels.Count, &result));
        }
        return new NamedArrays(result);
    }

    /// <summary>Frees the model's memory, after the calls that still use it.</summary>
    public void Dispose() => model.Dispose();

    /// <summary>The kind, the classes and the size.</summary>
    /// <returns>A short description.</returns>
    public override string ToString() =>
        $"MulticlassModel[{Bart.KindName(Kind)}, classes {string.Join(", ", labels)}, {NumTrees} trees, {NumDraws} draws]";
}
