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
    private readonly Native.ModelHandle model;

    private BartModel(nint handle, ClassLabels? labels)
    {
        model = new Native.ModelHandle(handle);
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

    /// <summary>The names of the classes, or null for regression or a model that was loaded without them.</summary>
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

    /// <summary>Builds a model.</summary>
    /// <param name="data">The predictors.</param>
    /// <param name="response">What to predict, one value per row: an array of numbers, or <see cref="Response.Classes(IEnumerable{string}, string?)"/>.</param>
    /// <param name="options">The settings; null for the defaults.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <returns>The model.</returns>
    public static BartModel Fit(BartData data, Response response, BartOptions? options = null, int numThreads = 0, IProgress<double>? progress = null,
        CancellationToken cancellationToken = default)
    {
        ArgumentNullException.ThrowIfNull(response);
        if (response.ManyClasses != null)
        {
            throw new ArgumentException($"the response has {response.ManyClasses.Length} classes: use MulticlassModel.Fit() or Bart.Fit()");
        }
        nint handle = 0;
        Bart.Call(data, response, options, progress, cancellationToken, (table, y, o, run) => run.Make(user =>
        {
            nint result;
            int status = Native.bart_fit(table, y, o, Bart.Threads(numThreads), run.Progress, user, &result);
            handle = result;
            return status;
        }));
        return new BartModel(handle, response.Labels);
    }

    /// <summary>Builds a model on a thread of its own.</summary>
    /// <param name="data">The predictors.</param>
    /// <param name="response">What to predict, one value per row.</param>
    /// <param name="options">The settings; null for the defaults.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <returns>The model.</returns>
    public static Task<BartModel> FitAsync(BartData data, Response response, BartOptions? options = null, int numThreads = 0,
        IProgress<double>? progress = null, CancellationToken cancellationToken = default) =>
        Task.Factory.StartNew(() => Fit(data, response, options, numThreads, progress, cancellationToken), cancellationToken,
            TaskCreationOptions.LongRunning | TaskCreationOptions.DenyChildAttach, TaskScheduler.Default);

    /// <summary>Reads a model that this or any other package of bartMachine's engine saved.</summary>
    /// <param name="path">The file.</param>
    /// <param name="labels">The names of the classes of a classification model, which the file does not hold.</param>
    /// <returns>The model.</returns>
    public static BartModel Load(string path, ClassLabels? labels = null) => FromBytes(File.ReadAllBytes(path), labels);

    /// <summary>Reads a model from the bytes that <see cref="ToBytes()"/> gives.</summary>
    /// <param name="bytes">The content of a file of a model.</param>
    /// <param name="labels">The names of the classes of a classification model, which the bytes do not hold.</param>
    /// <returns>The model.</returns>
    public static BartModel FromBytes(ReadOnlySpan<byte> bytes, ClassLabels? labels = null)
    {
        nint handle;
        byte none = 0;
        fixed (byte* buffer = bytes)
        {
            Native.Check(Native.bart_deserialize(buffer == null ? &none : buffer, (nuint)bytes.Length, &handle));
        }
        var loaded = new BartModel(handle, labels);
        if (labels != null && !loaded.IsClassification)
        {
            loaded.Dispose();
            throw new ArgumentException("a regression model has no classes", nameof(labels));
        }
        return loaded;
    }

    /// <summary>Which kind of model it is: <see cref="ModelKind.Regression"/> or <see cref="ModelKind.Classification"/>.</summary>
    public ModelKind Kind => IsClassification ? ModelKind.Classification : ModelKind.Regression;

    /// <summary>
    /// Saves the model in a file that the packages for all languages read: version 2 of the model file. It does not hold the training data, nor the names of the classes of a classification
    /// model: keep <see cref="Labels"/> yourself and give them to <see cref="Load"/>.
    /// </summary>
    /// <param name="path">The file.</param>
    public void Save(string path) => File.WriteAllBytes(path, ToBytes());

    /// <summary>Saves the model in a given version of the model file: 2 (the default, compact trees) or 1 (the layout of bartMachine 2.2, for programs that
    /// read only that). Every version of the engine reads both.</summary>
    /// <param name="path">The file.</param>
    /// <param name="version">1 or 2.</param>
    public void Save(string path, int version) => File.WriteAllBytes(path, ToBytes(version));

    /// <summary>The content of the file that <see cref="Save(string)"/> writes.</summary>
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

    /// <summary>The content of the file that <see cref="Save(string, int)"/> writes.</summary>
    /// <param name="version">1 or 2.</param>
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

    private double[] Results(BartData data, long perRow, CancellationToken cancellationToken, Call call)
    {
        ArgumentNullException.ThrowIfNull(data);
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

    /// <summary>The posterior mean at every row.</summary>
    /// <param name="data">New data.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <returns>A value per row.</returns>
    public double[] Predict(BartData data, int numThreads = 0, CancellationToken cancellationToken = default) =>
        Results(data, 1, cancellationToken, (table, to) => Native.bart_predict(model, table, Bart.Threads(numThreads), to));

    /// <summary>The class of every row: the positive one if its probability is above <paramref name="probRule"/>.</summary>
    /// <param name="data">New data.</param>
    /// <param name="probRule">Between 0 and 1 (R's <c>prob_rule_class</c>).</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <returns>The name of a class per row.</returns>
    public string[] Classify(BartData data, double probRule = 0.5, int numThreads = 0, CancellationToken cancellationToken = default)
    {
        if (!IsClassification)
        {
            throw new InvalidOperationException("a regression model has no classes");
        }
        ClassLabels labels = Labels ?? throw new InvalidOperationException("the file of a model does not hold the names of its classes: give them to Load()");
        return Array.ConvertAll(Predict(data, numThreads, cancellationToken), p => p > probRule ? labels.Positive : labels.Negative);
    }

    /// <summary>Every posterior draw at every row.</summary>
    /// <param name="data">New data.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <returns>An element per row of the data (first index) and draw (second index).</returns>
    public double[,] Posterior(BartData data, int numThreads = 0, CancellationToken cancellationToken = default)
    {
        double[] results = Results(data, NumDraws, cancellationToken, (table, to) => Native.bart_posterior(model, table, Bart.Threads(numThreads), to));
        return Bart.Matrix(data.Rows, NumDraws, results);
    }

    /// <summary>Central intervals for the expected response (or the probability), which say how well the model knows it.</summary>
    /// <param name="data">New data.</param>
    /// <param name="confLevel">The probability of each interval.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <returns>An interval per row.</returns>
    public Intervals CredibleIntervals(BartData data, double confLevel = 0.95, int numThreads = 0, CancellationToken cancellationToken = default) =>
        Ends(Results(data, 2, cancellationToken, (table, to) => Native.bart_credible_intervals(model, table, confLevel, Bart.Threads(numThreads), to)));

    /// <summary>Central intervals for a new response, with its noise. Regression only.</summary>
    /// <param name="data">New data.</param>
    /// <param name="confLevel">The probability of each interval.</param>
    /// <param name="numDrawsPerRow">0 for the exact quantiles of the posterior predictive distribution, else the number of simulated responses per row whose
    /// quantiles are taken.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <returns>An interval per row.</returns>
    public Intervals PredictionIntervals(BartData data, double confLevel = 0.95, int numDrawsPerRow = 0, int numThreads = 0,
        CancellationToken cancellationToken = default) =>
        Ends(Results(data, 2, cancellationToken,
            (table, to) => Native.bart_prediction_intervals(model, table, confLevel, numDrawsPerRow, Bart.Threads(numThreads), to)));

    private static Intervals Ends(double[] ends) => new(ends[..(ends.Length / 2)], ends[(ends.Length / 2)..]);

    /// <summary>
    /// Partial dependence: the average prediction over the rows of the data when a feature has each of the values in all rows. For classification it is on the
    /// probit scale. The average over the draws is the usual curve.
    /// </summary>
    /// <param name="data">The data to average over, such as the training data.</param>
    /// <param name="feature">One of <see cref="FeatureNames"/>.</param>
    /// <param name="values">The values.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <returns>An element per value (first index) and draw (second index).</returns>
    public double[,] PartialDependence(BartData data, string feature, IReadOnlyList<double> values, int numThreads = 0,
        CancellationToken cancellationToken = default)
    {
        int at = FeatureNames.ToList().IndexOf(feature);
        if (at < 0)
        {
            throw new ArgumentException($"the model has no feature \"{feature}\"; it has {string.Join(", ", FeatureNames)}", nameof(feature));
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
    public double[] Sigsqs()
    {
        double[] results = new double[NumDraws];
        fixed (double* to = results)
        {
            Native.Check(Native.bart_sigsqs(model, to));
        }
        return results;
    }

    /// <summary>The number of splits on every feature in every draw.</summary>
    /// <returns>A count per draw (first index) and feature (second index).</returns>
    public int[,] SplitCounts()
    {
        int[] results = new int[Bart.CheckedSize((long)NumDraws * FeatureNames.Count)];
        fixed (int* to = results)
        {
            Native.Check(Native.bart_split_counts(model, to));
        }
        return Bart.Matrix(NumDraws, FeatureNames.Count, results);
    }

    /// <summary>The share of every feature among all splits: a measure of how much the model uses it.</summary>
    /// <returns>A share per feature.</returns>
    public double[] InclusionProportions()
    {
        int[,] counts = SplitCounts();
        double total = counts.Cast<int>().Sum(c => (double)c);
        double[] share = new double[FeatureNames.Count];
        for (int j = 0; j < share.Length; j++)
        {
            for (int g = 0; g < NumDraws; g++)
            {
                share[j] += counts[g, j];
            }
            share[j] /= total;
        }
        return share;
    }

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
    /// was loaded has the kept draws only, as in R.</summary>
    /// <param name="training">The data the model was fitted to (a model does not keep them), to check f(x) at training rows; null not to.</param>
    /// <param name="options">The rows, thresholds and Geweke fractions; null for R's defaults.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <returns>The diagnostics and R's text.</returns>
    public ConvergenceDiagnostics ConvergenceDiagnostics(BartData? training = null, ConvergenceOptions? options = null, int numThreads = 0)
    {
        ObjectDisposedException.ThrowIf(model.IsClosed, this);
        ConvergenceOptions o = options ?? new ConvergenceOptions();
        int[] rows = o.Rows?.Select(i => i + 1).ToArray() ?? [0]; // rows from 0 here, from 1 in the engine (as R's)
        int numRows = training == null ? 0 : o.Rows?.Count ?? o.NumRows;
        int threads = Bart.Threads(numThreads);
        ConvergenceDiagnostics? result = null;
        void Run(nint table)
        {
            nint results = 0;
            fixed (int* r = rows)
            {
                Native.Check(Native.bart_convergence_diagnostics(model, table, numRows, o.Rows == null ? null : r, o.RhatThreshold, o.GewekeFrac1,
                    o.GewekeFrac2, o.GewekeZThreshold, threads, &results));
            }
            string text;
            try
            {
                nuint size = 0;
                Native.Check(Native.bart_convergence_text(results, o.MaxRowsShown, null, &size));
                byte[] bytes = new byte[size];
                fixed (byte* to = &MemoryMarshal.GetArrayDataReference(bytes))
                {
                    Native.Check(Native.bart_convergence_text(results, o.MaxRowsShown, to, &size));
                }
                text = System.Text.Encoding.UTF8.GetString(bytes, 0, bytes.Length - 1);
            }
            catch
            {
                Native.bart_results_free(results);
                throw;
            }
            result = new ConvergenceDiagnostics(new NamedArrays(results).Shifted(-1, "row", "rows", "chains_f"), text);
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

    /// <summary>The leaf that every row reaches in every tree of every posterior draw, by its position in the tree (the "node" column of
    /// <see cref="NodeTable"/>), from 0 for the root.</summary>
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
    public bool[,,,] SameLeaf(BartData training, BartData? newData = null)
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
    /// draws (the sum over the trees of 1 / (number of trees x the training rows in the leaf) for the training rows in the leaf).</summary>
    /// <param name="training">The data the model was fitted to.</param>
    /// <param name="newData">Other rows with the model's columns, or null for the training rows.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <returns>A row per row of the new data and a column per training row.</returns>
    public double[,] ProjectionWeights(BartData training, BartData? newData = null, int numThreads = 0)
    {
        ArgumentNullException.ThrowIfNull(training);
        ObjectDisposedException.ThrowIf(model.IsClosed, this);
        int n = training.Rows, nStar = newData?.Rows ?? n, threads = Bart.Threads(numThreads);
        double[] flat = new double[Bart.CheckedSize((long)nStar * n)];
        training.Use(table =>
        {
            void Run(nint other)
            {
                fixed (double* to = flat)
                {
                    Native.Check(Native.bart_projection_weights(model, table, other, threads, to));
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
    /// <param name="draw">The posterior draw, from 0.</param>
    /// <returns>The table.</returns>
    public NamedArrays NodeTable(BartData? training, int draw)
    {
        ObjectDisposedException.ThrowIf(model.IsClosed, this);
        NamedArrays? result = null;
        void Run(nint table)
        {
            nint results = 0;
            Native.Check(Native.bart_node_table(model, table, draw, &results));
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
    /// took, sigma^2 or the convergence of the chains and, for a model of <c>Fit</c>, how well it fits its training data (for classification the confusion
    /// matrix). A model that was loaded does not keep its training data, so its text says so, as in R. <see cref="ToString"/> stays one line.
    /// </summary>
    /// <param name="labels">The names of the classes; null: those of <see cref="Labels"/>, else "1" and "0". Ignored for regression.</param>
    /// <param name="probRule">The probability above which the confusion matrix predicts the positive class (R's <c>prob_rule_class</c>).</param>
    /// <returns>The text, ending in a newline.</returns>
    public string Summary(ClassLabels? labels = null, double probRule = 0.5)
    {
        ClassLabels? names = IsClassification ? labels ?? Labels : null;
        nuint size = 0;
        Native.Check(Native.bart_summary(model, names?.Positive, names?.Negative, probRule, null, &size));
        byte[] text = new byte[size];
        fixed (byte* to = &MemoryMarshal.GetArrayDataReference(text))
        {
            Native.Check(Native.bart_summary(model, names?.Positive, names?.Negative, probRule, to, &size));
        }
        return System.Text.Encoding.UTF8.GetString(text, 0, text.Length - 1);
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
    /// that built it, not after <see cref="Load"/>.
    /// </summary>
    public int NumIterations => Native.bart_num_iterations(model);

    /// <summary>The number of chains.</summary>
    public int NumChains => Native.bart_num_chains(model);

    /// <summary>The number of iterations of each chain that were thrown away.</summary>
    public int NumBurnIn => Native.bart_num_burn_in(model);

    /// <summary>sigma^2 after every iteration of every chain, the burn-in included. Regression only, and only with the record of the sampler.</summary>
    /// <returns>An element per iteration, from the start at 0 (first index), and chain (second index).</returns>
    public double[,] SigsqRecord() => Record(true);

    /// <summary>The share of the trees whose proposal was accepted in every iteration of every chain. Only with the record of the sampler.</summary>
    /// <returns>An element per iteration, from the start at 0, where it is 0 (first index), and chain (second index).</returns>
    public double[,] AcceptanceRecord() => Record(false);

    private double[,] Record(bool sigsq)
    {
        int rows = NumIterations + 1, columns = NumChains;
        double[] results = new double[Bart.CheckedSize((long)rows * columns)];
        fixed (double* to = results)
        {
            Native.Check(sigsq ? Native.bart_sigsq_record(model, to) : Native.bart_acceptance_record(model, to));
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
