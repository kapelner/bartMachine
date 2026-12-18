namespace BartMachine;

/// <summary>What builds many models: cross-validation, the permutation test and variable selection.</summary>
public static unsafe class Bart
{
    /// <summary>The version of the engine, which is not that of this package.</summary>
    public static string EngineVersion => Native.Text(Native.bart_version())!;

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

    /// <summary>Reads a model file of any kind: a <see cref="BartModel"/> for regression and classification, a <see cref="WrapperModel"/> for the models built on
    /// the fits, a <see cref="MulticlassModel"/> for three or more classes. Use a switch on the result, or <see cref="ISavedModel.Kind"/>.</summary>
    /// <param name="path">A file that a package of bartMachine (any language, or R's bart_machine_save()) wrote.</param>
    /// <returns>The model.</returns>
    public static ISavedModel Load(string path) => FromBytes(File.ReadAllBytes(path));

    /// <summary>Builds a model as R's bartMachine() does: a <see cref="BartModel"/> for numbers or two classes, a <see cref="MulticlassModel"/> (with the
    /// default method) for three or more classes.</summary>
    /// <param name="data">The predictors.</param>
    /// <param name="response">What to predict, one value per row.</param>
    /// <param name="options">The settings; null for the defaults.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <returns>The model.</returns>
    public static ISavedModel Fit(BartData data, Response response, BartOptions? options = null, int numThreads = 0, IProgress<double>? progress = null,
        CancellationToken cancellationToken = default) =>
        response?.ManyClasses != null ? MulticlassModel.Fit(data, response, options, null, numThreads, progress, cancellationToken)
            : BartModel.Fit(data, response!, options, numThreads, progress, cancellationToken);

    /// <summary>Reads a model of any kind from the content of its file.</summary>
    /// <param name="bytes">The content of a model file.</param>
    /// <returns>The model.</returns>
    public static ISavedModel FromBytes(ReadOnlySpan<byte> bytes) => KindOf(bytes) switch
    {
        ModelKind.Regression or ModelKind.Classification => BartModel.FromBytes(bytes),
        ModelKind.MulticlassSequential or ModelKind.MulticlassProbitIndependent or ModelKind.MulticlassProbit => MulticlassModel.FromBytes(bytes),
        ModelKind.Causal or ModelKind.Survival or ModelKind.CompetingRisks or ModelKind.Recurrent or ModelKind.Hurdle => WrapperModel.FromBytes(bytes),
        ModelKind other => throw new ArgumentException($"the model is of kind {(int)other} ({KindName(other)}), which this version of the package does not know"),
    };

    /// <summary>Predicts every row by models that did not see it, at every point of a grid, with random folds. With a seed, the folds are always the same.</summary>
    /// <param name="data">The predictors.</param>
    /// <param name="response">What to predict.</param>
    /// <param name="options">The settings that the grid does not change.</param>
    /// <param name="grid">The settings to compare.</param>
    /// <param name="numFolds">The number of folds.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <returns>The predictions and their errors.</returns>
    public static CrossValidation CrossValidate(BartData data, Response response, BartOptions options, Grid grid, int numFolds, int numThreads = 0,
        IProgress<double>? progress = null, CancellationToken cancellationToken = default) =>
        CrossValidate(data, response, options, grid, null, numFolds, numThreads, progress, cancellationToken);

    /// <summary>Predicts every row by models that did not see it, at every point of a grid, with given folds.</summary>
    /// <param name="data">The predictors.</param>
    /// <param name="response">What to predict.</param>
    /// <param name="options">The settings that the grid does not change.</param>
    /// <param name="grid">The settings to compare.</param>
    /// <param name="folds">The fold of every row, 1 to the number of folds.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <returns>The predictions and their errors.</returns>
    public static CrossValidation CrossValidate(BartData data, Response response, BartOptions options, Grid grid, int[] folds, int numThreads = 0,
        IProgress<double>? progress = null, CancellationToken cancellationToken = default)
    {
        if (folds.Length != data.Rows)
        {
            throw new ArgumentException("there must be one fold per row", nameof(folds));
        }
        return CrossValidate(data, response, options, grid, folds, folds.Max(), numThreads, progress, cancellationToken);
    }

    private static CrossValidation CrossValidate(BartData data, Response response, BartOptions options, Grid grid, int[]? folds, int numFolds, int numThreads,
        IProgress<double>? progress, CancellationToken cancellationToken)
    {
        List<BartOptions> points = grid.Points(options);
        if (points.Count == 0)
        {
            throw new ArgumentException("the grid has no points", nameof(grid));
        }
        double[] k = points.Select(o => o.K).ToArray(), q = points.Select(o => o.Q).ToArray(), nu = points.Select(o => o.Nu).ToArray(),
            alpha = points.Select(o => o.Alpha).ToArray();
        int[] numTrees = points.Select(o => o.NumTrees).ToArray();
        double[] results = new double[CheckedSize((long)data.Rows * points.Count)];
        Call(data, response, options, progress, cancellationToken, (table, y, o, run) => run.Make(user =>
        {
            fixed (double* ks = k, qs = q, nus = nu, alphas = alpha, to = results)
            fixed (int* trees = numTrees, fold = folds)
            {
                var g = new Native.NativeGrid { NumPoints = points.Count, K = ks, Q = qs, Nu = nus, Alpha = alphas, NumTrees = trees };
                return Native.bart_cross_validate(table, y, o, &g, fold, numFolds, Threads(numThreads), run.Progress, user, to);
            }
        }));
        double[,] predictions = Matrix(data.Rows, points.Count, results);
        double[] errors = new double[points.Count];
        for (int g = 0; g < errors.Length; g++)
        {
            double sum = 0;
            for (int i = 0; i < data.Rows; i++)
            {
                double p = predictions[i, g], y = response.Values[i];
                sum += response.Labels == null ? (p - y) * (p - y) : (p > 0.5) == (y == 1) ? 0 : 1;
            }
            errors[g] = response.Labels == null ? Math.Sqrt(sum / data.Rows) : sum / data.Rows;
        }
        return new CrossValidation(predictions, errors, Array.IndexOf(errors, errors.Min()));
    }

    /// <summary>
    /// Tests whether some columns help to predict the response: the model is compared with models of data whose rows of these columns are permuted together.
    /// </summary>
    /// <param name="data">The predictors.</param>
    /// <param name="response">What to predict.</param>
    /// <param name="options">The settings of the models.</param>
    /// <param name="columns">The names of the columns to test; none for all of them, by permuting the response.</param>
    /// <param name="numPermutations">The number of models of permuted data; the p-value is at least 1 / (numPermutations + 1).</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <returns>The fits and the p-value.</returns>
    public static PermutationTestResult PermutationTest(BartData data, Response response, BartOptions options, IReadOnlyList<string> columns,
        int numPermutations, int numThreads = 0, IProgress<double>? progress = null, CancellationToken cancellationToken = default)
    {
        int[] at = columns.Select(data.IndexOf).Append(0).ToArray(); // never empty, so that there is an address
        double[] permuted = new double[Math.Max(1, numPermutations)];
        double fit = 0, pValue = 0;
        Call(data, response, options, progress, cancellationToken, (table, y, o, run) => run.Make(user =>
        {
            double f, p;
            int status;
            fixed (int* c = at)
            fixed (double* fits = permuted)
            {
                status = Native.bart_permutation_test(table, y, o, c, columns.Count, numPermutations, Threads(numThreads), run.Progress, user, &f, fits, &p);
            }
            (fit, pValue) = (f, p);
            return status;
        }));
        return new PermutationTestResult(fit, permuted, pValue);
    }

    /// <summary>Selects features by comparing how often the trees split on them with how often they do when the response is permuted (Bleich et al. 2014).</summary>
    /// <param name="data">The predictors.</param>
    /// <param name="response">What to predict.</param>
    /// <param name="options">The settings of the models, except for the number of trees.</param>
    /// <param name="numForAverage">The number of models whose shares of splits are averaged.</param>
    /// <param name="numPermutations">The number of models of a permuted response; nothing can be chosen if 1 / (numPermutations + 1) is larger than alpha.</param>
    /// <param name="numTrees">The number of trees of every model: few, so that the features compete.</param>
    /// <param name="alpha">The level of the rules, such as 0.05.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <returns>The features chosen by each of three rules.</returns>
    public static VariableSelection SelectVariables(BartData data, Response response, BartOptions options, int numForAverage, int numPermutations, int numTrees,
        double alpha, int numThreads = 0, IProgress<double>? progress = null, CancellationToken cancellationToken = default)
    {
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
                status = Native.bart_select_variables_with_cutoffs(table, y, o, numForAverage, numPermutations, numTrees, alpha, Threads(numThreads),
                    run.Progress, user, shares, to, l, &max, g);
            }
            globalMax = max;
            return status;
        }));
        string[] Rule(int rule) => features.Where((_, j) => chosen[rule * p + j] != 0).ToArray();
        return new VariableSelection(features, inclusion, Rule(0), Rule(2), Rule(1), local, globalSe, globalMax); // the engine's order: local, max, SE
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

    /// <summary>How much models of the same data use each feature (R's investigate_var_importance()).</summary>
    /// <param name="data">The predictors.</param>
    /// <param name="response">What to predict.</param>
    /// <param name="options">The settings of the models.</param>
    /// <param name="numModels">The number of models.</param>
    /// <param name="countTrees">Whether to count the trees that use a feature instead of the splits on it.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <returns>The share of every feature in every model.</returns>
    public static VariableImportance VariableImportance(BartData data, Response response, BartOptions options, int numModels, bool countTrees = false,
        int numThreads = 0, IProgress<double>? progress = null, CancellationToken cancellationToken = default)
    {
        IReadOnlyList<string> features = FeatureNames(data, options, response.Labels != null);
        double[] results = new double[CheckedSize((long)Math.Max(1, numModels) * features.Count)];
        Call(data, response, options, progress, cancellationToken, (table, y, o, run) => run.Make(user =>
        {
            fixed (double* to = results)
            {
                return Native.bart_replicate_inclusion(table, y, o, numModels, countTrees ? 1 : 0, Threads(numThreads), run.Progress, user, to);
            }
        }));
        return new VariableImportance(features, Matrix(numModels, features.Count, results));
    }

    /// <summary>How often pairs of features interact in models of the same data (R's interaction_investigator()).</summary>
    /// <param name="data">The predictors.</param>
    /// <param name="response">What to predict.</param>
    /// <param name="options">The settings of the models.</param>
    /// <param name="numModels">The number of models.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <returns>The average and the standard deviation of the counts of every pair.</returns>
    public static Interactions Interactions(BartData data, Response response, BartOptions options, int numModels, int numThreads = 0,
        IProgress<double>? progress = null, CancellationToken cancellationToken = default)
    {
        IReadOnlyList<string> features = FeatureNames(data, options, response.Labels != null);
        int p = features.Count;
        double[] mean = new double[CheckedSize((long)p * p)], sd = new double[p * p];
        Call(data, response, options, progress, cancellationToken, (table, y, o, run) => run.Make(user =>
        {
            fixed (double* m = mean, s = sd)
            {
                return Native.bart_replicate_interactions(table, y, o, numModels, Threads(numThreads), run.Progress, user, m, s);
            }
        }));
        return new Interactions(features, Matrix(p, p, mean), Matrix(p, p, sd), numModels);
    }

    /// <summary>The error of models with different numbers of trees (R's rmse_by_num_trees()). Regression only.</summary>
    /// <param name="data">The predictors.</param>
    /// <param name="response">What to predict.</param>
    /// <param name="options">The settings of the models, except for the number of trees.</param>
    /// <param name="numTrees">The numbers of trees to compare.</param>
    /// <param name="numReplicates">The number of models of every size.</param>
    /// <param name="inSample">Whether the error is that on the training data; otherwise on rows held out at random.</param>
    /// <param name="heldOut">The share of the rows that is held out.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="progress">Is told the share of the work that is done.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <returns>The root mean squared error of every replicate (first index) for every number of trees (second index).</returns>
    public static double[,] RmseByNumTrees(BartData data, Response response, BartOptions options, int[] numTrees, int numReplicates, bool inSample = false,
        double heldOut = 0.2, int numThreads = 0, IProgress<double>? progress = null, CancellationToken cancellationToken = default)
    {
        double[] results = new double[CheckedSize((long)Math.Max(1, numReplicates) * Math.Max(1, numTrees.Length))];
        Call(data, response, options, progress, cancellationToken, (table, y, o, run) => run.Make(user =>
        {
            fixed (int* sizes = numTrees)
            fixed (double* to = results)
            {
                return Native.bart_rmse_by_num_trees(table, y, o, sizes, numTrees.Length, numReplicates, inSample ? 1 : 0, heldOut, Threads(numThreads),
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
