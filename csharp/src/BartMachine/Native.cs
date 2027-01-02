using System.Reflection;
using System.Runtime.CompilerServices;
using System.Runtime.InteropServices;

[assembly: DisableRuntimeMarshalling]

namespace BartMachine;

/// <summary>The functions of bindings/c/bart.h. Strings are UTF-8.</summary>
internal static unsafe partial class Native
{
    private const string Library = "bart";

    private const int Ok = 0, Invalid = 1, Interrupted = 3;

    /// <summary>bart_options</summary>
    [StructLayout(LayoutKind.Sequential)]
    internal struct Options
    {
        public nuint Size;
        public int Classification, NumTrees, NumBurnIn, NumSamples;
        public double Alpha, Beta, K, Q, Nu;
        public double GrowStep, PruneStep, ChangeStep;
        public int NumChains, Thin, NumCuts, DispersedStarts, ChangeAnyNode, SampleK, Sparse, NumWarmStart, FactorOrders, UseMissingData, MissingIndicators, SSqY;
        public double SigSqEst;
        public int HasSeed, Seed;
        public double* CovPriorVec;
        public int NumInteractionGroups;
        public int* InteractionGroupStarts;
        public int* InteractionColumns;
        public int KeepLeafYAvg, ResponseTransform;
        // added in 2.4.0
        public double Quantile;
        public int NonparametricErrors;
        public double ErrorPriorNu, ErrorPriorQ, ErrorPriorMeanScale, ErrorPriorMaxClusters, ErrorPriorPower, ErrorPriorConcentration;
    }

    /// <summary>bart_grid</summary>
    [StructLayout(LayoutKind.Sequential)]
    internal struct NativeGrid
    {
        public int NumPoints;
        public double* K, Q, Nu, Alpha;
        public int* NumTrees;
    }

    /// <summary>bart_wrapper_options</summary>
    [StructLayout(LayoutKind.Sequential)]
    internal struct WrapperOptions
    {
        public nuint Size;
        public double ConfLevel;
        public double* AddedWeights;
        public int NumAddedWeights;
        public int Binary;
        public int Propensity;
        public double* PropensityScores;
        public int OverlapChisq;
        public double OverlapCut;
        public int ExcludeFlagged;
        public byte* EventLevel;
        public int NumTimePoints;
        public int LogTransform;
        public int NegativeBinomial;
        public double* Exposure;
        public double PriorSd;
        public double DispersionPriorA, DispersionPriorB; // an array of two in C
        public int SparseCovariatesOnly;
    }

    /// <summary>bart_multiclass_options</summary>
    [StructLayout(LayoutKind.Sequential)]
    internal struct MulticlassOptions
    {
        public nuint Size;
        public int Method;
        public int* ClassOrder;
        public int NumClassOrder;
        public int ReferenceClass;
        public double GammaVariance, PhiDf, PhiScale;
        public int NumMc;
    }

    /// <summary>bart_cv_options; the pointers as addresses</summary>
    [StructLayout(LayoutKind.Sequential)]
    internal struct CvOptions
    {
        public nuint Size;
        public nint NumTreesCvs;
        public int NumNumTreesCvs;
        public nint KCvs;
        public int NumKCvs;
        public nint NuCvs, QCvs;
        public int NumNuQCvs;
        public nint AlphaCvs;
        public int NumAlphaCvs;
        public nint NumCutsCvs;
        public int NumNumCutsCvs;
        public nint Folds;
        public int NumFolds, Search, SearchBudget, Loss;
        public double ProbRule, CvChainShare;
        public int ShareModels;
        public nint SampleKCvs;
        public int NumSampleKCvs;
        public nint SparseCvs;
        public int NumSparseCvs;
        public nint HeteroskedasticCvs;
        public int NumHeteroskedasticCvs;
    }

    /// <summary>bart_extended_options</summary>
    [StructLayout(LayoutKind.Sequential)]
    internal struct ExtendedOptions
    {
        public nuint Size;
        public byte** LinearCovariates;
        public int NumLinearCovariates;
        public byte* RandomIntercepts;
        public double* YUpper;
        public int Heteroskedastic, NumVarianceTrees, OrdinalLink;
        public double ProbRule, VariancePriorSd;
    }

    /// <summary>bart_bcf_options</summary>
    [StructLayout(LayoutKind.Sequential)]
    internal struct BcfOptions
    {
        public nuint Size;
        public int NumEffectTrees;
        public double EffectAlpha, EffectBeta, EffectK;
        public double* PropensityScores;
        public int OverlapChisq;
        public double OverlapCut;
        public int ExcludeFlagged;
        public double ConfLevel;
        public int Impute;
    }

    /// <summary>bart_check_options; the pointers as addresses</summary>
    [StructLayout(LayoutKind.Sequential)]
    internal struct CheckOptions
    {
        public nuint Size;
        public nint NewData, NewY;
        public int NumNewY;
        public nint NewExposure;
        public int NumNewExposure;
        public nint NewYUpper;
        public int NumNewYUpper;
        public nint NewTime;
        public int NumNewTime;
        public nint NewEvent;
        public int NumNewEvent;
        public double KFolds;
        public nint FoldsVec;
        public int NumFoldsVec;
        public double ConfLevel;
        public int HasSeed, Seed, NumBins;
        public nint Statistics, StatisticNames;
        public int NumStatistics, OutOfFold, NumDraws;
        public nint Times;
        public int NumTimes, NumGroups, LogScale, Estimand, ModelPropensity;
        public nint Propensity;
        public int NumPropensity;
        public nint SearchIn;
        public int MaxDepth, MinSize, NumSignFlips;
        public double CoverageLevel;
    }

    static Native() => NativeLibrary.SetDllImportResolver(typeof(Native).Assembly, Find);

    /// <summary>BARTMACHINE_LIBRARY, the copy in the package, the system's library path</summary>
    private static nint Find(string name, Assembly assembly, DllImportSearchPath? path)
    {
        if (name != Library)
        {
            return 0;
        }
        string? given = Environment.GetEnvironmentVariable("BARTMACHINE_LIBRARY");
        if (!string.IsNullOrEmpty(given))
        {
            return NativeLibrary.Load(Path.GetFullPath(given));
        }
        // an application gets its platform's copy from the package through .NET; a project that refers to this one has all platforms beside it
        string file = OperatingSystem.IsWindows() ? "bart.dll" : OperatingSystem.IsMacOS() ? "libbart.dylib" : "libbart.so";
        string os = OperatingSystem.IsWindows() ? "win" : OperatingSystem.IsMacOS() ? "osx" : "linux";
        string arch = RuntimeInformation.ProcessArchitecture.ToString().ToLowerInvariant();
        string beside = Path.Combine(AppContext.BaseDirectory, "runtimes", $"{os}-{arch}", "native", file);
        if ((File.Exists(beside) && NativeLibrary.TryLoad(beside, out nint library)) || NativeLibrary.TryLoad(Library, assembly, path, out library))
        {
            return library;
        }
        throw new DllNotFoundException($"This package has no native library for {os}-{arch}, and the system has no {file}: build it (see the README) and set the "
            + "environment variable BARTMACHINE_LIBRARY to its path.");
    }

    [LibraryImport(Library)] internal static partial byte* bart_last_error();
    [LibraryImport(Library)] internal static partial byte* bart_version();
    [LibraryImport(Library)] internal static partial int bart_regression_errors(double* y, double* prediction, int n, double* result);
    [LibraryImport(Library)] internal static partial int bart_quantile_errors(double* y, double* prediction, int n, double quantile, double* result);
    [LibraryImport(Library)] internal static partial int bart_classification_errors(double* y, double* prob, int n, double probRule, int* counts, double* result);
    [LibraryImport(Library)] internal static partial int bart_replicates(TableHandle data, double* y, Options* options, int numModels, int numThreads, delegate* unmanaged[Cdecl]<double, nint, int> progress, nint user, nint* models);
    [LibraryImport(Library)] internal static partial int bart_average_prediction(nint* models, int numModels, TableHandle data, int numThreads, double* result);
    [LibraryImport(Library)] internal static partial int bart_reduce(double* x, int n, int m, int ofRows, int mean, int skipNan, double* result);

    /// <summary>
    /// The sums or means of the rows or columns of an n x m matrix, column by column, as R computes them (the engine's reduce_matrix): plain double sums in
    /// index order from 0, a mean divided once by its count, and with skipNaN NaN left out of the sum and the count. The same bits on every platform; every
    /// sum or mean that R also shows goes through it.
    /// </summary>
    internal static double[] Reduce(double[] x, int n, int m, bool ofRows, bool mean, bool skipNaN)
    {
        if ((long)n * m != x.Length)
        {
            throw new ArgumentException($"the matrix has {x.Length} numbers, not {n} x {m}");
        }
        double[] result = new double[Math.Max(1, ofRows ? n : m)];
        double[] input = x.Length == 0 ? [0] : x;
        fixed (double* from = input, to = result)
        {
            Check(bart_reduce(from, n, m, ofRows ? 1 : 0, mean ? 1 : 0, skipNaN ? 1 : 0, to));
        }
        return result[..(ofRows ? n : m)];
    }
    [LibraryImport(Library)] internal static partial nint bart_table_new(int numRows);
    [LibraryImport(Library)] internal static partial void bart_table_free(nint table);
    [LibraryImport(Library, StringMarshalling = StringMarshalling.Utf8)] internal static partial int bart_table_add_numbers(TableHandle table, string name, double* numbers);
    [LibraryImport(Library, StringMarshalling = StringMarshalling.Utf8)] internal static partial int bart_table_add_factor(TableHandle table, string name, int* codes, byte** levels, int numLevels);
    [LibraryImport(Library)] internal static partial void bart_options_default(Options* options, nuint size);
    [LibraryImport(Library)] internal static partial void bart_set_interrupt(delegate* unmanaged[Cdecl]<nint, int> stop, nint user);
    [LibraryImport(Library)] internal static partial int bart_fit(TableHandle data, double* y, Options* options, int numThreads, delegate* unmanaged[Cdecl]<double, nint, int> progress, nint user, nint* model);
    [LibraryImport(Library)] internal static partial void bart_free(nint model);
    [LibraryImport(Library)] internal static partial int bart_serialize(ModelHandle model, byte* buffer, nuint* size);
    [LibraryImport(Library)] internal static partial int bart_deserialize(byte* buffer, nuint size, nint* model);
    [LibraryImport(Library)] internal static partial int bart_num_labels(ModelHandle model);
    [LibraryImport(Library)] internal static partial byte* bart_label(ModelHandle model, int i);
    [LibraryImport(Library)] internal static partial int bart_set_labels(ModelHandle model, byte** labels);
    [LibraryImport(Library)] internal static partial int bart_serialize_version(ModelHandle model, int version, byte* buffer, nuint* size);
    [LibraryImport(Library)] internal static partial int bart_is_classification(ModelHandle model);
    [LibraryImport(Library)] internal static partial int bart_num_samples(ModelHandle model);
    [LibraryImport(Library)] internal static partial int bart_num_trees(ModelHandle model);
    [LibraryImport(Library)] internal static partial int bart_num_features(ModelHandle model);
    [LibraryImport(Library)] internal static partial byte* bart_feature_name(ModelHandle model, int feature);
    [LibraryImport(Library)] internal static partial int bart_num_columns(ModelHandle model);
    [LibraryImport(Library)] internal static partial byte* bart_column_name(ModelHandle model, int column);
    [LibraryImport(Library)] internal static partial int bart_column_num_levels(ModelHandle model, int column);
    [LibraryImport(Library)] internal static partial byte* bart_column_level(ModelHandle model, int column, int level);
    [LibraryImport(Library)] internal static partial int bart_predict(ModelHandle model, TableHandle data, int numThreads, double* result);
    [LibraryImport(Library)] internal static partial int bart_posterior(ModelHandle model, TableHandle data, int numThreads, double* result);
    [LibraryImport(Library)] internal static partial int bart_credible_intervals(ModelHandle model, TableHandle data, double confLevel, int numThreads, double* result);
    [LibraryImport(Library)] internal static partial int bart_prediction_intervals(ModelHandle model, TableHandle data, double confLevel, int numDrawsPerRow, int numThreads, double* result);
    [LibraryImport(Library)] internal static partial int bart_partial_dependence(ModelHandle model, TableHandle data, int feature, double* values, int numValues, int numThreads, double* result);
    [LibraryImport(Library)] internal static partial int bart_sigsqs(ModelHandle model, double* result);
    [LibraryImport(Library)] internal static partial int bart_split_counts(ModelHandle model, int* result);
    [LibraryImport(Library)] internal static partial int bart_interaction_counts(ModelHandle model, int* result);
    [LibraryImport(Library)] internal static partial int bart_convergence(ModelHandle model, double* result);
    [LibraryImport(Library, StringMarshalling = StringMarshalling.Utf8)] internal static partial int bart_summary(ModelHandle model, string? label1, string? label0, double probRule, byte* buffer, nuint* size);
    [LibraryImport(Library)] internal static partial int bart_num_rows(ModelHandle model);
    [LibraryImport(Library)] internal static partial int bart_permutation_test(TableHandle data, double* y, Options* options, int* columns, int numColumns, int numPermutations, int numThreads, delegate* unmanaged[Cdecl]<double, nint, int> progress, nint user, double* fit, double* permutedFits, double* pValue);
    [LibraryImport(Library)] internal static partial int bart_select_variables(TableHandle data, double* y, Options* options, int numReplicates, int numPermutations, int numTrees, double alpha, int numThreads, delegate* unmanaged[Cdecl]<double, nint, int> progress, nint user, double* inclusion, int* chosen);

    [LibraryImport(Library)] internal static partial int bart_tree_shapes(ModelHandle model, int* depths, int* numNodes);
    [LibraryImport(Library)] internal static partial int bart_num_iterations(ModelHandle model);
    [LibraryImport(Library)] internal static partial int bart_num_chains(ModelHandle model);
    [LibraryImport(Library)] internal static partial int bart_num_burn_in(ModelHandle model);
    [LibraryImport(Library)] internal static partial int bart_sigsq_record(ModelHandle model, double* result);
    [LibraryImport(Library)] internal static partial int bart_acceptance_record(ModelHandle model, double* result);
    [LibraryImport(Library)] internal static partial int bart_feature_names_of(TableHandle data, Options* options, byte* names, nuint* size);
    [LibraryImport(Library)] internal static partial int bart_replicate_inclusion(TableHandle data, double* y, Options* options, int numReplicates, int countTrees, int numThreads, delegate* unmanaged[Cdecl]<double, nint, int> progress, nint user, double* result);
    [LibraryImport(Library)] internal static partial int bart_replicate_interactions(TableHandle data, double* y, Options* options, int numReplicates, int numThreads, delegate* unmanaged[Cdecl]<double, nint, int> progress, nint user, double* mean, double* sd);
    [LibraryImport(Library)] internal static partial int bart_rmse_by_num_trees(TableHandle data, double* y, Options* options, int* treeCounts, int numTreeCounts, int numReplicates, int inSample, double holdoutShare, int numThreads, delegate* unmanaged[Cdecl]<double, nint, int> progress, nint user, double* result);
    [LibraryImport(Library)] internal static partial int bart_select_variables_with_cutoffs(TableHandle data, double* y, Options* options, int numReplicates, int numPermutations, int numTrees, double alpha, int numThreads, delegate* unmanaged[Cdecl]<double, nint, int> progress, nint user, double* inclusion, int* chosen, double* localCutoffs, double* globalMaxCutoff, double* globalSeCutoffs);
    [LibraryImport(Library)] internal static partial int bart_print_tree_illustrations(ModelHandle model, byte* directory, delegate* unmanaged[Cdecl]<double, nint, int> progress, nint user);
    [LibraryImport(Library)] internal static partial int bart_tree_illustrations_message(ModelHandle model, byte* buffer, nuint* size);
    [LibraryImport(Library)] internal static partial int bart_shapiro_wilk(double* x, int n, double* w, double* pValue);
    [LibraryImport(Library)] internal static partial void bart_figure_free(nint figure);
    [LibraryImport(Library)] internal static partial int bart_figure_render(FigureHandle figure, int width, int height, double scale, byte* result);
    [LibraryImport(Library)] internal static partial int bart_figure_png(FigureHandle figure, int width, int height, double scale, byte* buffer, nuint* size);
    [LibraryImport(Library)] internal static partial int bart_figure_json(FigureHandle figure, byte* buffer, nuint* size);
    [LibraryImport(Library)] internal static partial int bart_plot_residuals_qq(double* residuals, int n, nint* figure);
    [LibraryImport(Library)] internal static partial int bart_plot_residuals_vs(double* x, double* residuals, int n, int xIsFitted, nint* figure);
    [LibraryImport(Library)] internal static partial int bart_plot_sigsqs(ModelHandle model, nint* figure);
    [LibraryImport(Library)] internal static partial int bart_plot_acceptance(ModelHandle model, nint* figure);
    [LibraryImport(Library)] internal static partial int bart_plot_tree_num_nodes(ModelHandle model, nint* figure);
    [LibraryImport(Library)] internal static partial int bart_plot_tree_depths(ModelHandle model, nint* figure);
    [LibraryImport(Library)] internal static partial int bart_plot_y_vs_yhat(double* y, double* yHat, double* lower, double* upper, int n, int intervals, double confLevel, int inSample, nint* figure);
    [LibraryImport(Library)] internal static partial int bart_plot_sigsq_histogram(ModelHandle model, double confLevel, int sigma, nint* figure);
    [LibraryImport(Library)] internal static partial int bart_plot_var_importance(byte** features, double* mean, double* sd, int numFeatures, int numReplicates, int numPlot, nint* figure);
    [LibraryImport(Library)] internal static partial int bart_plot_interactions(byte** features, double* mean, double* sd, int numFeatures, int numReplicates, int numPlot, nint* figure);
    [LibraryImport(Library)] internal static partial int bart_plot_partial_dependence(double* values, int numValues, double* averages, int numSamples, double confLevel, byte* feature, int classification, nint* figure);
    [LibraryImport(Library)] internal static partial int bart_plot_rmse_by_num_trees(int* treeCounts, int numTreeCounts, double* rmses, int numReplicates, int inSample, nint* figure);
    [LibraryImport(Library)] internal static partial int bart_plot_permutation_test(double fit, double* permutedFits, int numPermutations, double pValue, int classification, int numRows, byte* title, nint* figure);
    [LibraryImport(Library)] internal static partial int bart_plot_variable_selection(byte** features, int numFeatures, double* inclusion, int* chosen, double* localCutoffs, double globalMaxCutoff, double* globalSeCutoffs, int numPlot, nint* figure);

    [LibraryImport(Library)] internal static partial void bart_results_free(nint results);
    [LibraryImport(Library)] internal static partial int bart_results_count(nint results);
    [LibraryImport(Library)] internal static partial byte* bart_results_name(nint results, int i);
    [LibraryImport(Library)] internal static partial int bart_results_num_dims(nint results, int i);
    [LibraryImport(Library)] internal static partial long bart_results_dim(nint results, int i, int dim);
    [LibraryImport(Library)] internal static partial long bart_results_length(nint results, int i);
    [LibraryImport(Library)] internal static partial double* bart_results_values(nint results, int i);
    [LibraryImport(Library)] internal static partial void bart_wrapper_options_default(WrapperOptions* options, nuint size);
    [LibraryImport(Library)] internal static partial int bart_fit_causal(TableHandle covariates, double* treatment, double* y, Options* options, WrapperOptions* wrapperOptions, int numThreads, delegate* unmanaged[Cdecl]<double, nint, int> progress, nint user, nint* model);
    [LibraryImport(Library)] internal static partial int bart_fit_events(TableHandle covariates, double* time, int* events, Options* options, WrapperOptions* wrapperOptions, int numThreads, delegate* unmanaged[Cdecl]<double, nint, int> progress, nint user, nint* model);
    [LibraryImport(Library)] internal static partial int bart_fit_recurrent(TableHandle covariates, int* offsets, double* eventTimes, double* endTime, Options* options, WrapperOptions* wrapperOptions, int numThreads, delegate* unmanaged[Cdecl]<double, nint, int> progress, nint user, nint* model);
    [LibraryImport(Library)] internal static partial int bart_fit_hurdle(TableHandle covariates, double* y, Options* options, WrapperOptions* wrapperOptions, int numThreads, delegate* unmanaged[Cdecl]<double, nint, int> progress, nint user, nint* model);
    [LibraryImport(Library)] internal static partial int bart_fit_count(TableHandle covariates, double* y, Options* options, WrapperOptions* wrapperOptions, int numThreads, delegate* unmanaged[Cdecl]<double, nint, int> progress, nint user, nint* model);
    [LibraryImport(Library)] internal static partial void bart_wrapper_free(nint model);
    [LibraryImport(Library)] internal static partial int bart_wrapper_serialize(WrapperHandle model, byte* buffer, nuint* size);
    [LibraryImport(Library)] internal static partial int bart_wrapper_deserialize(byte* buffer, nuint size, nint* model);
    [LibraryImport(Library)] internal static partial int bart_kind_of(byte* buffer, nuint size, int* kind);
    [LibraryImport(Library)] internal static partial byte* bart_kind_name(int kind);
    [LibraryImport(Library)] internal static partial int bart_wrapper_kind(WrapperHandle model);
    [LibraryImport(Library)] internal static partial int bart_wrapper_use_missing_data(WrapperHandle model);
    [LibraryImport(Library)] internal static partial int bart_wrapper_num_samples(WrapperHandle model);
    [LibraryImport(Library)] internal static partial int bart_wrapper_num_roles(WrapperHandle model);
    [LibraryImport(Library)] internal static partial byte* bart_wrapper_role(WrapperHandle model, int role);
    [LibraryImport(Library)] internal static partial int bart_wrapper_num_trees(WrapperHandle model, int role);
    [LibraryImport(Library)] internal static partial int bart_wrapper_num_columns(WrapperHandle model);
    [LibraryImport(Library)] internal static partial byte* bart_wrapper_column_name(WrapperHandle model, int column);
    [LibraryImport(Library)] internal static partial int bart_wrapper_column_num_levels(WrapperHandle model, int column);
    [LibraryImport(Library)] internal static partial byte* bart_wrapper_column_level(WrapperHandle model, int column, int level);
    [LibraryImport(Library)] internal static partial int bart_wrapper_num_features(WrapperHandle model);
    [LibraryImport(Library)] internal static partial byte* bart_wrapper_feature_name(WrapperHandle model, int feature);
    [LibraryImport(Library)] internal static partial byte* bart_wrapper_event_level(WrapperHandle model);
    [LibraryImport(Library)] internal static partial int bart_wrapper_summary(WrapperHandle model, nint* results);
    [LibraryImport(Library)] internal static partial int bart_wrapper_fit_warning(WrapperHandle model, byte* buffer, nuint* size);
    [LibraryImport(Library)] internal static partial int bart_wrapper_summary_text(WrapperHandle model, byte* buffer, nuint* size);
    [LibraryImport(Library)] internal static partial int bart_wrapper_fit_results(WrapperHandle model, nint* results);
    [LibraryImport(Library)] internal static partial int bart_wrapper_causal_effects(WrapperHandle model, TableHandle covariates, double* propensityScores, double confLevel, int numThreads, nint* results);
    [LibraryImport(Library)] internal static partial int bart_wrapper_event_curves(WrapperHandle model, TableHandle covariates, double horizon, double confLevel, int numThreads, nint* results);
    [LibraryImport(Library)] internal static partial int bart_wrapper_hazard_ratio(WrapperHandle model, TableHandle rows1, TableHandle rows0, int @event, double confLevel, int numThreads, nint* results);
    [LibraryImport(Library)] internal static partial int bart_wrapper_recurrent(WrapperHandle model, TableHandle covariates, int* offsets, double* eventTimes, double* endTime, double confLevel, int numThreads, nint* results);
    [LibraryImport(Library)] internal static partial int bart_wrapper_hurdle(WrapperHandle model, TableHandle covariates, double confLevel, int* seed, int keepDraws, int numThreads, nint* results);
    [LibraryImport(Library)] internal static partial int bart_wrapper_count(WrapperHandle model, TableHandle covariates, double* exposure, double confLevel, int keepDraws, int numThreads, nint* results);

    [LibraryImport(Library)] internal static partial void bart_multiclass_options_default(MulticlassOptions* options, nuint size);
    [LibraryImport(Library)] internal static partial int bart_fit_multiclass(TableHandle data, int* y, byte** classLabels, int numClasses, Options* options, MulticlassOptions* multiclassOptions, int numThreads, delegate* unmanaged[Cdecl]<double, nint, int> progress, nint user, nint* model);
    [LibraryImport(Library)] internal static partial void bart_multiclass_free(nint model);
    [LibraryImport(Library)] internal static partial int bart_multiclass_serialize(MulticlassHandle model, byte* buffer, nuint* size);
    [LibraryImport(Library)] internal static partial int bart_multiclass_deserialize(byte* buffer, nuint size, nint* model);
    [LibraryImport(Library)] internal static partial int bart_multiclass_kind(MulticlassHandle model);
    [LibraryImport(Library)] internal static partial int bart_multiclass_method(MulticlassHandle model);
    [LibraryImport(Library)] internal static partial int bart_multiclass_num_classes(MulticlassHandle model);
    [LibraryImport(Library)] internal static partial byte* bart_multiclass_class_label(MulticlassHandle model, int k);
    [LibraryImport(Library)] internal static partial int bart_multiclass_num_samples(MulticlassHandle model);
    [LibraryImport(Library)] internal static partial int bart_multiclass_num_trees(MulticlassHandle model);
    [LibraryImport(Library)] internal static partial int bart_multiclass_class_order(MulticlassHandle model, int* result);
    [LibraryImport(Library)] internal static partial int bart_multiclass_reference_class(MulticlassHandle model);
    [LibraryImport(Library)] internal static partial int bart_multiclass_num_columns(MulticlassHandle model);
    [LibraryImport(Library)] internal static partial byte* bart_multiclass_column_name(MulticlassHandle model, int column);
    [LibraryImport(Library)] internal static partial int bart_multiclass_column_num_levels(MulticlassHandle model, int column);
    [LibraryImport(Library)] internal static partial byte* bart_multiclass_column_level(MulticlassHandle model, int column, int level);
    [LibraryImport(Library)] internal static partial int bart_multiclass_num_features(MulticlassHandle model);
    [LibraryImport(Library)] internal static partial byte* bart_multiclass_feature_name(MulticlassHandle model, int feature);
    [LibraryImport(Library)] internal static partial int bart_multiclass_probabilities(MulticlassHandle model, TableHandle data, int numThreads, double* mean, double* draws);
    [LibraryImport(Library)] internal static partial int bart_multiclass_credible_intervals(MulticlassHandle model, TableHandle data, double confLevel, int numThreads, double* intervals);
    [LibraryImport(Library)] internal static partial int bart_multiclass_summary(MulticlassHandle model, byte* buffer, nuint* size);
    [LibraryImport(Library)] internal static partial int bart_convergence_diagnostics(ModelHandle model, nint training, int numRows, int* rows, double rhatThreshold, double gewekeFrac1, double gewekeFrac2, double gewekeZThreshold, int numThreads, nint* result);
    [LibraryImport(Library)] internal static partial int bart_convergence_text(nint diagnostics, int maxRowsShown, byte* buffer, nuint* size);
    [LibraryImport(Library)] internal static partial int bart_ols_residuals(TableHandle data, double* y, double* result);
    [LibraryImport(Library)] internal static partial int bart_permutation_stop_after(double stopAlpha, int numPermutations, int* result);
    [LibraryImport(Library)] internal static partial int bart_permutation_test_ex(TableHandle data, double* y, Options* options, int* columns, int numColumns, int numPermutations, int stopAfter, int numThreads, delegate* unmanaged[Cdecl]<double, nint, int> progress, nint user, double* fit, double* permutedFits, int* numDone, double* pValue);
    [LibraryImport(Library)] internal static partial int bart_linearity_test(TableHandle data, double* y, Options* options, int numPermutations, int stopAfter, int numThreads, delegate* unmanaged[Cdecl]<double, nint, int> progress, nint user, double* fit, double* permutedFits, int* numDone, double* pValue);
    [LibraryImport(Library)] internal static partial int bart_model_matrix(TableHandle data, Options* options, double* result);
    [LibraryImport(Library)] internal static partial int bart_leaves(ModelHandle model, TableHandle data, int* result);
    [LibraryImport(Library)] internal static partial int bart_same_leaf(ModelHandle model, TableHandle training, nint newData, byte* result);
    [LibraryImport(Library)] internal static partial int bart_projection_weights(ModelHandle model, TableHandle training, nint newData, int numThreads, double* result);
    [LibraryImport(Library)] internal static partial int bart_node_table(ModelHandle model, nint training, int sample, nint* result);
    [LibraryImport(Library)] internal static partial int bart_multiclass_fit_results(MulticlassHandle model, nint* results);
    [LibraryImport(Library)] internal static partial int bart_multiclass_errors(int* y, double* prob, int numRows, int numClasses, nint* results);
    [LibraryImport(Library)] internal static partial int bart_multiclass_covariances(MulticlassHandle model, double* result);

    [LibraryImport(Library, StringMarshalling = StringMarshalling.Utf8)] internal static partial int bart_fit_messages(TableHandle data, Options* options, string? targetLevel, int integerResponse, byte* buffer, nuint* size);
    [LibraryImport(Library)] internal static partial int bart_permutations_warning(int numPermutations, double alpha, byte* buffer, nuint* size);
    [LibraryImport(Library)] internal static partial int bart_new_data_warning(ModelHandle model, TableHandle data, byte* buffer, nuint* size);
    [LibraryImport(Library)] internal static partial int bart_wrapper_new_data_warning(WrapperHandle model, TableHandle covariates, byte* buffer, nuint* size);
    [LibraryImport(Library)] internal static partial int bart_multiclass_new_data_warning(MulticlassHandle model, TableHandle data, byte* buffer, nuint* size);
    [LibraryImport(Library)] internal static partial int bart_multiclass_fit_messages(int numClasses, MulticlassOptions* multiclassOptions, byte* buffer, nuint* size);
    [LibraryImport(Library)] internal static partial int bart_k_fold_cv(TableHandle data, double* y, Options* options, NativeGrid* grid, int* fold, int numFolds, int loss, double probRule, int numThreads, delegate* unmanaged[Cdecl]<double, nint, int> progress, nint user, nint* results);
    [LibraryImport(Library)] internal static partial void bart_cv_options_default(CvOptions* options, nuint size);
    [LibraryImport(Library)] internal static partial int bart_fit_cv(TableHandle data, double* y, Options* options, CvOptions* cvOptions, int numThreads, delegate* unmanaged[Cdecl]<double, nint, int> progress, nint user, nint* model, nint* stats);
    [LibraryImport(Library)] internal static partial int bart_cv_messages(Options* options, CvOptions* cvOptions, nint stats, byte* buffer, nuint* size);
    [LibraryImport(Library)] internal static partial int bart_fit_multiclass_cv(TableHandle data, int* y, byte** classLabels, int numClasses, Options* options, MulticlassOptions* multiclassOptions, CvOptions* cvOptions, int numThreads, delegate* unmanaged[Cdecl]<double, nint, int> progress, nint user, nint* model, nint* stats);
    [LibraryImport(Library)] internal static partial int bart_multiclass_cv_messages(Options* options, MulticlassOptions* multiclassOptions, CvOptions* cvOptions, nint stats, byte* buffer, nuint* size);
    [LibraryImport(Library)] internal static partial int bart_select_variables_cv(TableHandle data, double* y, Options* options, int* fold, int numFolds, int numReplicates, int numPermutations, int numTrees, double alpha, int numTreesFinal, double probRule, int numThreads, delegate* unmanaged[Cdecl]<double, nint, int> progress, nint user, nint* results);
    [LibraryImport(Library)] internal static partial int bart_inclusion_counts(ModelHandle model, int countTrees, int* result);
    [LibraryImport(Library)] internal static partial int bart_inclusion_shares(ModelHandle model, int countTrees, double* result);
    [LibraryImport(Library)] internal static partial int bart_split_probabilities(ModelHandle model, double* result);
    [LibraryImport(Library)] internal static partial int bart_split_concentrations(ModelHandle model, double* result);
    [LibraryImport(Library)] internal static partial int bart_scaled_projection_weights(ModelHandle model, TableHandle training, double* y, nint newData, int numThreads, double* result);
    [LibraryImport(Library)] internal static partial int bart_multiclass_convergence_diagnostics(MulticlassHandle model, nint training, int numRows, int* rows, double rhatThreshold, double gewekeFrac1, double gewekeFrac2, double gewekeZThreshold, int numThreads, nint* result);
    [LibraryImport(Library)] internal static partial int bart_multiclass_convergence_text(MulticlassHandle model, nint diagnostics, int maxRowsShown, byte* buffer, nuint* size);

    [LibraryImport(Library)] internal static partial void bart_extended_options_default(ExtendedOptions* options, nuint size);
    [LibraryImport(Library)] internal static partial int bart_fit_extended(TableHandle data, double* y, byte** labels, Options* options, ExtendedOptions* extendedOptions, int numThreads, delegate* unmanaged[Cdecl]<double, nint, int> progress, nint user, nint* model);
    [LibraryImport(Library)] internal static partial int bart_fit_ordinal(TableHandle data, int* level, byte** labels, int numLabels, Options* options, ExtendedOptions* extendedOptions, int numThreads, delegate* unmanaged[Cdecl]<double, nint, int> progress, nint user, nint* model);
    [LibraryImport(Library)] internal static partial int bart_fit_extended_cv(TableHandle data, double* y, Options* options, CvOptions* cvOptions, int numThreads, delegate* unmanaged[Cdecl]<double, nint, int> progress, nint user, nint* model, nint* stats);
    [LibraryImport(Library)] internal static partial int bart_fit_start(TableHandle data, double* y, Options* options, int numThreads, nint* build);
    [LibraryImport(Library)] internal static partial int bart_fit_extended_start(TableHandle data, double* y, byte** labels, Options* options, ExtendedOptions* extendedOptions, int numThreads, nint* build);
    [LibraryImport(Library)] internal static partial int bart_fit_ordinal_start(TableHandle data, int* level, byte** labels, int numLabels, Options* options, ExtendedOptions* extendedOptions, int numThreads, nint* build);
    [LibraryImport(Library)] internal static partial void bart_build_free(nint build);
    [LibraryImport(Library)] internal static partial int bart_build_progress(BuildHandle build, nint* results);
    [LibraryImport(Library)] internal static partial int bart_build_text(nint progress, int whole, byte* buffer, nuint* size);
    [LibraryImport(Library)] internal static partial int bart_build_stop(BuildHandle build, int* wasRunning);
    [LibraryImport(Library)] internal static partial byte* bart_build_stop_text(int wasRunning);
    [LibraryImport(Library)] internal static partial int bart_build_wait(BuildHandle build, double seconds, int* done);
    [LibraryImport(Library)] internal static partial int bart_build_model(BuildHandle build, nint* model);
    [LibraryImport(Library)] internal static partial int bart_build_extended(BuildHandle build, nint* model);
    [LibraryImport(Library)] internal static partial int bart_build_multiclass(BuildHandle build, nint* model);
    [LibraryImport(Library)] internal static partial int bart_build_wrapper(BuildHandle build, nint* model);
    [LibraryImport(Library)] internal static partial int bart_build_bcf(BuildHandle build, nint* model);
    [LibraryImport(Library)] internal static partial int bart_build_stats(BuildHandle build, nint* results);
    [LibraryImport(Library)] internal static partial int bart_build_is_extended(BuildHandle build);
    [LibraryImport(Library)] internal static partial int bart_build_progress_convergence(BuildHandle build, nint* results);
    [LibraryImport(Library)] internal static partial int bart_build_progress_draws(BuildHandle build, nint* results);
    [LibraryImport(Library)] internal static partial int bart_plot_build(nint progress, nint* figure);
    [LibraryImport(Library)] internal static partial int bart_fit_causal_start(TableHandle covariates, double* treatment, double* y, Options* options, WrapperOptions* wrapperOptions, int numThreads, nint* build);
    [LibraryImport(Library)] internal static partial int bart_fit_events_start(TableHandle covariates, double* time, int* events, Options* options, WrapperOptions* wrapperOptions, int numThreads, nint* build);
    [LibraryImport(Library)] internal static partial int bart_fit_recurrent_start(TableHandle covariates, int* offsets, double* eventTimes, double* endTime, Options* options, WrapperOptions* wrapperOptions, int numThreads, nint* build);
    [LibraryImport(Library)] internal static partial int bart_fit_hurdle_start(TableHandle covariates, double* y, Options* options, WrapperOptions* wrapperOptions, int numThreads, nint* build);
    [LibraryImport(Library)] internal static partial int bart_fit_count_start(TableHandle covariates, double* y, Options* options, WrapperOptions* wrapperOptions, int numThreads, nint* build);
    [LibraryImport(Library)] internal static partial int bart_fit_bcf_start(TableHandle covariates, double* treatment, double* y, Options* options, BcfOptions* bcfOptions, int numThreads, nint* build);
    [LibraryImport(Library)] internal static partial int bart_fit_multiclass_start(TableHandle data, int* y, byte** classLabels, int numClasses, Options* options, MulticlassOptions* multiclassOptions, int numThreads, nint* build);
    [LibraryImport(Library)] internal static partial int bart_fit_cv_start(TableHandle data, double* y, Options* options, CvOptions* cvOptions, int numThreads, nint* build);
    [LibraryImport(Library)] internal static partial int bart_fit_extended_cv_start(TableHandle data, double* y, Options* options, CvOptions* cvOptions, int numThreads, nint* build);
    [LibraryImport(Library)] internal static partial int bart_fit_regression_cv_start(TableHandle data, double* y, Options* options, ExtendedOptions* extendedOptions, CvOptions* cvOptions, int numThreads, nint* build);
    [LibraryImport(Library)] internal static partial int bart_fit_ordinal_cv_start(TableHandle data, int* level, byte** labels, int numLabels, Options* options, ExtendedOptions* extendedOptions, CvOptions* cvOptions, int numThreads, nint* build);
    [LibraryImport(Library)] internal static partial int bart_fit_multiclass_cv_start(TableHandle data, int* y, byte** classLabels, int numClasses, Options* options, MulticlassOptions* multiclassOptions, CvOptions* cvOptions, int numThreads, nint* build);
    [LibraryImport(Library)] internal static partial int bart_fit_regression_cv(TableHandle data, double* y, Options* options, ExtendedOptions* extendedOptions, CvOptions* cvOptions, int numThreads, delegate* unmanaged[Cdecl]<double, nint, int> progress, nint user, nint* model, nint* extended, nint* stats);
    [LibraryImport(Library)] internal static partial int bart_regression_k_fold_cv(TableHandle data, double* y, Options* options, ExtendedOptions* extendedOptions, NativeGrid* grid, int* fold, int numFolds, int loss, int numThreads, delegate* unmanaged[Cdecl]<double, nint, int> progress, nint user, nint* results);
    [LibraryImport(Library)] internal static partial void bart_extended_free(nint model);
    [LibraryImport(Library)] internal static partial int bart_extended_serialize(ExtendedHandle model, byte* buffer, nuint* size);
    [LibraryImport(Library)] internal static partial int bart_extended_deserialize(byte* buffer, nuint size, nint* model);
    [LibraryImport(Library)] internal static partial int bart_extended_kind(ExtendedHandle model);
    [LibraryImport(Library)] internal static partial int bart_extended_is_classification(ExtendedHandle model);
    [LibraryImport(Library)] internal static partial int bart_extended_is_censored(ExtendedHandle model);
    [LibraryImport(Library)] internal static partial int bart_extended_is_heteroskedastic(ExtendedHandle model);
    [LibraryImport(Library)] internal static partial int bart_extended_is_log_response(ExtendedHandle model);
    [LibraryImport(Library)] internal static partial double bart_extended_quantile(ExtendedHandle model);
    [LibraryImport(Library)] internal static partial int bart_extended_has_nonparametric_errors(ExtendedHandle model);
    [LibraryImport(Library)] internal static partial int bart_extended_num_samples(ExtendedHandle model);
    [LibraryImport(Library)] internal static partial int bart_extended_num_labels(ExtendedHandle model);
    [LibraryImport(Library)] internal static partial int bart_extended_num_linear_covariates(ExtendedHandle model);
    [LibraryImport(Library)] internal static partial int bart_extended_num_groups(ExtendedHandle model);
    [LibraryImport(Library)] internal static partial byte* bart_extended_label(ExtendedHandle model, int i);
    [LibraryImport(Library)] internal static partial byte* bart_extended_linear_covariate(ExtendedHandle model, int i);
    [LibraryImport(Library)] internal static partial byte* bart_extended_group(ExtendedHandle model, int i);
    [LibraryImport(Library)] internal static partial byte* bart_extended_random_intercepts(ExtendedHandle model);
    [LibraryImport(Library)] internal static partial int bart_extended_trees(ExtendedHandle model, nint* trees);
    [LibraryImport(Library)] internal static partial int bart_extended_predict(ExtendedHandle model, TableHandle data, double confLevel, int keepDraws, int numThreads, nint* results);
    [LibraryImport(Library)] internal static partial int bart_extended_convergence_diagnostics(ExtendedHandle model, nint training, int numRows, int* rows, double rhatThreshold, double gewekeFrac1, double gewekeFrac2, double gewekeZThreshold, int numThreads, nint* result);
    [LibraryImport(Library)] internal static partial int bart_extended_linear_part(ExtendedHandle model, nint* results);
    [LibraryImport(Library)] internal static partial int bart_extended_cutpoints(ExtendedHandle model, nint* results);
    [LibraryImport(Library)] internal static partial int bart_extended_error_density(ExtendedHandle model, double* grid, int numPoints, double confLevel, int numThreads, nint* results);
    [LibraryImport(Library)] internal static partial int bart_extended_aft_survival(ExtendedHandle model, TableHandle data, double* times, int numTimes, int logScale, double horizon, double confLevel, int keepDraws, int numThreads, nint* results);
    [LibraryImport(Library)] internal static partial int bart_extended_fit_results(ExtendedHandle model, nint* results);
    [LibraryImport(Library)] internal static partial int bart_extended_summary(ExtendedHandle model, byte* buffer, nuint* size);
    [LibraryImport(Library)] internal static partial int bart_extended_new_data_warning(ExtendedHandle model, TableHandle data, byte* buffer, nuint* size);
    [LibraryImport(Library)] internal static partial void bart_bcf_options_default(Options* options, nuint optionsSize, BcfOptions* bcfOptions, nuint bcfOptionsSize);
    [LibraryImport(Library)] internal static partial int bart_fit_bcf(TableHandle covariates, double* treatment, double* y, Options* options, BcfOptions* bcfOptions, int numThreads, delegate* unmanaged[Cdecl]<double, nint, int> progress, nint user, nint* model);
    [LibraryImport(Library)] internal static partial void bart_bcf_free(nint model);
    [LibraryImport(Library)] internal static partial int bart_bcf_serialize(BcfHandle model, byte* buffer, nuint* size);
    [LibraryImport(Library)] internal static partial int bart_bcf_deserialize(byte* buffer, nuint size, nint* model);
    [LibraryImport(Library)] internal static partial int bart_bcf_num_samples(BcfHandle model);
    [LibraryImport(Library)] internal static partial int bart_bcf_num_trees(BcfHandle model);
    [LibraryImport(Library)] internal static partial int bart_bcf_num_effect_trees(BcfHandle model);
    [LibraryImport(Library)] internal static partial int bart_bcf_estimated_propensity(BcfHandle model);
    [LibraryImport(Library)] internal static partial int bart_bcf_num_columns(BcfHandle model);
    [LibraryImport(Library)] internal static partial byte* bart_bcf_column_name(BcfHandle model, int column);
    [LibraryImport(Library)] internal static partial int bart_bcf_column_num_levels(BcfHandle model, int column);
    [LibraryImport(Library)] internal static partial byte* bart_bcf_column_level(BcfHandle model, int column, int level);
    [LibraryImport(Library)] internal static partial int bart_bcf_results(BcfHandle model, nint* results);
    [LibraryImport(Library)] internal static partial int bart_bcf_fit_results(BcfHandle model, nint* results);
    [LibraryImport(Library)] internal static partial int bart_bcf_effects(BcfHandle model, TableHandle covariates, double* propensityScores, double confLevel, int numThreads, nint* results);
    [LibraryImport(Library)] internal static partial int bart_bcf_fit_warning(BcfHandle model, byte* buffer, nuint* size);
    [LibraryImport(Library)] internal static partial int bart_bcf_summary_text(BcfHandle model, byte* buffer, nuint* size);
    [LibraryImport(Library)] internal static partial int bart_bcf_new_data_warning(BcfHandle model, TableHandle covariates, byte* buffer, nuint* size);

    [LibraryImport(Library)] internal static partial int bart_summary_values(ModelHandle model, double probRule, nint* results);
    [LibraryImport(Library)] internal static partial int bart_extended_summary_values(ExtendedHandle model, nint* results);
    [LibraryImport(Library)] internal static partial int bart_multiclass_summary_values(MulticlassHandle model, nint* results);
    [LibraryImport(Library)] internal static partial int bart_held_out_errors(ModelHandle model, TableHandle data, double* y, double probRule, int numThreads, nint* results);
    [LibraryImport(Library)] internal static partial int bart_extended_held_out_errors(ExtendedHandle model, TableHandle data, double* y, int numThreads, nint* results);
    [LibraryImport(Library)] internal static partial int bart_multiclass_held_out_errors(MulticlassHandle model, TableHandle data, int* y, int numThreads, nint* results);
    [LibraryImport(Library, StringMarshalling = StringMarshalling.Utf8)] internal static partial int bart_summary_with_held_out(string summary, nint heldOut, byte* buffer, nuint* size);
    [LibraryImport(Library)] internal static partial int bart_summarize_draws(double* draws, int n, int numDraws, double confLevel, double* result);
    [LibraryImport(Library, StringMarshalling = StringMarshalling.Utf8)] internal static partial int bart_extended_fit_messages(TableHandle data, Options* options, ExtendedOptions* extendedOptions, int ordinal, string? targetLevel, int integerResponse, byte* buffer, nuint* size);
    [LibraryImport(Library)] internal static partial int bart_bcf_fit_messages(BcfOptions* bcfOptions, byte* buffer, nuint* size);
    [LibraryImport(Library)] internal static partial int bart_build_info(byte* buffer, nuint* size);
    [LibraryImport(Library, StringMarshalling = StringMarshalling.Utf8)] internal static partial int bart_set_gpu(string choice);
    [LibraryImport(Library)] internal static partial int bart_gpu_status(byte* buffer, nuint* size);
    [LibraryImport(Library)] internal static partial int bart_gpu_devices(byte* buffer, nuint* size);
    [LibraryImport(Library)] internal static partial byte* bart_assumption_test_name(int test);
    [LibraryImport(Library)] internal static partial byte* bart_assumption_test_structure(int test);
    [LibraryImport(Library)] internal static partial int bart_check_homoskedasticity(ModelHandle model, TableHandle training, int* tests, int numTests, int numFolds, int numPermutations, int numTrees, int* seed, int numThreads, delegate* unmanaged[Cdecl]<double, nint, int> progress, nint user, nint* results);
    [LibraryImport(Library)] internal static partial int bart_check_independence(ModelHandle model, double* order, int* group, double* coordinates, int numCoordinates, int* tests, int numTests, int maxLag, int kNeighbors, int numPermutations, int bartPermutations, int numTrees, int* seed, int numThreads, delegate* unmanaged[Cdecl]<double, nint, int> progress, nint user, nint* results);
    [LibraryImport(Library)] internal static partial int bart_check_error_normality(ModelHandle model, nint* results);
    [LibraryImport(Library)] internal static partial long bart_results_num_texts(nint results, int i);
    [LibraryImport(Library)] internal static partial byte* bart_results_text(nint results, int i, long j);
    [LibraryImport(Library)] internal static partial void bart_check_options_default(CheckOptions* options, nuint size);
    [LibraryImport(Library)] internal static partial int bart_check_calibration(int modelType, nint model, nint training, CheckOptions* options, int numThreads, delegate* unmanaged[Cdecl]<double, nint, int> progress, nint user, nint* results);
    [LibraryImport(Library)] internal static partial int bart_log_predictive_density(int modelType, nint model, nint training, CheckOptions* options, int numThreads, delegate* unmanaged[Cdecl]<double, nint, int> progress, nint user, nint* results);
    [LibraryImport(Library)] internal static partial int bart_check_posterior_predictive(int modelType, nint model, nint training, CheckOptions* options, int numThreads, delegate* unmanaged[Cdecl]<double, nint, int> progress, nint user, nint* results);
    [LibraryImport(Library)] internal static partial int bart_check_survival_predictions(int modelType, nint model, nint training, CheckOptions* options, int numThreads, delegate* unmanaged[Cdecl]<double, nint, int> progress, nint user, nint* results);
    [LibraryImport(Library)] internal static partial int bart_check_causal_assumptions(int modelType, nint model, nint training, CheckOptions* options, int numThreads, delegate* unmanaged[Cdecl]<double, nint, int> progress, nint user, nint* results);
    [LibraryImport(Library)] internal static partial int bart_check_systematic_error_regions(int modelType, nint model, nint training, CheckOptions* options, int numThreads, delegate* unmanaged[Cdecl]<double, nint, int> progress, nint user, nint* results);
    [LibraryImport(Library)] internal static partial int bart_finish_posterior_predictive(nint unfinished, double* observed, double* replicated, int numFunctions, nint* results);
    [LibraryImport(Library)] internal static partial int bart_check_extrapolation(int modelType, nint model, nint training, CheckOptions* options, int numThreads, nint* results);
    [LibraryImport(Library)] internal static partial int bart_check_text(CheckHandle check, int digits, byte* buffer, nuint* size);
    [LibraryImport(Library)] internal static partial int bart_num_check_figures(CheckHandle check);
    [LibraryImport(Library)] internal static partial int bart_plot_check(CheckHandle check, int which, nint* figure);

    [LibraryImport(Library)] internal static partial int bart_multiclass_partial_dependence(MulticlassHandle model, TableHandle data, int feature, double* values, int numValues, int numThreads, double* result);
    [LibraryImport(Library)] internal static partial int bart_multiclass_inclusion(MulticlassHandle model, int countTrees, nint* results);
    [LibraryImport(Library)] internal static partial int bart_multiclass_permutation_test(TableHandle data, int* y, byte** classLabels, int numClasses, Options* options, MulticlassOptions* multiclassOptions, int* columns, int numColumns, int numPermutations, int numThreads, delegate* unmanaged[Cdecl]<double, nint, int> progress, nint user, double* fit, double* permutedFits, double* pValue);
    [LibraryImport(Library)] internal static partial int bart_plot_multiclass_partial_dependence(double* values, int numValues, double* averages, int numSamples, byte** classLabels, int numClasses, double confLevel, byte* feature, nint* figure);
    [LibraryImport(Library)] internal static partial int bart_plot_multiclass_var_importance(byte** features, double* mean, int numFeatures, int numPlot, nint* figure);
    [LibraryImport(Library)] internal static partial int bart_plot_multiclass_permutation_test(double fit, double* permutedFits, int numPermutations, double pValue, byte* title, nint* figure);
    [LibraryImport(Library)] internal static partial int bart_ordinal_k_fold_cv(TableHandle data, int* level, byte** labels, int numLabels, Options* options, ExtendedOptions* extendedOptions, NativeGrid* grid, int* fold, int numFolds, int loss, int numThreads, delegate* unmanaged[Cdecl]<double, nint, int> progress, nint user, nint* results);
    [LibraryImport(Library)] internal static partial int bart_fit_ordinal_cv(TableHandle data, int* level, byte** labels, int numLabels, Options* options, ExtendedOptions* extendedOptions, CvOptions* cvOptions, int numThreads, delegate* unmanaged[Cdecl]<double, nint, int> progress, nint user, nint* model, nint* stats);
    [LibraryImport(Library)] internal static partial int bart_ordinal_cv_messages(Options* options, ExtendedOptions* extendedOptions, CvOptions* cvOptions, nint stats, byte* buffer, nuint* size);
    [LibraryImport(Library)] internal static partial int bart_ordinal_permutation_test(TableHandle data, int* level, byte** labels, int numLabels, Options* options, ExtendedOptions* extendedOptions, int* columns, int numColumns, int numPermutations, int stopAfter, int numThreads, delegate* unmanaged[Cdecl]<double, nint, int> progress, nint user, double* fit, double* permutedFits, int* numDone, double* pValue);
    [LibraryImport(Library)] internal static partial int bart_ordinal_feature_names_of(TableHandle data, Options* options, ExtendedOptions* extendedOptions, byte* names, nuint* size);
    [LibraryImport(Library)] internal static partial int bart_ordinal_replicate_inclusion(TableHandle data, int* level, byte** labels, int numLabels, Options* options, ExtendedOptions* extendedOptions, int numReplicates, int countTrees, int numThreads, delegate* unmanaged[Cdecl]<double, nint, int> progress, nint user, nint* results);
    [LibraryImport(Library)] internal static partial int bart_ordinal_replicate_interactions(TableHandle data, int* level, byte** labels, int numLabels, Options* options, ExtendedOptions* extendedOptions, int numReplicates, int numThreads, delegate* unmanaged[Cdecl]<double, nint, int> progress, nint user, nint* results);
    [LibraryImport(Library)] internal static partial int bart_ordinal_select_variables(TableHandle data, int* level, byte** labels, int numLabels, Options* options, ExtendedOptions* extendedOptions, int numReplicates, int numPermutations, int numTrees, double alpha, int numThreads, delegate* unmanaged[Cdecl]<double, nint, int> progress, nint user, nint* results);
    [LibraryImport(Library)] internal static partial int bart_ordinal_select_variables_cv(TableHandle data, int* level, byte** labels, int numLabels, Options* options, ExtendedOptions* extendedOptions, int* fold, int numFolds, int numReplicates, int numPermutations, int numTrees, double alpha, int numTreesFinal, int numThreads, delegate* unmanaged[Cdecl]<double, nint, int> progress, nint user, nint* results);
    [LibraryImport(Library)] internal static partial int bart_ordinal_partial_dependence(ExtendedHandle model, TableHandle data, int feature, double* values, int numValues, int numThreads, nint* results);
    [LibraryImport(Library)] internal static partial int bart_plot_ordinal_permutation_test(double fit, double* permutedFits, int numPermutations, double pValue, byte* title, nint* figure);

    internal delegate int TextCall(byte* buffer, nuint* size);

    /// <summary>The content of a model file by a call that writes it into a buffer or, without one, its size.</summary>
    internal static byte[] BytesOf(TextCall call)
    {
        nuint size = 0;
        Check(call(null, &size));
        byte[] bytes = new byte[size];
        fixed (byte* buffer = bytes)
        {
            Check(call(buffer, &size));
        }
        return bytes;
    }

    internal delegate void TextsUse(byte** texts);

    /// <summary>Texts as C wants them, for the time of a call; the address is never null.</summary>
    internal static void WithTexts(string?[] texts, TextsUse use)
    {
        nint[] copies = new nint[texts.Length + 1];
        try
        {
            for (int i = 0; i < texts.Length; i++)
            {
                copies[i] = Marshal.StringToCoTaskMemUTF8(texts[i]);
            }
            fixed (nint* first = copies)
            {
                use((byte**)first);
            }
        }
        finally
        {
            Array.ForEach(copies, Marshal.FreeCoTaskMem);
        }
    }

    /// <summary>The text of a call that writes it into a buffer or, without one, its size with the null at its end.</summary>
    internal static string TextOf(TextCall call)
    {
        nuint size = 0;
        Check(call(null, &size));
        byte[] text = new byte[size];
        fixed (byte* to = text)
        {
            Check(call(to, &size));
        }
        return System.Text.Encoding.UTF8.GetString(text, 0, text.Length - 1);
    }

    /// <summary>Prints R's messages, if asked for. The last line may lack its end, as R goes on with it.</summary>
    internal static void Message(bool verbose, TextCall call)
    {
        string text = verbose ? TextOf(call) : "";
        Console.Out.Write(text.Length == 0 || text.EndsWith('\n') ? text : text + "\n");
    }

    /// <summary>Prints R's warning, if it is asked for and there is one.</summary>
    internal static void Warning(bool verbose, TextCall call)
    {
        string text = verbose ? TextOf(call) : "";
        if (text.Length > 0)
        {
            Console.Error.WriteLine("Warning: " + text.TrimEnd());
        }
    }

    internal static string? Text(byte* s) => Marshal.PtrToStringUTF8((nint)s);

    /// <summary>Turns a bad status of a function that cannot take long into an exception</summary>
    internal static void Check(int status) => Check(status, null, default);

    private static void Check(int status, Exception? thrown, CancellationToken cancel)
    {
        if (status == Ok)
        {
            return;
        }
        string message = Text(bart_last_error()) ?? "";
        throw thrown ?? status switch
        {
            Invalid => new ArgumentException(message),
            Interrupted => new OperationCanceledException(message, cancel),
            _ => new BartException(message),
        };
    }

    /// <summary>A call that a token can stop and that may tell its progress. C gets a handle to this object.</summary>
    internal sealed class Run(IProgress<double>? progress, CancellationToken cancel)
    {
        [ThreadStatic] private static nint current;
        private Exception? thrown;

        internal delegate* unmanaged[Cdecl]<double, nint, int> Progress => progress == null ? null : &OnProgress;

        internal delegate int Call(nint user);

        internal void Make(Call call)
        {
            cancel.ThrowIfCancellationRequested();
            GCHandle self = GCHandle.Alloc(this);
            nint outer = current; // not 0 in a call from the progress function of another one
            try
            {
                current = GCHandle.ToIntPtr(self);
                bart_set_interrupt(&OnAsked, current);
                Check(call(current), thrown, cancel);
            }
            finally
            {
                current = outer;
                bart_set_interrupt(outer == 0 ? null : &OnAsked, outer);
                self.Free();
            }
        }

        // No exception may leave these two: the process would end.
        [UnmanagedCallersOnly(CallConvs = [typeof(CallConvCdecl)])]
        private static int OnAsked(nint user) => ((Run)GCHandle.FromIntPtr(user).Target!).Cancelled ? 1 : 0;

        [UnmanagedCallersOnly(CallConvs = [typeof(CallConvCdecl)])]
        private static int OnProgress(double share, nint user)
        {
            Run run = (Run)GCHandle.FromIntPtr(user).Target!;
            try
            {
                run.Report(share);
                return run.Cancelled ? 1 : 0;
            }
            catch (Exception e)
            {
                run.thrown = e;
                return 1;
            }
        }

        private bool Cancelled => cancel.IsCancellationRequested;

        private void Report(double share) => progress!.Report(share);
    }

    /// <summary>A bart_table</summary>
    internal sealed class TableHandle : SafeHandle
    {
        public TableHandle(int numRows) : base(0, true)
        {
            SetHandle(bart_table_new(numRows));
            if (IsInvalid)
            {
                throw new BartException(Text(bart_last_error()) ?? "");
            }
        }

        public override bool IsInvalid => handle == 0;

        protected override bool ReleaseHandle()
        {
            bart_table_free(handle);
            return true;
        }
    }

    /// <summary>A bart_model. It is freed when it is disposed of and no call uses it.</summary>
    internal sealed class ModelHandle : SafeHandle
    {
        public ModelHandle(nint model) : base(0, true) => SetHandle(model);

        public override bool IsInvalid => handle == 0;

        protected override bool ReleaseHandle()
        {
            bart_free(handle);
            return true;
        }
    }

    /// <summary>A bart_wrapper. It is freed when it is disposed of and no call uses it.</summary>
    internal sealed class WrapperHandle : SafeHandle
    {
        public WrapperHandle(nint model) : base(0, true) => SetHandle(model);

        public override bool IsInvalid => handle == 0;

        protected override bool ReleaseHandle()
        {
            bart_wrapper_free(handle);
            return true;
        }
    }

    /// <summary>A bart_multiclass. It is freed when it is disposed of and no call uses it.</summary>
    internal sealed class MulticlassHandle : SafeHandle
    {
        public MulticlassHandle(nint model) : base(0, true) => SetHandle(model);

        public override bool IsInvalid => handle == 0;

        protected override bool ReleaseHandle()
        {
            bart_multiclass_free(handle);
            return true;
        }
    }

    /// <summary>A bart_build. It is freed when it is disposed of and no call uses it, without waiting for its thread.</summary>
    internal sealed class BuildHandle : SafeHandle
    {
        public BuildHandle(nint build) : base(0, true) => SetHandle(build);

        public override bool IsInvalid => handle == 0;

        protected override bool ReleaseHandle()
        {
            bart_build_free(handle);
            return true;
        }
    }

    /// <summary>A bart_extended. It is freed when it is disposed of and no call uses it.</summary>
    internal sealed class ExtendedHandle : SafeHandle
    {
        public ExtendedHandle(nint model) : base(0, true) => SetHandle(model);

        public override bool IsInvalid => handle == 0;

        protected override bool ReleaseHandle()
        {
            bart_extended_free(handle);
            return true;
        }
    }

    /// <summary>A bart_bcf. It is freed when it is disposed of and no call uses it.</summary>
    internal sealed class BcfHandle : SafeHandle
    {
        public BcfHandle(nint model) : base(0, true) => SetHandle(model);

        public override bool IsInvalid => handle == 0;

        protected override bool ReleaseHandle()
        {
            bart_bcf_free(handle);
            return true;
        }
    }

    /// <summary>The bart_results of a check of a fitted model</summary>
    internal sealed class CheckHandle : SafeHandle
    {
        public CheckHandle(nint results) : base(0, true) => SetHandle(results);

        public override bool IsInvalid => handle == 0;

        protected override bool ReleaseHandle()
        {
            bart_results_free(handle);
            return true;
        }
    }

    /// <summary>A bart_figure</summary>
    internal sealed class FigureHandle : SafeHandle
    {
        public FigureHandle(nint figure) : base(0, true) => SetHandle(figure);

        public override bool IsInvalid => handle == 0;

        protected override bool ReleaseHandle()
        {
            bart_figure_free(handle);
            return true;
        }
    }
}
