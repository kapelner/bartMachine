namespace BartMachine;

/// <summary>The list that R's <c>summary()</c> returns, whose text <c>Summary()</c> of the model gives.</summary>
/// <param name="Version">The version of the engine.</param>
/// <param name="PredType">"regression", "classification", "ordinal" or "multiclass".</param>
/// <param name="RhatOf">What "rhat" is of: "f(x)", the largest split R-hat at 50 training rows (NaN for a loaded model); null for ordinal and multiclass models, which have none.</param>
/// <param name="Classes">Multiclass: the classes; else empty.</param>
/// <param name="MulticlassMethod">Multiclass: the method by R's name; else null.</param>
/// <param name="Values">The numbers by R's names: "n", "p", "num_trees", "num_burn_in", "num_samples", "num_chains", "thin", "time_to_build" (seconds),
/// "use_missing_data", "rhat", "sampling_error" (that of the mean prediction, as a share of the variance of the response; NaN with one chain, a censored response or a loaded model), "k" (if it was sampled: mean and 95% interval); regression: "sig_sq_est", "sigsq_mean"
/// (of a heteroskedastic model NaN, and then "noise_sd_min", "noise_sd_median", "noise_sd_max": the smallest, median and largest posterior mean of s(x), the standard deviation of the noise, over the training rows),
/// "L1_err", "L2_err", "rmse", "PseudoRsq",
/// "normality_p_val", "zero_mean_p_val" (of a quantile instead of these from "L1_err" on "quantile", "prior_k", "check_loss", "PseudoR1", "share_below"); classification: "confusion_matrix", "misclassification_error"; with <see cref="HeldOutData"/> the held-out errors. NaN is R's NA. What the model does not know, as a loaded
/// one its fit to the training data, is not there.</param>
public sealed record SummaryValues(string Version, string PredType, string? RhatOf, IReadOnlyList<string> Classes, string? MulticlassMethod, NamedArrays Values)
{
    internal static SummaryValues Of(string predType, NamedArrays values) => new(Bart.EngineVersion, predType,
        predType is "regression" or "classification" ? "f(x)" : null, [], null, values);

    internal Glance Glance()
    {
        double? Number(string name) => Values.TryGetValue(name, out NamedArray? a) && !double.IsNaN(a.Values[0]) ? a.Values[0] : null;
        int Count(string name) => (int)Values.Scalar(name);
        return new Glance(PredType, (int?)Number("n"), Count("p"), Count("num_trees"), Count("num_samples"), Count("num_chains"), Number("rhat"),
            PredType == "regression" && Number("quantile") == null && Number("sigsq_mean") is double s ? Math.Sqrt(s) : null, Number("rmse"), Number("PseudoRsq"),
            Number("quantile"), Number("check_loss"), Number("PseudoR1"),
            Number("noise_sd_min"), Number("noise_sd_median"), Number("noise_sd_max"), Number("misclassification_error"));
    }
}

/// <summary>The size, fit and convergence of a model in one row, R's <c>generics::glance()</c>. Null stands for what does not apply or is not known, as the fit to
/// the training data of a loaded model.</summary>
/// <param name="PredType">"regression", "classification" or "ordinal".</param>
/// <param name="Nobs">The number of training rows.</param>
/// <param name="NumPredictors">The number of features.</param>
/// <param name="NumTrees">The number of trees.</param>
/// <param name="NumSamples">The number of posterior draws.</param>
/// <param name="NumChains">The number of chains.</param>
/// <param name="Rhat">The largest split R-hat of f(x) at 50 training rows; null for a loaded model.</param>
/// <param name="Sigma">Regression: the square root of the posterior mean of sigma^2; null for a heteroskedastic model.</param>
/// <param name="Rmse">Regression: the in-sample root mean squared error.</param>
/// <param name="RSquared">Regression: the in-sample pseudo-R^2 (R's <c>r.squared</c>).</param>
/// <param name="Quantile">The quantile that the model is of (<see cref="BartOptions.Quantile"/>), for which the three above are null.</param>
/// <param name="CheckLoss">Of such a model: the in-sample mean check loss.</param>
/// <param name="PseudoR1">Of such a model: the in-sample pseudo R^1 (R's <c>pseudo.r1</c>).</param>
/// <param name="NoiseSdMin">Of a heteroskedastic model: the smallest posterior mean of s(x), the standard deviation of the noise, over the training rows.</param>
/// <param name="NoiseSdMedian">The median of them.</param>
/// <param name="NoiseSdMax">The largest of them.</param>
/// <param name="MisclassificationError">Classification and ordinal: the in-sample share of errors.</param>
public sealed record Glance(string PredType, int? Nobs, int NumPredictors, int NumTrees, int NumSamples, int NumChains, double? Rhat, double? Sigma, double? Rmse,
    double? RSquared, double? Quantile, double? CheckLoss, double? PseudoR1, double? NoiseSdMin, double? NoiseSdMedian, double? NoiseSdMax,
    double? MisclassificationError);

/// <summary>How much the trees of a model use a feature, a row of <see cref="BartModel.Tidy"/>.</summary>
/// <param name="Term">The feature.</param>
/// <param name="InclusionProportion">Its share of the splits, or of the trees that split on a feature.</param>
/// <param name="Count">The splits, or the trees, over all draws.</param>
public sealed record FeatureUse(string Term, double InclusionProportion, long Count);

/// <summary>An average causal effect, a row of <see cref="WrapperModel.Tidy"/>.</summary>
/// <param name="Term">"ATE", "ATT" or "ATC".</param>
/// <param name="Estimate">The posterior mean.</param>
/// <param name="StdError">The posterior standard deviation.</param>
/// <param name="ConfLow">The lower end of the credible interval.</param>
/// <param name="ConfHigh">Its upper end.</param>
/// <param name="N">The number of units averaged.</param>
public sealed record AverageEffect(string Term, double Estimate, double StdError, double ConfLow, double ConfHigh, int N)
{
    internal static unsafe IReadOnlyList<AverageEffect> Of(NamedArrays s, double confLevel)
    {
        if (!s.ContainsKey("att_draws"))
        {
            throw new ArgumentException("Tidy() needs a model that was fitted in this program: a file does not hold the draws of its average effects");
        }
        string[] terms = ["ATE", "ATT", "ATC"];
        // the ate_draws of a causal forest are over all units; R summarizes those over the units of its averages
        double[][] draws = [s.Vector(s.ContainsKey("averaged_ate_draws") ? "averaged_ate_draws" : "ate_draws"), s.Vector("att_draws"), s.Vector("atc_draws")];
        int numDraws = draws[0].Length;
        double[] rows = new double[3 * numDraws], v = new double[12], n = s.Vector("num_averaged");
        for (int i = 0; i < rows.Length; i++)
        {
            rows[i] = draws[i % 3][i / 3];
        }
        fixed (double* from = rows, to = v)
        {
            Native.Check(Native.bart_summarize_draws(from, 3, numDraws, confLevel, to));
        }
        return terms.Select((term, i) => new AverageEffect(term, v[i], v[3 + i], v[6 + i], v[9 + i], (int)n[i])).ToArray();
    }
}

/// <summary>What a causal model says of a training row, a row of <see cref="WrapperModel.Augment"/>: the columns that R's <c>augment()</c> adds.</summary>
/// <param name="Treatment">The treatment of the unit.</param>
/// <param name="Fitted">The mean response under this treatment.</param>
/// <param name="Mu0">The mean response without the treatment.</param>
/// <param name="Mu1">The mean response with it.</param>
/// <param name="Cate">The posterior mean of the unit's effect.</param>
/// <param name="CateSd">Its posterior standard deviation.</param>
/// <param name="CateLower">The lower end of its credible interval.</param>
/// <param name="CateUpper">The upper end.</param>
/// <param name="Flagged">Whether the overlap rule flags the unit.</param>
public sealed record UnitEffect(double Treatment, double Fitted, double Mu0, double Mu1, double Cate, double CateSd, double CateLower, double CateUpper, bool Flagged)
{
    internal static IReadOnlyList<UnitEffect> Of(NamedArrays fit, IReadOnlyList<double> treatment)
    {
        ArgumentNullException.ThrowIfNull(treatment);
        if (!fit.ContainsKey("mu_0"))
        {
            throw new ArgumentException("Augment() needs a model that was fitted in this program: a loaded model does not know its training rows");
        }
        double[] mu0 = fit.Vector("mu_0"), mu1 = fit.Vector("mu_1"), cate = fit.Vector("cate_mean"), sd = fit.Vector("cate_sd"), lower = fit.Vector("cate_lower"),
            upper = fit.Vector("cate_upper"), flagged = fit.Vector("flagged");
        if (treatment.Count != mu0.Length)
        {
            throw new ArgumentException($"the treatment has {treatment.Count} values, the training data {mu0.Length} rows");
        }
        return mu0.Select((_, i) => new UnitEffect(treatment[i], treatment[i] == 1 ? mu1[i] : mu0[i], mu0[i], mu1[i], cate[i], sd[i], lower[i], upper[i],
            flagged[i] != 0)).ToArray();
    }
}
