package io.github.kapelner.bartmachine;

/**
 * The prior of nonparametric errors (R's {@code error_prior}), for {@link BartOptions.Builder#errorPrior}. A part that is null is not given and has the value of George et al.
 * (2019). The errors are a Dirichlet-process mixture of normals; {@link BartOptions#nu()} and {@link BartOptions#q()} are not used with them.
 *
 * @param nu the degrees of freedom of the prior of the variance of a cluster (10); above 2
 * @param q the probability that this variance is below the rough estimate of the error variance (0.95)
 * @param meanScale the scale of the means of the clusters is the largest residual of the linear regression divided by this (10)
 * @param maxClusters the prior of the concentration reaches up to the value with which about so many clusters are the most likely number (a tenth of the number of rows,
 *     rounded down, at least 2)
 * @param power the power of that prior (0.5)
 * @param concentration a fixed concentration (not given: it is sampled)
 */
public record ErrorPrior(Double nu, Double q, Double meanScale, Integer maxClusters, Double power, Double concentration) {
    /**
     * No part given.
     *
     * @return the defaults
     */
    public static ErrorPrior defaults() {
        return new ErrorPrior(null, null, null, null, null, null);
    }

    /**
     * The same prior with other degrees of freedom.
     *
     * @param nu above 2
     * @return the prior
     */
    public ErrorPrior withNu(double nu) {
        return new ErrorPrior(nu, q, meanScale, maxClusters, power, concentration);
    }

    /**
     * The same prior with another probability that the variance of a cluster is below the rough estimate.
     *
     * @param q between 0 and 1
     * @return the prior
     */
    public ErrorPrior withQ(double q) {
        return new ErrorPrior(nu, q, meanScale, maxClusters, power, concentration);
    }

    /**
     * The same prior with another scale of the means of the clusters.
     *
     * @param meanScale positive; larger is a smaller scale
     * @return the prior
     */
    public ErrorPrior withMeanScale(double meanScale) {
        return new ErrorPrior(nu, q, meanScale, maxClusters, power, concentration);
    }

    /**
     * The same prior with another number of clusters.
     *
     * @param maxClusters at least 2
     * @return the prior
     */
    public ErrorPrior withMaxClusters(int maxClusters) {
        return new ErrorPrior(nu, q, meanScale, maxClusters, power, concentration);
    }

    /**
     * The same prior with another power.
     *
     * @param power not negative
     * @return the prior
     */
    public ErrorPrior withPower(double power) {
        return new ErrorPrior(nu, q, meanScale, maxClusters, power, concentration);
    }

    /**
     * The same prior with a fixed concentration.
     *
     * @param concentration positive
     * @return the prior
     */
    public ErrorPrior withConcentration(double concentration) {
        return new ErrorPrior(nu, q, meanScale, maxClusters, power, concentration);
    }
}
