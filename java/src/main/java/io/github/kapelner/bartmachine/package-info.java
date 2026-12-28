/**
 * Bayesian Additive Regression Trees (BART): a sum of many small regression trees with a prior that keeps each of them weak, fitted by Markov
 * chain Monte Carlo. The draws from the posterior distribution give predictions with intervals, and need little tuning.
 *
 * <p>Put the predictors into a {@link io.github.kapelner.bartmachine.DataTable}, fit a {@link io.github.kapelner.bartmachine.BartModel}, and
 * ask it for predictions:
 *
 * {@snippet lang=java :
 * DataTable x = DataTable.builder().numbers("age", age).factor("region", region).build();
 * BartOptions options = BartOptions.builder().numChains(4).seed(1).build();
 * try (BartModel model = Bart.bartMachine(x, Response.numeric(y), options)) {
 *     double[] mean = model.predict(x);
 *     Intervals future = model.calcPredictionIntervals(x, 0.95);
 * }
 * }
 *
 * <p>{@link io.github.kapelner.bartmachine.Bart} has what builds many models: cross-validation, the choice of the settings by it (R's
 * {@code bartMachineCV()}), the permutation test and variable selection. {@link io.github.kapelner.bartmachine.RunOptions#withVerbose} prints R's
 * messages and warnings.
 *
 * <p>{@link io.github.kapelner.bartmachine.WrapperModel} has the models built on BART fits: causal effects, survival, competing risks,
 * recurrent events, hurdle models and counts; {@link io.github.kapelner.bartmachine.MulticlassModel} models three or more classes,
 * {@link io.github.kapelner.bartmachine.ExtendedModel} has linear covariates, random intercepts, censored and ordinal responses and heteroskedastic
 * noise, and {@link io.github.kapelner.bartmachine.BcfModel} is a Bayesian causal forest.
 * {@link io.github.kapelner.bartmachine.Bart#bartMachineLoad(java.nio.file.Path)} reads a model file of any kind.
 *
 * <h2>Guide and vignette</h2>
 * The <a href="https://github.com/kapelner/bartMachine/blob/master/java/docs/guide.md">guide</a> is a short introduction, and the
 * <a href="https://github.com/kapelner/bartMachine/blob/master/java/docs/vignette.md">vignette</a> is the counterpart of the vignette of the R
 * package: every example of R's article, with the same data and seeds, in Java, and the same numbers.
 *
 * <h2>The native library</h2>
 * All computation is done by a C++ library that this package calls through {@link java.lang.foreign}. It is looked for in this order: the file
 * that the environment variable {@code BARTMACHINE_LIBRARY} names, the copy for this platform in the jar, the library path of the system. Start
 * Java with {@code --enable-native-access=ALL-UNNAMED} (or {@code =io.github.kapelner.bartmachine} if the jar is on the module path): without it
 * Java 24 and later print a warning, and a later Java will refuse.
 *
 * <h2>Missing values</h2>
 * {@code NaN} in numbers and {@code null} in factors are missing values. They are an error unless
 * {@link io.github.kapelner.bartmachine.BartOptions.Builder#useMissingData(boolean)} is set.
 *
 * <h2>Stopping</h2>
 * Every call stops within about 0.1 seconds when its thread is {@linkplain java.lang.Thread#interrupt() interrupted}, and throws
 * {@link io.github.kapelner.bartmachine.BartInterruptedException}. Cancelling a {@link java.util.concurrent.Future} does that.
 *
 * <h2>Reproducible results</h2>
 * With a seed and a number of chains, results are the same for any number of threads and on every platform, and the same as those of bartMachine's
 * packages for other languages.
 */
package io.github.kapelner.bartmachine;
