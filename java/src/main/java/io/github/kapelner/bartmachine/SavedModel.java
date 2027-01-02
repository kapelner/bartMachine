package io.github.kapelner.bartmachine;

import java.io.IOException;
import java.nio.file.Path;

/**
 * A model that can be saved in bartMachine's model file, which the packages of every language and R's {@code bart_machine_load()} read.
 * {@link Bart#bartMachineLoad(Path)} returns the right one for a file:
 *
 * {@snippet lang=java :
 * switch (Bart.bartMachineLoad(file)) {
 *     case BartModel model -> System.out.println(model.numTrees());
 *     case WrapperModel model -> System.out.println(model.summary());
 *     case MulticlassModel model -> System.out.println(model.classLabels());
 *     case ExtendedModel model -> System.out.println(model.labels());
 *     case BcfModel model -> System.out.println(model.summary());
 * }
 * }
 */
public sealed interface SavedModel extends AutoCloseable permits BartModel, WrapperModel, MulticlassModel, ExtendedModel, BcfModel {
    /**
     * Which kind of model it is.
     *
     * @return the kind
     */
    ModelKind kind();

    /**
     * The content of the file that {@link #bartMachineSave(Path)} writes.
     *
     * @return the bytes
     */
    byte[] toBytes();

    /**
     * Saves the model in a file.
     *
     * @param file the file
     * @throws IOException if the file cannot be written
     */
    void bartMachineSave(Path file) throws IOException;

    /** Frees the model's memory. Closing it again does nothing. */
    @Override
    void close();

    // The checks of fitted models: every kind of model has them, and the engine refuses the kinds that a check is not for, with R's reasons.

    /**
     * R's {@code check_calibration()}: whether the predictive distributions fit the responses of rows that the model did not see: the folds of the training data, or new data. For numbers it tests
     * the probability integral transform and gives the coverage of the prediction intervals, for classes it compares the predicted probabilities with the shares observed. Of regressions,
     * classifications, ordinal, multiclass, count and hurdle models, not of quantiles.
     * The tests but {@code coverage} are averages over the records: prediction intervals that are too wide for small
     * predictions and too narrow for large ones can pass them. {@code coverage} and the table {@code
     * coverageByPrediction} look at groups of records by the size of the held-out prediction (4, {@code numGroups}):
     * whether the 90% intervals ({@code coverageLevel}) contain 90% of the responses in each. If they do not, fit a
     * heteroskedastic model, whose intervals follow the noise.
     *
     * @param training the data the model was fitted to, as for the fit; null is possible with new data, as for a loaded model
     * @param options {@code newData}, {@code newY}, {@code newExposure}, {@code newYUpper}, {@code kFolds}, {@code foldsVec}, {@code numBins}, {@code numGroups}, {@code coverageLevel}, {@code confLevel}, {@code seed}, {@code plot}
     * @param run the number of threads and the progress function
     * @return the check
     * @throws IllegalArgumentException if the check does not support the model or an argument is wrong, with R's reason
     */
    default ModelCheck checkCalibration(DataTable training, CheckOptions options, RunOptions run) {
        return ModelCheck.calibration(this, training, options, run);
    }

    /**
     * {@link #checkCalibration(DataTable, CheckOptions, RunOptions)} with R's defaults and a thread per processor.
     *
     * @param training the data the model was fitted to
     * @return the check
     */
    default ModelCheck checkCalibration(DataTable training) {
        return checkCalibration(training, CheckOptions.defaults(), RunOptions.defaults());
    }

    /**
     * R's {@code log_predictive_density()}: the log density of the responses of rows that the model did not see, a measure to compare models with; larger is better. Of the models that
     * {@link #checkCalibration} takes.
     *
     * @param training the data the model was fitted to, as for the fit; null is possible with new data, as for a loaded model
     * @param options {@code newData}, {@code newY}, {@code newExposure}, {@code newYUpper}, {@code kFolds}, {@code foldsVec}, {@code seed}
     * @param run the number of threads and the progress function
     * @return the check
     * @throws IllegalArgumentException if the check does not support the model or an argument is wrong, with R's reason
     */
    default ModelCheck logPredictiveDensity(DataTable training, CheckOptions options, RunOptions run) {
        return ModelCheck.density(this, training, options, run);
    }

    /**
     * {@link #logPredictiveDensity(DataTable, CheckOptions, RunOptions)} with R's defaults and a thread per processor.
     *
     * @param training the data the model was fitted to
     * @return the check
     */
    default ModelCheck logPredictiveDensity(DataTable training) {
        return logPredictiveDensity(training, CheckOptions.defaults(), RunOptions.defaults());
    }

    /**
     * R's {@code check_posterior_predictive()}: whether statistics of the responses are like those of responses that the model simulates. Of regressions, counts and hurdle models without
     * censored responses. The statistics can be your own functions ({@link CheckOptions.Builder#statistic(String, java.util.function.ToDoubleFunction)}).
     *
     * @param training the data the model was fitted to, as for the fit; a loaded model is refused
     * @param options {@code statistics}, {@code predictions}, {@code kFolds}, {@code foldsVec}, {@code numDraws}, {@code confLevel}, {@code seed}, {@code plot}
     * @param run the number of threads and the progress function
     * @return the check
     * @throws IllegalArgumentException if the check does not support the model or an argument is wrong, with R's reason
     */
    default ModelCheck checkPosteriorPredictive(DataTable training, CheckOptions options, RunOptions run) {
        return ModelCheck.predictive(this, training, options, run);
    }

    /**
     * {@link #checkPosteriorPredictive(DataTable, CheckOptions, RunOptions)} with R's defaults and a thread per processor.
     *
     * @param training the data the model was fitted to
     * @return the check
     */
    default ModelCheck checkPosteriorPredictive(DataTable training) {
        return checkPosteriorPredictive(training, CheckOptions.defaults(), RunOptions.defaults());
    }

    /**
     * R's {@code check_survival_predictions()}: discrimination, calibration by groups of risk and Brier scores of predicted survival. Of survival models with one type of event and of regressions
     * of times with right-censored ones.
     *
     * @param training the data the model was fitted to, as for the fit; null is possible with new data, as for a loaded model
     * @param options {@code newData}, {@code newTime}, {@code newEvent}, {@code times}, {@code numGroups}, {@code logScale}, {@code kFolds}, {@code foldsVec}, {@code confLevel}, {@code seed},
     *     {@code plot}
     * @param run the number of threads and the progress function
     * @return the check
     * @throws IllegalArgumentException if the check does not support the model or an argument is wrong, with R's reason
     */
    default ModelCheck checkSurvivalPredictions(DataTable training, CheckOptions options, RunOptions run) {
        return ModelCheck.survival(this, training, options, run);
    }

    /**
     * {@link #checkSurvivalPredictions(DataTable, CheckOptions, RunOptions)} with R's defaults and a thread per processor.
     *
     * @param training the data the model was fitted to
     * @return the check
     */
    default ModelCheck checkSurvivalPredictions(DataTable training) {
        return checkSurvivalPredictions(training, CheckOptions.defaults(), RunOptions.defaults());
    }

    /**
     * R's {@code check_causal_assumptions()}: the overlap of the propensity scores, the balance of the covariates before and after weighting, and how strong an unmeasured confounder would have to be
     * to explain the effect. Of causal models and Bayesian causal forests.
     *
     * @param training the covariates the model was fitted to, as for the fit; a loaded model is refused
     * @param options {@code estimand}, {@code propensity}, {@code kFolds}, {@code foldsVec}, {@code confLevel}, {@code seed}, {@code plot}
     * @param run the number of threads and the progress function
     * @return the check
     * @throws IllegalArgumentException if the check does not support the model or an argument is wrong, with R's reason
     */
    default ModelCheck checkCausalAssumptions(DataTable training, CheckOptions options, RunOptions run) {
        return ModelCheck.causal(this, training, options, run);
    }

    /**
     * {@link #checkCausalAssumptions(DataTable, CheckOptions, RunOptions)} with R's defaults and a thread per processor.
     *
     * @param training the data the model was fitted to
     * @return the check
     */
    default ModelCheck checkCausalAssumptions(DataTable training) {
        return checkCausalAssumptions(training, CheckOptions.defaults(), RunOptions.defaults());
    }

    /**
     * R's {@code check_systematic_error_regions()}: searches for regions of the predictors in which the errors of prediction do not average to zero. Of regressions, classifications of two classes, counts and
     * hurdle models; with censored responses only at new data.
     *
     * @param training the data the model was fitted to, as for the fit; null is possible with new data, as for a loaded model
     * @param options {@code newData}, {@code newY}, {@code newExposure}, {@code searchIn}, {@code maxDepth}, {@code minSize}, {@code numSignFlips}, {@code kFolds}, {@code foldsVec},
     *     {@code confLevel}, {@code seed}, {@code plot}
     * @param run the number of threads and the progress function
     * @return the check
     * @throws IllegalArgumentException if the check does not support the model or an argument is wrong, with R's reason
     */
    default ModelCheck checkSystematicErrorRegions(DataTable training, CheckOptions options, RunOptions run) {
        return ModelCheck.regions(this, training, options, run);
    }

    /**
     * {@link #checkSystematicErrorRegions(DataTable, CheckOptions, RunOptions)} with R's defaults and a thread per processor.
     *
     * @param training the data the model was fitted to
     * @return the check
     */
    default ModelCheck checkSystematicErrorRegions(DataTable training) {
        return checkSystematicErrorRegions(training, CheckOptions.defaults(), RunOptions.defaults());
    }

    /**
     * R's {@code check_extrapolation()}: which rows of new data are so unlike the training data that their predictions are extrapolations. Of regressions, classifications, ordinal and multiclass
     * models.
     *
     * @param training the data the model was fitted to, as for the fit; a loaded model is refused
     * @param newData the rows to check
     * @param plot whether the result has R's figure
     * @param run the number of threads; this check has no progress to tell
     * @return the check
     * @throws IllegalArgumentException if the check does not support the model or an argument is wrong, with R's reason
     */
    default ModelCheck checkExtrapolation(DataTable training, DataTable newData, boolean plot, RunOptions run) {
        return ModelCheck.extrapolation(this, training, newData, plot, run);
    }

    /**
     * {@link #checkExtrapolation(DataTable, DataTable, boolean, RunOptions)} with the figure and a thread per processor.
     *
     * @param training the data the model was fitted to
     * @param newData the rows to check
     * @return the check
     */
    default ModelCheck checkExtrapolation(DataTable training, DataTable newData) {
        return checkExtrapolation(training, newData, true, RunOptions.defaults());
    }
}
