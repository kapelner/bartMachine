package io.github.kapelner.bartmachine;

import static java.lang.foreign.ValueLayout.ADDRESS;
import static java.lang.foreign.ValueLayout.JAVA_DOUBLE;
import static java.lang.foreign.ValueLayout.JAVA_INT;

import java.lang.foreign.Arena;
import java.lang.foreign.MemoryLayout.PathElement;
import java.lang.foreign.MemorySegment;
import java.util.List;

/** The settings of a {@link MulticlassModel} besides those of its fits ({@link BartOptions}). The defaults are the engine's. */
public final class MulticlassOptions {
    /** How the classes are modelled. */
    public enum Method {
        /** K - 1 sequential binary probit models. */
        SEQUENTIAL,
        /** The multinomial probit with independent utilities (R's default). */
        PROBIT_INDEPENDENT,
        /** The multinomial probit with correlated utilities and their covariance. */
        PROBIT,
        /** Multinomial logistic regression (Murray 2021), which takes no drawn {@code k}, warm start or dispersed starts. */
        LOGIT
    }

    private static final long SIZE = Native.MULTICLASS_OPTIONS.byteSize();

    private final MemorySegment values;
    private final List<String> classOrder;
    private final String referenceClass;

    private MulticlassOptions(Builder b) {
        values = Arena.ofAuto().allocate(Native.MULTICLASS_OPTIONS);
        values.copyFrom(b.values);
        classOrder = b.classOrder;
        referenceClass = b.referenceClass;
    }

    /**
     * The settings that the engine starts from.
     *
     * @return the defaults
     */
    public static MulticlassOptions defaults() {
        return builder().build();
    }

    /**
     * Starts from the defaults.
     *
     * @return a builder
     */
    public static Builder builder() {
        MemorySegment values = Arena.ofAuto().allocate(Native.MULTICLASS_OPTIONS);
        Native.get(() -> {
            Native.MULTICLASS_OPTIONS_DEFAULT.invokeExact(values, SIZE);
            return null;
        });
        return new Builder(values);
    }

    private static long at(String name) {
        return Native.MULTICLASS_OPTIONS.byteOffset(PathElement.groupElement(name));
    }

    /**
     * The method.
     *
     * @return the method
     */
    public Method multiclassMethod() {
        return Method.values()[values.get(JAVA_INT, at("method"))];
    }

    /** The struct for a call with these classes, in the order of their codes. */
    MemorySegment forCall(List<String> classes, Arena arena) {
        MemorySegment m = arena.allocate(Native.MULTICLASS_OPTIONS);
        m.copyFrom(values);
        if (classOrder != null) {
            m.set(ADDRESS, at("class_order"), arena.allocateFrom(JAVA_INT, classOrder.stream().mapToInt(c -> code(classes, c)).toArray()));
            m.set(JAVA_INT, at("num_class_order"), classOrder.size());
        }
        if (referenceClass != null) {
            m.set(JAVA_INT, at("reference_class"), code(classes, referenceClass));
        }
        return m;
    }

    private static int code(List<String> classes, String label) {
        int at = classes.indexOf(label);
        if (at < 0) {
            throw new IllegalArgumentException("\"" + label + "\" is not a class of the response");
        }
        return at;
    }

    /** Changes settings. */
    public static final class Builder {
        private final MemorySegment values;
        private List<String> classOrder;
        private String referenceClass;

        private Builder(MemorySegment values) {
            this.values = values;
        }

        /**
         * The method.
         *
         * @param multiclassMethod the method
         * @return this builder
         */
        public Builder multiclassMethod(Method multiclassMethod) {
            values.set(JAVA_INT, at("method"), multiclassMethod.ordinal());
            return this;
        }

        /**
         * Sequential: the classes in the order of the binary models.
         *
         * @param classes all classes, or all but the last
         * @return this builder
         */
        public Builder classOrder(List<String> classes) {
            classOrder = List.copyOf(classes);
            return this;
        }

        /**
         * Probit: the class whose utility is 0 (by default the last).
         *
         * @param label a class
         * @return this builder
         */
        public Builder referenceClass(String label) {
            referenceClass = label;
            return this;
        }

        /**
         * Probit: the prior variance of the covariance's parameters.
         *
         * @param variance such as 0.25
         * @return this builder
         */
        public Builder gammaVariance(double variance) {
            values.set(JAVA_DOUBLE, at("gamma_variance"), variance);
            return this;
        }

        /**
         * Probit: the degrees of freedom and the scale of the prior of the covariance; NaN for the engine's.
         *
         * @param df the degrees of freedom
         * @param scale the scale
         * @return this builder
         */
        public Builder phi(double df, double scale) {
            values.set(JAVA_DOUBLE, at("phi_df"), df);
            values.set(JAVA_DOUBLE, at("phi_scale"), scale);
            return this;
        }

        /**
         * Probit: the normal vectors of the simulated probabilities of predictions.
         *
         * @param numMc such as 500
         * @return this builder
         */
        public Builder numMc(int numMc) {
            values.set(JAVA_INT, at("num_mc"), numMc);
            return this;
        }

        /**
         * The settings.
         *
         * @return the settings
         */
        public MulticlassOptions build() {
            return new MulticlassOptions(this);
        }
    }
}
