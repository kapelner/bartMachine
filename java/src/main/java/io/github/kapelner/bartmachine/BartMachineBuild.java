package io.github.kapelner.bartmachine;

import static java.lang.foreign.ValueLayout.ADDRESS;
import static java.lang.foreign.ValueLayout.JAVA_INT;

import java.lang.foreign.Arena;
import java.lang.foreign.MemorySegment;
import java.util.function.Function;

/**
 * A model that the engine is building in the background, on threads of its own, made by {@link Bart#bartMachineNoWait} and the other methods of {@link Bart} whose names end in
 * {@code NoWait} (R's {@code wait = FALSE}). It is no model yet: {@link #bartMachineWait} returns that. {@link #toString} is what R prints of it.
 *
 * <p>The engine has a copy of the data and the settings. Several threads can use the build at once. {@link #close}, or the garbage collector some time after the last use, gives it up; a
 * model that it returned stays. While a thread is in {@link #bartMachineWait}, the build is in use: it is given up when that thread is done.
 *
 * @param <M> what {@link #bartMachineWait} returns: a {@link SavedModel} or, of a cross-validation, a {@link CvFit}
 */
public final class BartMachineBuild<M extends AutoCloseable> implements AutoCloseable {
    private final ModelHandle handle;
    private final boolean verbose;
    private final Function<MemorySegment, M> complete;
    private M model;

    /** Takes over the engine's build. complete makes the model of it when it is done; it must not refer to this object. */
    BartMachineBuild(MemorySegment build, boolean verbose, Function<MemorySegment, M> complete) {
        // freeing a build does not wait for its thread
        this.handle = new ModelHandle(build, Native.BUILD_FREE, "the build is closed");
        this.verbose = verbose;
        this.complete = complete;
    }

    private static String text(MemorySegment progress, boolean whole) {
        return Native.text((buffer, size) -> (int) Native.BUILD_TEXT.invokeExact(progress, whole ? 1 : 0, buffer, size));
    }

    /** Starts a build: a function of the engine that gives one in {@code out}. */
    @FunctionalInterface
    interface Start {
        int run(MemorySegment out) throws Throwable;
    }

    /** Runs a function that starts a build. */
    static MemorySegment start(Arena arena, Start start) {
        MemorySegment out = arena.allocate(ADDRESS);
        Native.call(() -> start.run(out));
        return out.get(ADDRESS, 0);
    }

    /** The statistics of the cross-validation of a build that is done. They come before its model, as an error is then known before there is a model to free. */
    static Results stats(MemorySegment build) {
        return Results.take(BartModel.modelOf(build, Native.BUILD_STATS));
    }

    /** What R prints when a cross-validation starts in the background: not the settings that it tries. */
    static void printCrossValidates(RunOptions run) {
        if (run.verbose()) {
            System.out.print("bartMachine cross-validates in the background...\n");
        }
    }

    /** The engine's results; the caller frees them. */
    private MemorySegment progress(boolean convergence) {
        return handle.use(build -> {
            try (Arena arena = Arena.ofConfined()) {
                MemorySegment out = arena.allocate(ADDRESS);
                if (convergence) {
                    Native.call(() -> (int) Native.BUILD_PROGRESS_CONVERGENCE.invokeExact(build, out));
                } else {
                    Native.call(() -> (int) Native.BUILD_PROGRESS.invokeExact(build, out));
                }
                return out.get(ADDRESS, 0);
            }
        });
    }

    /**
     * {@link #bartMachineProgress(boolean)} with the convergence, R's default.
     *
     * @return the progress
     */
    public BuildProgress bartMachineProgress() {
        return bartMachineProgress(true);
    }

    /**
     * How far the model is, and how well its chains agree so far (R's {@code bart_machine_progress()}). With {@link RunOptions#verbose} it is also printed, as R does.
     *
     * @param convergence whether to calculate {@link BuildProgress#convergence} and {@link BuildProgress#samplingError}, which can take a second or two when there are many draws: not
     *     for a loop that only looks whether the build is done. Only the builds of {@link Bart#bartMachineNoWait}, {@link Bart#bartMachineExtendedNoWait} and
     *     {@link Bart#bartMachineOrdinalNoWait} have them. They only inform: a small R-hat does not prove convergence, and stopping when it looks good makes it too optimistic
     * @return the progress
     */
    public BuildProgress bartMachineProgress(boolean convergence) {
        MemorySegment now = progress(convergence);
        String text = "";
        BuildProgress taken;
        try {
            text = verbose ? text(now, false) : "";
        } finally {
            taken = BuildProgress.take(now);
        }
        System.out.print(text);
        return taken;
    }

    /**
     * Ends the build early, and returns at once (R's {@code bart_machine_stop()}). {@link #bartMachineWait} then gives the model with the draws that were made after the
     * burn-in, the same number from every chain: the chains behind the furthest one first catch up with it, and the last ones that are less than half as far are left out. It is the model that a
     * run with its seed, chains and samples gives. A build that has ended stays as it is.
     *
     * <p>The forests of all classes, of all types of event and of both parts of a hurdle model have the same draws after a stop. Causal effects need the propensity scores, and the model
     * of a cross-validation the best setting: a stop before these are complete leaves no model, and one after them only shortens the outcome model, or the last model.
     *
     * @return this build
     */
    public BartMachineBuild<M> bartMachineStop() {
        handle.use(build -> {
            try (Arena arena = Arena.ofConfined()) {
                MemorySegment wasRunning = arena.allocate(JAVA_INT);
                Native.call(() -> (int) Native.BUILD_STOP.invokeExact(build, wasRunning));
                int running = wasRunning.get(JAVA_INT, 0);
                if (verbose) {
                    System.out.print(Native.get(() -> Native.string((MemorySegment) Native.BUILD_STOP_TEXT.invokeExact(running))));
                }
                return null;
            }
        });
        return this;
    }

    /**
     * Waits until the model is built and returns it (R's {@code bart_machine_wait()}), the same object every time. With a seed it is the model of the method without
     * {@code NoWait}, and of a cross-validation the {@link CvFit} of that method.
     *
     * @return the model; close it
     * @throws BartInterruptedException if this thread is interrupted: that ends the waiting, not the build
     * @throws BartException if the build failed, or was stopped before there was a model: before the burn-in was over, while propensity scores were estimated or
     *     during a cross-validation
     */
    public M bartMachineWait() {
        return handle.use(build -> {
            Native.call(() -> (int) Native.BUILD_WAIT.invokeExact(build, -1.0, MemorySegment.NULL));
            synchronized (this) {
                if (model == null) {
                    model = complete.apply(build);
                }
                return model;
            }
        });
    }

    /** Gives the build up, if it still runs, and frees it, without waiting for that. A model that it returned stays. */
    @Override
    public void close() {
        handle.close();
    }

    @Override
    public String toString() {
        MemorySegment now = progress(true);
        try {
            return text(now, true).stripTrailing();
        } finally {
            BuildProgress.take(now);
        }
    }
}
