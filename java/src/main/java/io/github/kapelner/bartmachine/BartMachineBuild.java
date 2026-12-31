package io.github.kapelner.bartmachine;

import static java.lang.foreign.ValueLayout.ADDRESS;
import static java.lang.foreign.ValueLayout.JAVA_INT;

import java.lang.foreign.Arena;
import java.lang.foreign.MemorySegment;
import java.util.function.Function;

/**
 * A model that the engine is building in the background, on threads of its own, made by {@link Bart#bartMachineNoWait}, {@link Bart#bartMachineExtendedNoWait} or
 * {@link Bart#bartMachineOrdinalNoWait} (R's {@code bartMachine(wait = FALSE)}). It is no model yet: {@link #bartMachineWait} returns that. {@link #toString} is what R prints of it.
 *
 * <p>Several threads can use it at once. {@link #close}, or the garbage collector some time after the last use, gives the build up; a model that it returned stays.
 *
 * @param <M> {@link BartModel} or {@link ExtendedModel}
 */
public final class BartMachineBuild<M extends SavedModel> implements AutoCloseable {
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

    /** The engine's results; the caller frees them. */
    private MemorySegment progress() {
        return handle.use(build -> {
            try (Arena arena = Arena.ofConfined()) {
                MemorySegment out = arena.allocate(ADDRESS);
                Native.call(() -> (int) Native.BUILD_PROGRESS.invokeExact(build, out));
                return out.get(ADDRESS, 0);
            }
        });
    }

    /**
     * How far the model is (R's {@code bart_machine_progress()}). With {@link RunOptions#verbose} it is also printed, as R does.
     *
     * @return the progress
     */
    public BuildProgress bartMachineProgress() {
        MemorySegment now = progress();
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
     * {@code NoWait}.
     *
     * @return the model; close it
     * @throws BartInterruptedException if this thread is interrupted: that ends the waiting, not the build
     * @throws BartException if the build failed, or was stopped before the burn-in was over, as there are no draws then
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
        MemorySegment now = progress();
        try {
            return text(now, true).stripTrailing();
        } finally {
            BuildProgress.take(now);
        }
    }
}
