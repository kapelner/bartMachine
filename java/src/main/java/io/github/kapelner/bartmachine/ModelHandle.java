package io.github.kapelner.bartmachine;

import static java.lang.foreign.ValueLayout.ADDRESS;
import static java.lang.foreign.ValueLayout.JAVA_BYTE;
import static java.lang.foreign.ValueLayout.JAVA_LONG;

import java.lang.foreign.Arena;
import java.lang.foreign.MemorySegment;
import java.lang.invoke.MethodHandle;
import java.lang.ref.Cleaner;
import java.lang.ref.Reference;
import java.util.function.Function;

/** The engine's object behind an {@link ExtendedModel}, a {@link BcfModel} or a {@link BartMachineBuild}: it is freed when it is closed and no call uses it. */
final class ModelHandle {
    private static final Cleaner CLEANER = Cleaner.create();

    /** Must not refer to the ModelHandle, which could then never be collected. */
    private static final class State implements Runnable {
        private final MemorySegment model;
        private final MethodHandle free;
        private final String whenClosed;
        private int users;
        private boolean closed;

        State(MemorySegment model, MethodHandle free, String whenClosed) {
            this.model = model;
            this.free = free;
            this.whenClosed = whenClosed;
        }

        synchronized void enter() {
            if (closed) {
                throw new IllegalStateException(whenClosed);
            }
            users++;
        }

        synchronized void leave() {
            users--;
            free();
        }

        @Override
        public synchronized void run() {
            if (!closed) {
                closed = true;
                free();
            }
        }

        private void free() {
            if (closed && users == 0) {
                Native.get(() -> {
                    free.invokeExact(model);
                    return null;
                });
            }
        }
    }

    private final State state;
    private final Cleaner.Cleanable cleanable;

    /** Takes over the engine's object. */
    ModelHandle(MemorySegment model, MethodHandle free) {
        this(model, free, "the model is closed");
    }

    ModelHandle(MemorySegment model, MethodHandle free, String whenClosed) {
        state = new State(model, free, whenClosed);
        cleanable = CLEANER.register(this, state);
    }

    void close() {
        cleanable.clean();
    }

    <T> T use(Function<MemorySegment, T> call) {
        state.enter();
        try {
            return call.apply(state.model);
        } finally {
            state.leave();
            Reference.reachabilityFence(this);
        }
    }

    /** A function of the engine that gives results of the model. */
    @FunctionalInterface
    interface ResultsCall {
        int run(MemorySegment model, MemorySegment out, Arena arena) throws Throwable;
    }

    Results results(ResultsCall call) {
        return use(model -> {
            try (Arena arena = Arena.ofConfined()) {
                MemorySegment out = arena.allocate(ADDRESS);
                Native.call(() -> call.run(model, out, arena));
                return Results.take(out.get(ADDRESS, 0));
            }
        });
    }

    /** A function of the engine that gives results of the model at rows of data. */
    @FunctionalInterface
    interface TableCall {
        int run(MemorySegment model, MemorySegment table, MemorySegment out, Arena arena) throws Throwable;
    }

    Results results(DataTable data, TableCall call) {
        return use(model -> {
            Results[] result = new Results[1];
            data.use((table, arena) -> {
                MemorySegment out = arena.allocate(ADDRESS);
                Native.call(() -> call.run(model, table, out, arena));
                result[0] = Results.take(out.get(ADDRESS, 0));
            });
            return result[0];
        });
    }

    /** Prints R's warning about features that the training data did not have, if it is asked for. */
    void warnOfNewData(DataTable data, RunOptions run, MethodHandle warning) {
        if (run.verbose()) {
            use(model -> {
                data.use((table, arena) -> Native.warning((buffer, size) -> (int) warning.invokeExact(model, table, buffer, size)));
                return null;
            });
        }
    }

    byte[] serialize(MethodHandle serialize) {
        return use(model -> {
            try (Arena arena = Arena.ofConfined()) {
                MemorySegment size = arena.allocate(JAVA_LONG);
                Native.call(() -> (int) serialize.invokeExact(model, MemorySegment.NULL, size));
                MemorySegment buffer = arena.allocate(BartModel.checkedSize(size.get(JAVA_LONG, 0), 1));
                Native.call(() -> (int) serialize.invokeExact(model, buffer, size));
                return buffer.toArray(JAVA_BYTE);
            }
        });
    }

    static MemorySegment deserialize(byte[] bytes, MethodHandle deserialize) {
        try (Arena arena = Arena.ofConfined()) {
            MemorySegment buffer = arena.allocate(Math.max(1, bytes.length));
            MemorySegment.copy(bytes, 0, buffer, JAVA_BYTE, 0, bytes.length);
            MemorySegment out = arena.allocate(ADDRESS);
            long size = bytes.length;
            Native.call(() -> (int) deserialize.invokeExact(buffer, size, out));
            return out.get(ADDRESS, 0);
        }
    }
}
