package io.github.kapelner.bartmachine;

import static java.lang.foreign.ValueLayout.JAVA_BYTE;
import static java.lang.foreign.ValueLayout.JAVA_LONG;

import java.awt.image.BufferedImage;
import java.io.IOException;
import java.lang.foreign.Arena;
import java.lang.foreign.MemorySegment;
import java.lang.ref.Cleaner;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;

/**
 * A plot, made by {@link Plots}: the same figure that the R package draws. It can be had as an image of any size, as a PNG file and as a
 * description in JSON (lines, points and texts) for programs that draw it themselves.
 *
 * <p>{@link #close()} frees its memory; the garbage collector does so too.
 */
public final class Figure implements AutoCloseable {
    private static final Cleaner CLEANER = Cleaner.create();
    private final MemorySegment figure;
    private final Cleaner.Cleanable cleanable;
    private boolean closed;

    Figure(MemorySegment figure) {
        this.figure = figure;
        this.cleanable = CLEANER.register(this, () -> Native.get(() -> {
            Native.FIGURE_FREE.invokeExact(figure);
            return null;
        }));
    }

    private MemorySegment open() {
        if (closed) {
            throw new IllegalStateException("the figure is closed");
        }
        return figure;
    }

    /**
     * Draws the figure.
     *
     * @param width the width in pixels
     * @param height the height in pixels
     * @param scale 1, or more for larger text, marks and lines, such as 2 for a screen of high density
     * @return the pixels
     */
    public synchronized BartImage render(int width, int height, double scale) {
        MemorySegment f = open();
        int size = BartModel.checkedSize(4L * width, height);
        try (Arena arena = Arena.ofConfined()) {
            MemorySegment out = arena.allocate(Math.max(1, size));
            Native.call(() -> (int) Native.FIGURE_RENDER.invokeExact(f, width, height, scale, out));
            return new BartImage(width, height, out.asSlice(0, size).toArray(JAVA_BYTE));
        }
    }

    /**
     * Draws the figure for Java's own graphics. Needs the module {@code java.desktop}.
     *
     * @param width the width in pixels
     * @param height the height in pixels
     * @return the image
     */
    public BufferedImage toBufferedImage(int width, int height) {
        return render(width, height, 1).toBufferedImage();
    }

    /**
     * Draws the figure as a PNG file.
     *
     * @param width the width in pixels
     * @param height the height in pixels
     * @param scale 1, or more for larger text, marks and lines
     * @return the content of the file, not compressed
     */
    public synchronized byte[] png(int width, int height, double scale) {
        MemorySegment f = open();
        try (Arena arena = Arena.ofConfined()) {
            MemorySegment size = arena.allocate(JAVA_LONG);
            Native.call(() -> (int) Native.FIGURE_PNG.invokeExact(f, width, height, scale, MemorySegment.NULL, size));
            MemorySegment buffer = arena.allocate(BartModel.checkedSize(size.get(JAVA_LONG, 0), 1));
            Native.call(() -> (int) Native.FIGURE_PNG.invokeExact(f, width, height, scale, buffer, size));
            return buffer.asSlice(0, size.get(JAVA_LONG, 0)).toArray(JAVA_BYTE);
        }
    }

    /**
     * Writes the figure to a PNG file.
     *
     * @param file the file
     * @param width the width in pixels
     * @param height the height in pixels
     * @throws IOException if the file cannot be written
     */
    public void savePng(Path file, int width, int height) throws IOException {
        Files.write(file, png(width, height, 1));
    }

    /**
     * What the figure shows: its panels with their titles, axes and layers of points, lines and bars, as the file {@code bindings/plot/README.md} of
     * bartMachine's repository explains.
     *
     * @return JSON
     */
    public synchronized String json() {
        MemorySegment f = open();
        try (Arena arena = Arena.ofConfined()) {
            MemorySegment size = arena.allocate(JAVA_LONG);
            Native.call(() -> (int) Native.FIGURE_JSON.invokeExact(f, MemorySegment.NULL, size));
            MemorySegment buffer = arena.allocate(BartModel.checkedSize(size.get(JAVA_LONG, 0), 1));
            Native.call(() -> (int) Native.FIGURE_JSON.invokeExact(f, buffer, size));
            return new String(buffer.asSlice(0, size.get(JAVA_LONG, 0) - 1).toArray(JAVA_BYTE), StandardCharsets.UTF_8);
        }
    }

    /** Frees the figure's memory. Closing it again does nothing. */
    @Override
    public synchronized void close() {
        closed = true;
        cleanable.clean();
    }
}
