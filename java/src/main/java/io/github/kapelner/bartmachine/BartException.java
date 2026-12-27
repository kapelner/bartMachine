package io.github.kapelner.bartmachine;

/** Something went wrong in the engine that is not a wrong argument, such as a lack of memory. Wrong arguments are an {@link IllegalArgumentException}. */
public class BartException extends RuntimeException {
    private static final long serialVersionUID = 1L;

    /**
     * An exception with the engine's message.
     *
     * @param message what went wrong
     */
    public BartException(String message) {
        super(message);
    }
}
