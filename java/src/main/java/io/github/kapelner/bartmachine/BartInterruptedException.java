package io.github.kapelner.bartmachine;

/**
 * A call was stopped, because its thread was interrupted (the interrupt status of the thread stays set) or because its {@link Progress} asked for it.
 */
public class BartInterruptedException extends BartException {
    private static final long serialVersionUID = 1L;

    /**
     * An exception with the engine's message.
     *
     * @param message what went wrong
     */
    public BartInterruptedException(String message) {
        super(message);
    }
}
