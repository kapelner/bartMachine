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
}
