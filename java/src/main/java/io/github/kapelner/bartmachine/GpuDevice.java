package io.github.kapelner.bartmachine;

/**
 * A GPU that predictions can use: {@link Bart#bartMachineGpuDevices()}.
 *
 * @param name its name
 * @param vendor {@code nvidia}, {@code amd}, {@code intel}, {@code apple} or {@code other}
 * @param backend the interface that it is used through, such as {@code cuda}
 * @param precision {@code double} or {@code single}
 * @param integrated whether it is part of the processor, which {@code auto} leaves out
 * @param memory in bytes
 */
public record GpuDevice(String name, String vendor, String backend, String precision, boolean integrated, long memory) {}
