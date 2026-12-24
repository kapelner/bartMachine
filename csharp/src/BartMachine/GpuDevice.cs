namespace BartMachine;

/// <summary>A GPU that predictions can use: <see cref="Bart.BartMachineGpuDevices"/>.</summary>
/// <param name="Name">Its name.</param>
/// <param name="Vendor">"nvidia", "amd", "intel", "apple" or "other".</param>
/// <param name="Backend">The interface that it is used through, such as "cuda".</param>
/// <param name="Precision">"double" or "single".</param>
/// <param name="Integrated">Whether it is part of the processor, which "auto" leaves out.</param>
/// <param name="Memory">In bytes.</param>
public sealed record GpuDevice(string Name, string Vendor, string Backend, string Precision, bool Integrated, long Memory);
