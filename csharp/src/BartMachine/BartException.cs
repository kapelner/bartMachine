namespace BartMachine;

/// <summary>
/// Something went wrong in the engine that is not a wrong argument, such as a lack of memory. Wrong arguments are an <see cref="ArgumentException"/>, and
/// a call that was stopped is an <see cref="OperationCanceledException"/>.
/// </summary>
public class BartException : Exception
{
    /// <summary>An exception with the engine's message.</summary>
    /// <param name="message">What went wrong.</param>
    public BartException(string message) : base(message) { }
}
