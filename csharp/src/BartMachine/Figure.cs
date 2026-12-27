using System.Runtime.InteropServices;
using System.Text;

namespace BartMachine;

/// <summary>
/// The pixels of a plot. .NET has no image type of its own, so this is what the common libraries take:
/// <code>
/// // SkiaSharp
/// var info = new SKImageInfo(image.Width, image.Height, SKColorType.Rgba8888, SKAlphaType.Unpremul);
/// using var bitmap = new SKBitmap();
/// var pinned = GCHandle.Alloc(image.Rgba, GCHandleType.Pinned);
/// bitmap.InstallPixels(info, pinned.AddrOfPinnedObject(), info.RowBytes, (_, _) => pinned.Free());
/// // ImageSharp (mind its license)
/// using var picture = Image.LoadPixelData&lt;Rgba32&gt;(image.Rgba, image.Width, image.Height);
/// </code>
/// </summary>
/// <param name="Width">The number of pixels in a row.</param>
/// <param name="Height">The number of rows.</param>
/// <param name="Rgba">4 bytes per pixel (red, green, blue, opacity; not premultiplied), row by row from the top.</param>
public sealed record BartImage(int Width, int Height, byte[] Rgba);

/// <summary>
/// A plot, made by <see cref="Plots"/>: the same figure that the R package draws. It can be had as pixels of any size, as a PNG file, which every image
/// library reads, and as a description in JSON (lines, points and texts) for programs that draw it themselves.
/// </summary>
public sealed unsafe class Figure : IDisposable
{
    private readonly Native.FigureHandle figure;

    internal Figure(nint handle) => figure = new Native.FigureHandle(handle);

    /// <summary>Draws the figure.</summary>
    /// <param name="width">The width in pixels.</param>
    /// <param name="height">The height in pixels.</param>
    /// <param name="scale">1, or more for larger text, marks and lines, such as 2 for a screen of high density.</param>
    /// <returns>The pixels.</returns>
    public BartImage Render(int width, int height, double scale = 1)
    {
        byte[] pixels = new byte[Bart.CheckedSize(4L * Math.Max(0, width) * Math.Max(0, height))];
        fixed (byte* to = &MemoryMarshal.GetArrayDataReference(pixels))
        {
            Native.Check(Native.bart_figure_render(figure, width, height, scale, to));
        }
        return new BartImage(width, height, pixels);
    }

    /// <summary>Draws the figure as a PNG file.</summary>
    /// <param name="width">The width in pixels.</param>
    /// <param name="height">The height in pixels.</param>
    /// <param name="scale">1, or more for larger text, marks and lines.</param>
    /// <returns>The content of the file, not compressed.</returns>
    public byte[] Png(int width, int height, double scale = 1)
    {
        nuint size = 0;
        Native.Check(Native.bart_figure_png(figure, width, height, scale, null, &size));
        byte[] png = new byte[size];
        fixed (byte* to = &MemoryMarshal.GetArrayDataReference(png))
        {
            Native.Check(Native.bart_figure_png(figure, width, height, scale, to, &size));
        }
        return png;
    }

    /// <summary>Writes the figure to a PNG file.</summary>
    /// <param name="path">The file.</param>
    /// <param name="width">The width in pixels.</param>
    /// <param name="height">The height in pixels.</param>
    /// <param name="scale">1, or more for larger text, marks and lines.</param>
    public void SavePng(string path, int width, int height, double scale = 1) => File.WriteAllBytes(path, Png(width, height, scale));

    /// <summary>
    /// What the figure shows: its panels with their titles, axes and layers of points, lines and bars, as the file bindings/plot/README.md of bartMachine's
    /// repository explains.
    /// </summary>
    /// <returns>JSON.</returns>
    public string Json()
    {
        nuint size = 0;
        Native.Check(Native.bart_figure_json(figure, null, &size));
        byte[] json = new byte[size];
        fixed (byte* to = &MemoryMarshal.GetArrayDataReference(json))
        {
            Native.Check(Native.bart_figure_json(figure, to, &size));
        }
        return Encoding.UTF8.GetString(json, 0, json.Length - 1);
    }

    /// <summary>Frees the figure's memory.</summary>
    public void Dispose() => figure.Dispose();
}
