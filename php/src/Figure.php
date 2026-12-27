<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

use FFI;
use FFI\CData;

/**
 * A plot, made by Plots: the same figure that the R package draws. It can be had as an image of any size (a GdImage if the extension gd is there,
 * else the pixels), as a PNG file and as a description in JSON (lines, points and texts) for programs that draw it themselves.
 */
final class Figure
{
    private ?CData $figure;
    /** Kept so that the library outlives the figure at the end of the script */
    private readonly FFI $ffi;

    /** @internal */
    public function __construct(CData $figure)
    {
        $this->ffi = Library::ffi();
        $this->figure = $figure;
    }

    /**
     * Draws the figure.
     *
     * @param float $scale 1, or more for larger text, marks and lines, such as 2 for a screen of high density
     * @return string $width x $height pixels of 4 bytes (red, green, blue, opacity), row by row from the top
     */
    public function rgba(int $width, int $height, float $scale = 1.0): string
    {
        $figure = $this->handle();
        $size = Native::size(4, $width, $height);
        $out = $this->ffi->new('uint8_t[' . max(1, $size) . ']');
        Native::check($this->ffi->bart_figure_render($figure, $width, $height, $scale, $out));
        return FFI::string($out, $size);
    }

    /**
     * Draws the figure for PHP's own graphics: `imagepng($figure->image(800, 600), 'plot.png')`, `imagewebp()` and so on. Needs the extension gd;
     * without it use png() or rgba().
     */
    public function image(int $width, int $height, float $scale = 1.0): \GdImage
    {
        if (!function_exists('imagecreatefromstring')) {
            throw new BartException('image() needs the PHP extension gd: use png() or rgba() without it');
        }
        $image = imagecreatefromstring($this->png($width, $height, $scale));
        if ($image === false) {
            throw new BartException('gd cannot read the image');
        }
        return $image;
    }

    /** Draws the figure as a PNG file: its content, not compressed. */
    public function png(int $width, int $height, float $scale = 1.0): string
    {
        $figure = $this->handle();
        $size = $this->ffi->new('size_t');
        Native::check($this->ffi->bart_figure_png($figure, $width, $height, $scale, null, FFI::addr($size)));
        $buffer = $this->ffi->new('uint8_t[' . max(1, $size->cdata) . ']');
        Native::check($this->ffi->bart_figure_png($figure, $width, $height, $scale, $buffer, FFI::addr($size)));
        return FFI::string($buffer, $size->cdata);
    }

    /** Writes the figure to a PNG file. */
    public function savePng(string $file, int $width, int $height, float $scale = 1.0): void
    {
        if (@file_put_contents($file, $this->png($width, $height, $scale)) === false) {
            throw new BartException("cannot write the file $file");
        }
    }

    /**
     * What the figure shows: its panels with their titles, axes and layers of points, lines and bars, as the file bindings/plot/README.md of
     * bartMachine's repository explains. json_decode() reads it.
     */
    public function json(): string
    {
        $figure = $this->handle();
        $size = $this->ffi->new('size_t');
        Native::check($this->ffi->bart_figure_json($figure, null, FFI::addr($size)));
        $buffer = $this->ffi->new('char[' . max(1, $size->cdata) . ']');
        Native::check($this->ffi->bart_figure_json($figure, $buffer, FFI::addr($size)));
        return FFI::string($buffer, $size->cdata - 1);
    }

    /** Frees the figure's memory now. */
    public function close(): void
    {
        if ($this->figure !== null) {
            $this->ffi->bart_figure_free($this->figure);
            $this->figure = null;
        }
    }

    public function __destruct()
    {
        $this->close();
    }

    public function __clone()
    {
        $this->figure = null; // it is the other object's
        throw new \LogicException('a figure cannot be cloned');
    }

    private function handle(): CData
    {
        return $this->figure ?? throw new \LogicException('the figure is closed');
    }
}
