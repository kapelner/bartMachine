package io.github.kapelner.bartmachine;

import java.awt.image.BufferedImage;

/**
 * The pixels of a plot.
 *
 * @param width the number of pixels in a row
 * @param height the number of rows
 * @param rgba 4 bytes per pixel (red, green, blue, opacity), row by row from the top
 */
public record BartImage(int width, int height, byte[] rgba) {
    /**
     * The image for Java's own graphics, for example {@code ImageIO.write(image, "png", file)}. Needs the module {@code java.desktop}.
     *
     * @return an image of the type {@link BufferedImage#TYPE_INT_ARGB}
     */
    public BufferedImage toBufferedImage() {
        BufferedImage image = new BufferedImage(width, height, BufferedImage.TYPE_INT_ARGB);
        int[] row = new int[width];
        for (int y = 0; y < height; y++) {
            for (int x = 0; x < width; x++) {
                int at = 4 * (x + width * y);
                row[x] = (rgba[at + 3] & 255) << 24 | (rgba[at] & 255) << 16 | (rgba[at + 1] & 255) << 8 | (rgba[at + 2] & 255);
            }
            image.setRGB(0, y, width, 1, row, 0, width);
        }
        return image;
    }
}
