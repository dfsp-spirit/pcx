# Internal helpers to unpack raw PCX scanline bytes into per-pixel values and to
# apply palettes to indexed images.


#' @title Unpack raw PCX scanline bytes into per-pixel values.
#'
#' @description The raw decoded scanline data is stored per byte. For 8 bits per
#'   pixel, one byte holds exactly one pixel value. For fewer bits per pixel
#'   (1, 2 or 4), several pixels are packed into each byte (8 / bitpix pixels per
#'   byte), with the first pixel stored in the most significant bits, as used by
#'   the PCX format. This function unpacks the byte data into a
#'   width x height x num_channels array of per-pixel values.
#'
#' @param img_data integer array of dimensions bytes_per_channels_line x height x
#'   num_channels, the raw decoded bytes.
#'
#' @param bitpix integer, the bits per pixel per channel (1, 2, 4 or 8).
#'
#' @param width integer, the image width in pixels.
#'
#' @param height integer, the image height in pixels.
#'
#' @param num_channels integer, the number of channels.
#'
#' @return integer array of dimensions width x height x num_channels with the
#'   per-pixel values (in range 0..2^bitpix - 1).
#'
#' @noRd
pcx.unpack.pixels <- function(img_data, bitpix, width, height, num_channels) {
  if(bitpix == 8L) {
    # One byte per pixel. The scanline bytes may include padding after the
    # actual pixels for odd widths, drop it here.
    return(img_data[1:width, , , drop = FALSE]);
  }
  pix_per_byte = as.integer(8L / bitpix);
  pixels = array(0L, c(width, height, num_channels));
  for(channel in 1:num_channels) {
    bytes_vec = as.integer(img_data[, , channel]);   # x_byte fastest.
    unpacked = uint8split(bytes_vec, output_bits_per_int = bitpix);
    # uint8split() returns the bits of each byte from least to most significant,
    # i.e. the pixels of each byte from right to left for a PCX scanline.
    # Reverse each group to get the pixels in left-to-right order.
    m = matrix(unpacked, nrow = pix_per_byte);
    lr = as.vector(m[pix_per_byte:1L, , drop = FALSE]);
    pixels[,,channel] = matrix(lr, nrow = width, ncol = height);
  }
  return(pixels);
}


#' @title Apply a palette to an indexed pcx image.
#'
#' @description Map the 0-based palette index of every pixel to its RGB color,
#'   producing a width x height x 3 array of color values in range 0-255.
#'
#' @param img_data_bitpix integer array of dimensions width x height x
#'   num_channels (num_channels = 1 for indexed images), containing the 0-based
#'   palette index of each pixel.
#'
#' @param palette integer matrix with 3 columns (R, G, B) and one row per color,
#'   values 0-255.
#'
#' @param width integer, the image width in pixels.
#'
#' @param height integer, the image height in pixels.
#'
#' @return integer array of dimensions width x height x 3, RGB values in 0-255.
#'
#' @noRd
pcx.apply.palette <- function(img_data_bitpix, palette, width, height) {
  colors = array(0L, c(width, height, 3L));
  idx = drop(img_data_bitpix);   # width*height vector, x fastest.
  for(channel in 1:3) {
    # Palette indices in the PCX format are 0-based, R is 1-based.
    colors[,,channel] = matrix(palette[idx + 1L, channel], nrow = width, ncol = height);
  }
  return(colors);
}
