# Helper functions shared by all test files in this directory. testthat
# auto-sources files matching helper*.R in tests/testthat/.


#' @title Build the height x width x 3 RGB array (values 0..1) for an indexed pcx image.
#'
#' @description Convert the raw pixel indices and the VGA palette of an indexed
#'   pcx image to an RGB array in the same layout as \code{png::readPNG} output
#'   (rows = y, cols = x, channels = R/G/B, values in 0..1). Used to compare
#'   against the known-good reference PNGs.
#'
#' @param pcx a pcx instance.
#'
#' @return numeric array of dimensions height x width x 3, values in 0..1.
reference_rgb_array <- function(pcx) {
  width = pcx$header$width;
  height = pcx$header$height;
  palette = pcx$palette_rgb;   # 256 x 3 matrix, values 0-255.

  # 0-based palette indices per pixel, from the raw (palette-not-applied) data.
  # pcx$data is a width x height x 1 array, so drop() yields an x-fastest vector
  # and byrow = TRUE recovers the height x width [y, x] layout.
  indices = matrix(drop(pcx$data), nrow = height, byrow = TRUE);

  actual = array(0.0, c(height, width, 3L));
  for(channel in 1:3) {
    # drop() on the [y, x] index matrix is y-fastest (column-major), so the
    # default byrow = FALSE rebuild recovers the [y, x] layout. Indices are
    # 0-based, R is 1-based, hence the + 1L.
    actual[,,channel] = matrix(palette[drop(indices) + 1L, channel], nrow = height, ncol = width) / 255.;
  }
  return(actual);
}
