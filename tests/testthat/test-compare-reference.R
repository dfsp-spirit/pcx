# Unit tests that compare the read.pcx() output against known-good reference
# PNG files at the pixel level. The references were produced with external
# tools (ImageMagick and ffmpeg, which agreed on all files) and live in
# inst/extdata/ next to the source PCX files.
#
# All three sample files are now tested against their references: BLOOD02.PCX
# (indexed VGA), lena.pcx (24-bit non-indexed) and CGA_RGBI.PCX (CGA, 2 bpp).


testthat::test_that("BLOOD02.PCX (indexed VGA) matches the known-good reference.", {

  testthat::skip_if_not_installed("png");

  pcxf = system.file('extdata', 'BLOOD02.PCX', package = 'pcx', mustWork = TRUE);
  reff = system.file('extdata', 'BLOOD02_ref.png', package = 'pcx', mustWork = TRUE);

  pcx = read.pcx(pcxf);

  testthat::expect_false(is.null(pcx$palette_rgb), info = "BLOOD02.PCX should have a VGA palette.");
  testthat::expect_equal(dim(pcx$palette_rgb), c(256L, 3L), info = "VGA palette should be 256 x 3.");

  actual = reference_rgb_array(pcx);

  reference = png::readPNG(reff);
  if(length(dim(reference)) == 3L && dim(reference)[3] == 4L) {
    reference = reference[,,1:3, drop = FALSE];   # drop alpha, if present.
  }

  testthat::expect_equal(dim(actual), dim(reference), info = "Image dimensions should match.");
  testthat::expect_equal(actual, reference, tolerance = 0.02, info = "Pixel colors should match the known-good reference.");
});


testthat::test_that("The plot raster for BLOOD02.PCX matches the known-good reference (regression test for the image layout bug).", {

  # Regression test: pcx.as.raster() used to build the color matrix with
  # byrow = TRUE, which scrambled the pixel layout (correct colors, wrong
  # positions). Compare the full plot raster against the reference.

  testthat::skip_if_not_installed("png");

  pcxf = system.file('extdata', 'BLOOD02.PCX', package = 'pcx', mustWork = TRUE);
  reff = system.file('extdata', 'BLOOD02_ref.png', package = 'pcx', mustWork = TRUE);

  pcx = read.pcx(pcxf);
  height = pcx$header$height;
  width = pcx$header$width;

  raster_obj = pcx:::pcx.as.raster(pcx);
  testthat::expect_s3_class(raster_obj, "raster");

  # Build the expected height x width matrix of hex colors from the reference.
  # Note: do NOT flatten the raster with as.character(), its element order for
  # raster objects differs from that of a plain character matrix.
  reference = png::readPNG(reff);
  if(length(dim(reference)) == 3L && dim(reference)[3] == 4L) {
    reference = reference[,,1:3, drop = FALSE];   # drop alpha, if present.
  }
  reference_hex = matrix(apply(round(reference * 255), c(1, 2), function(v) grDevices::rgb(v[1], v[2], v[3], maxColorValue = 255)), nrow = height);

  testthat::expect_equal(dim(raster_obj), dim(reference_hex), info = "Raster dimensions should match.");
  testthat::expect_equal(as.matrix(raster_obj), reference_hex, info = "Raster pixel colors should match the known-good reference.");
});


testthat::test_that("lena.pcx (24-bit, non-indexed) matches the known-good reference.", {

  testthat::skip_if_not_installed("png");

  pcxf = system.file('extdata', 'lena.pcx', package = 'pcx', mustWork = TRUE);
  reff = system.file('extdata', 'lena_ref.png', package = 'pcx', mustWork = TRUE);

  pcx = read.pcx(pcxf);
  testthat::expect_equal(dim(pcx$colors), c(512L, 512L, 3L), info = "colors dims");

  # pcx$colors is width x height x channels; the PNG reference is height x width.
  actual = aperm(pcx$colors, c(2L, 1L, 3L)) / 255.;
  reference = png::readPNG(reff);
  if(length(dim(reference)) == 3L && dim(reference)[3] == 4L) {
    reference = reference[,,1:3, drop = FALSE];
  }

  testthat::expect_equal(dim(actual), dim(reference), info = "dimensions");
  testthat::expect_equal(actual, reference, tolerance = 0.02, info = "pixels");
});


testthat::test_that("CGA_RGBI.PCX (CGA, 2 bpp indexed) matches the known-good reference.", {

  testthat::skip_if_not_installed("png");

  pcxf = system.file('extdata', 'CGA_RGBI.PCX', package = 'pcx', mustWork = TRUE);
  reff = system.file('extdata', 'CGA_RGBI_ref.png', package = 'pcx', mustWork = TRUE);

  pcx = read.pcx(pcxf);
  testthat::expect_equal(dim(pcx$colors), c(320L, 200L, 3L), info = "colors dims");

  actual = aperm(pcx$colors, c(2L, 1L, 3L)) / 255.;
  reference = png::readPNG(reff);
  if(length(dim(reference)) == 3L && dim(reference)[3] == 4L) {
    reference = reference[,,1:3, drop = FALSE];
  }

  testthat::expect_equal(dim(actual), dim(reference), info = "dimensions");
  testthat::expect_equal(actual, reference, tolerance = 0.02, info = "pixels");
});
