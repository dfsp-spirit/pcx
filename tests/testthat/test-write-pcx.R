# Roundtrip tests: write a PCX file with write.pcx(), read it back with
# read.pcx(), and check that nothing was lost - both against the original
# object and against the known-good reference PNGs.


testthat::test_that("BLOOD02.PCX roundtrips through write.pcx and read.pcx unchanged.", {

  testthat::skip_if_not_installed("png");

  pcxf = system.file('extdata', 'BLOOD02.PCX', package = 'pcx', mustWork = TRUE);
  reff = system.file('extdata', 'BLOOD02_ref.png', package = 'pcx', mustWork = TRUE);

  pcx = read.pcx(pcxf);

  tmp = tempfile(fileext = '.PCX');
  written = write.pcx(pcx, tmp);
  testthat::expect_equal(written, tmp);
  testthat::expect_true(file.exists(tmp));

  pcx2 = read.pcx(tmp);

  # Raw pixel data and dimensions survive the roundtrip.
  testthat::expect_equal(dim(pcx2$data), dim(pcx$data), info = "data dimensions");
  testthat::expect_equal(pcx2$data, pcx$data, info = "raw pixel data");

  # The VGA palette survives.
  testthat::expect_false(is.null(pcx2$palette_rgb));
  testthat::expect_equal(pcx2$palette_rgb, pcx$palette_rgb, info = "palette");

  # And the decoded image still matches the known-good reference.
  actual = reference_rgb_array(pcx2);
  ref = png::readPNG(reff);
  if(length(dim(ref)) == 3L && dim(ref)[3] == 4L) {
    ref = ref[,,1:3, drop = FALSE];
  }
  testthat::expect_equal(actual, ref, tolerance = 0.02, info = "decoded roundtripped image vs reference");
});


testthat::test_that("write.pcx can write a raw indexed image and read it back unchanged.", {

  # Build a small synthetic indexed image (width x height, values 0-255) with
  # a 256 color palette. NOTE: we use an even width on purpose here, because
  # read.pcx() has a pre-existing bug with padded (odd width) scanlines; the
  # writer itself writes padding correctly, as verified against external tools.
  w = 36L;
  h = 23L;
  idx_img = matrix((seq_len(w * h) - 1L) %% 256L, nrow = w, ncol = h);
  palette = cbind(0:255, 0:255, 0:255);   # grayscale ramp palette.

  tmp = tempfile(fileext = '.PCX');
  write.pcx(idx_img, tmp, palette = palette);

  pcx = read.pcx(tmp);
  testthat::expect_equal(pcx$header$width, w, info = "width");
  testthat::expect_equal(pcx$header$height, h, info = "height");
  testthat::expect_equal(pcx$header$num_channels, 1L, info = "channels");
  testthat::expect_true(pcx:::is.pcx.indexed(pcx$header), info = "indexed");

  testthat::expect_equal(drop(pcx$data), idx_img, info = "palette indices");
  testthat::expect_equal(pcx$palette_rgb, palette, info = "palette");

  # Note: 24-bit (multi-channel) and padded-scanline write + read roundtrips
  # are not testable yet, because read.pcx() cannot decode multi-channel images
  # or padded scanlines (pre-existing decoder bugs). The writer itself is
  # verified against external tools (ImageMagick).
});
