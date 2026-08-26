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


testthat::test_that("write.pcx can write a raw indexed image (odd width, padded) and read it back unchanged.", {

  # Build a small synthetic indexed image (width x height, values 0-255) with
  # a 256 color palette. Odd width to exercise the scanline padding.
  w = 37L;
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

  # pcx$data contains one byte per pixel plus the scanline padding column.
  testthat::expect_equal(drop(pcx$data[1:w, , , drop = FALSE]), idx_img, info = "palette indices");
  testthat::expect_equal(pcx$palette_rgb, palette, info = "palette");
});


testthat::test_that("write.pcx can write a 24-bit RGB image (odd width, padded) and read it back unchanged.", {

  w = 37L;   # odd width, to exercise the scanline padding.
  h = 23L;
  img = array(0L, c(w, h, 3L));
  grad_x = as.integer(seq(0, 255, length.out = w));   # integer 0-255 gradient.
  grad_y = as.integer(seq(0, 255, length.out = h));
  img[,,1] = matrix(rep(grad_x, h), nrow = w, ncol = h);
  img[,,2] = matrix(rep(grad_y, each = w), nrow = w, ncol = h);
  img[,,3] = 128L;

  tmp = tempfile(fileext = '.PCX');
  write.pcx(img, tmp);

  pcx = read.pcx(tmp);
  testthat::expect_equal(pcx$header$width, w, info = "width");
  testthat::expect_equal(pcx$header$height, h, info = "height");
  testthat::expect_equal(pcx$header$num_channels, 3L, info = "channels");
  testthat::expect_false(pcx:::is.pcx.indexed(pcx$header), info = "not indexed");

  testthat::expect_equal(dim(pcx$colors), c(w, h, 3L), info = "colors dims");
  testthat::expect_equal(pcx$colors, img, info = "pixel values");
});
