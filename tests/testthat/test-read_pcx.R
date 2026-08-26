
testthat::test_that("We can read the Quake 2 Quad Damage skin if available.", {
  pcxf = '~/data/q2_pak/models/items/quaddama/skin.pcx';
  if( ! file.exists(pcxf)) {
    testthat::skip("Quake 2 Quad Damage skin available");
  }
  pcx = read.pcx(pcxf);

  testthat::expect_true(is.matrix(pcx$palette));
  testthat::expect_equal(length(pcx$palette) / 4L, 256L);
  testthat::expect_equal(dim(pcx$colors), c(148, 168, 3));

  testthat::expect_equal(pcx$header$bitpix, 8L);
  testthat::expect_equal(pcx$header$num_channels, 1L);
})


testthat::test_that("We can read a PCX file with a 256 color palette.", {

  # Bundled sample PCX file.
  pcxf = system.file('extdata', 'BLOOD02.PCX', package = 'pcx', mustWork = TRUE);
  pcx = read.pcx(pcxf);

  # Check that we get a function:
  testthat::expect_true(is.matrix(pcx$palette));
})


testthat::test_that("We can read a VGA PCX file that is not indexed.", {

  # Bundled sample PCX file.
  pcxf = system.file('extdata', 'lena.pcx', package = 'pcx', mustWork = TRUE);
  pcx = read.pcx(pcxf);

  testthat::expect_true(is.array(pcx$colors));
  testthat::expect_equal(dim(pcx$colors), c(512, 512, 3));

  testthat::expect_true(is.null(pcx$palette));
})


testthat::test_that("We can read a PCX file that uses a CGA palette.", {

  # Bundled sample PCX file.
  pcxf = system.file('extdata', 'CGA_RGBI.PCX', package = 'pcx', mustWork = TRUE);
  pcx = read.pcx(pcxf);

  testthat::expect_true(is.array(pcx$colors));
  testthat::expect_equal(dim(pcx$colors), c(320, 200, 3));

  testthat::expect_true(is.null(pcx$palette));
})


#' @importFrom jpeg writeJPEG
testthat::test_that("We can convert a PCX file to JPEG format.", {

  if( ! requireNamespace("jpeg", quietly = TRUE)) {
    testthat::skip("The 'jpeg' package needs to be installed for this test.");
  }

  # Bundled sample PCX file.
  pcxf = system.file('extdata', 'lena.pcx', package = 'pcx', mustWork = TRUE);
  pcx = read.pcx(pcxf);

  testthat::expect_true(is.array(pcx$colors));

  # Write as JPEG:
  lena_jpg = tempfile(fileext = '.jpg');
  jpeg::writeJPEG(pcx$colors/255., target = lena_jpg);
})




