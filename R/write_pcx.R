# PCX image writer.


#' @title Encode an integer vector (values 0-255) using PCX run length encoding.
#'
#' @description PCX RLE: a byte value >= 192 (0xC0) marks a repeat of the next
#'   byte (192 + count, count in 1..63). Values < 192 are stored literally,
#'   except that a lone value >= 192 must be stored as (193, value) so it is
#'   not mistaken for a repeat marker.
#'
#' @param bytes integer vector, values 0..255.
#'
#' @return integer vector, the RLE-encoded bytes (values 0..255).
#'
#' @noRd
pcx.encode.rle <- function(bytes) {
  out = integer();
  i = 1L;
  n = length(bytes);
  while(i <= n) {
    v = bytes[i];
    j = i;
    while(j < n && bytes[j + 1L] == v && (j - i + 1L) < 63L) {
      j = j + 1L;
    }
    runlen = j - i + 1L;
    if(runlen >= 2L) {
      out = c(out, (192L + runlen), v);
    } else if(v >= 192L) {
      out = c(out, 193L, v);   # lone value >= 0xC0 needs an explicit repeat marker.
    } else {
      out = c(out, v);
    }
    i = j + 1L;
  }
  return(out);
}


#' @title Write the 128 byte PCX header.
#'
#' @param fh a binary file connection, opened for writing.
#'
#' @param hdr a named list with the header fields: `version`, `bitpix`,
#'   `minx`, `miny`, `maxx`, `maxy`, `hres`, `vres`, `ega_palette` (48 values),
#'   `num_channels`, `bytes_per_channels_line`, `palette_mode`, `screen_h`,
#'   `screen_v`.
#'
#' @noRd
pcx.write.header <- function(fh, hdr) {
  writeBin(as.integer(10L), fh, size = 1L, endian = 'little');   # ident
  writeBin(as.integer(hdr$version), fh, size = 1L, endian = 'little');
  writeBin(as.integer(1L), fh, size = 1L, endian = 'little');    # encoding = RLE
  writeBin(as.integer(hdr$bitpix), fh, size = 1L, endian = 'little');
  writeBin(as.integer(c(hdr$minx, hdr$miny, hdr$maxx, hdr$maxy)), fh, size = 2L, endian = 'little');
  writeBin(as.integer(c(hdr$hres, hdr$vres)), fh, size = 2L, endian = 'little');
  writeBin(as.integer(hdr$ega_palette), fh, size = 1L, endian = 'little');   # 48 bytes
  writeBin(as.integer(0L), fh, size = 1L, endian = 'little');    # reserved1
  writeBin(as.integer(hdr$num_channels), fh, size = 1L, endian = 'little');
  writeBin(as.integer(hdr$bytes_per_channels_line), fh, size = 2L, endian = 'little');
  writeBin(as.integer(hdr$palette_mode), fh, size = 2L, endian = 'little');
  writeBin(as.integer(c(hdr$screen_h, hdr$screen_v)), fh, size = 2L, endian = 'little');
  writeBin(rep(as.integer(0L), 54), fh, size = 1L, endian = 'little');   # reserved2
}


#' @title Write a PCX image to a file.
#'
#' @description Write a PCX image to a file, either from a \code{pcx} instance
#'   (as returned by \code{\link{read.pcx}}), or from a raw image array. The
#'   image is written with PCX run length encoding.
#'
#' @param x a \code{pcx} instance, or a numeric array of dimensions
#'   \code{width} x \code{height} x \code{channels} (values 0-255) representing
#'   the pixel data of the image.
#'
#' @param filepath character string, the path of the output file.
#'
#' @param palette optional. Only used when \code{x} is a raw array with a single
#'   channel. Either an integer matrix with one row per palette index and 3 (or
#'   4) columns (R, G, B, values 0-255), or a character vector of hex colors.
#'   The number of palette rows determines the bits per pixel (256 -> 8 bpp).
#'   For a \code{pcx} instance, the palette stored in the object is used
#'   instead.
#'
#' @param ... not used.
#'
#' @return the \code{filepath}, invisibly.
#'
#' @examples
#' \dontrun{
#'    pcxf = '~/data/q2_pak0_extracted/models/items/quaddama/skin.pcx';
#'    pcx = read.pcx(pcxf);
#'    write.pcx(pcx, '~/myimage.pcx');
#' }
#'
#' @export
write.pcx <- function(x, filepath, palette = NULL, ...) {
  if(! is.character(filepath) || length(filepath) != 1L) {
    stop("Parameter 'filepath' must be a character string.");
  }

  # --- Extract the logical image (data, dimensions, palette) ----------------
  if(inherits(x, 'pcx')) {
    hdr = x$header;
    width = hdr$width;
    height = hdr$height;
    data = x$data;
    num_channels = hdr$num_channels;
    bitpix = hdr$bitpix;
    pal = x$palette_rgb;                 # NULL for CGA/EGA indexed images.
    version = hdr$paintbrush_version;
    if(is.null(version) || is.na(version)) { version = 5L; }
    hres = hdr$res_horizontal; if(is.null(hres) || is.na(hres)) { hres = 0L; }
    vres = hdr$res_vertical;   if(is.null(vres) || is.na(vres)) { vres = 0L; }
    palette_mode = hdr$palette_mode;
    if(is.null(palette_mode) || is.na(palette_mode)) { palette_mode = 1L; }
    ega_palette = hdr$ega_palette;
    if(length(ega_palette) != 48L) { ega_palette = rep(0L, 48); }
  } else if(is.array(x) || is.matrix(x)) {
    dims = dim(x);
    if(length(dims) == 2L) { dims = c(dims, 1L); }
    width = dims[1L];
    height = dims[2L];
    num_channels = dims[3L];
    data = array(as.integer(x), dim = dims);
    if(any(data < 0L | data > 255L, na.rm = TRUE)) {
      stop("Pixel data must contain only values in range 0-255.");
    }
    pal = NULL;
    if(! is.null(palette)) {
      if(num_channels != 1L) {
        stop("A palette was given, but the image has more than one channel (it is not indexed).");
      }
      if(is.character(palette)) {
        palette = t(grDevices::col2rgb(palette));
      }
      pal = as.matrix(palette)[, 1:3, drop = FALSE];
      storage.mode(pal) = "integer";
      if(any(pal < 0L | pal > 255L)) {
        stop("Palette colors must contain only values in range 0-255.");
      }
      n_colors = nrow(pal);
      bitpix = if(n_colors <= 2L) { 1L } else if(n_colors <= 4L) { 2L } else if(n_colors <= 16L) { 4L } else { 8L };
      if(bitpix != 8L) {
        stop("Writing indexed images with less than 256 colors (CGA/EGA, bitpix < 8) is not implemented yet.");
      }
      version = 5L;
      palette_mode = 1L;
      ega_palette = rep(0L, 48);
    } else {
      if(num_channels == 1L) {
        bitpix = 8L;    # grayscale.
        version = 5L;
        palette_mode = 2L;
        ega_palette = rep(0L, 48);
      } else if(num_channels == 3L) {
        bitpix = 8L;    # truecolor RGB.
        version = 5L;
        palette_mode = 1L;
        ega_palette = rep(0L, 48);
      } else {
        stop(sprintf("Unsupported number of channels: %d (expected 1 or 3).", num_channels));
      }
    }
    hres = 0L;
    vres = 0L;
  } else {
    stop("Parameter 'x' must be a pcx instance or a numeric array.");
  }

  if(bitpix != 8L) {
    stop(sprintf("Writing images with %d bits per pixel is not implemented yet (only 8 bpp).", bitpix));
  }
  if(! is.array(data)) { data = array(data, dim = c(width, height, num_channels)); }
  if(any(data < 0L | data > 255L, na.rm = TRUE)) {
    stop("Pixel data must contain only values in range 0-255.");
  }

  # PCX scanlines are padded to an even number of bytes per channel.
  bytes_per_channels_line = width + (width %% 2L);

  header = list(
    'version' = version,
    'bitpix' = bitpix,
    'minx' = 0L,
    'miny' = 0L,
    'maxx' = as.integer(width - 1L),
    'maxy' = as.integer(height - 1L),
    'hres' = hres,
    'vres' = vres,
    'ega_palette' = ega_palette,
    'num_channels' = as.integer(num_channels),
    'bytes_per_channels_line' = as.integer(bytes_per_channels_line),
    'palette_mode' = palette_mode,
    'screen_h' = 0L,
    'screen_v' = 0L
  );

  # --- Write the file -------------------------------------------------------
  fh = file(filepath, "wb");
  on.exit({ close(fh) });

  pcx.write.header(fh, header);

  padding = rep(0L, bytes_per_channels_line - width);
  for(y in 1:height) {
    for(channel in 1:num_channels) {
      line = as.integer(data[1:width, y, channel]);
      encoded = pcx.encode.rle(c(line, padding));
      writeBin(as.integer(encoded), fh, size = 1L, endian = 'little');
    }
  }

  # Indexed 256 color images store the palette after the pixel data, prefixed
  # with a marker byte of value 12 (0x0C).
  is_indexed_256 = (num_channels == 1L && bitpix == 8L && ! is.null(pal));
  if(is_indexed_256) {
    pal_full = matrix(0L, 256L, 3L);
    n_pal_rows = min(nrow(pal), 256L);
    pal_full[1:n_pal_rows, ] = pal[1:n_pal_rows, , drop = FALSE];
    writeBin(as.integer(12L), fh, size = 1L, endian = 'little');
    writeBin(as.integer(as.vector(t(pal_full))), fh, size = 1L, endian = 'little');
  }

  return(invisible(filepath));
}
