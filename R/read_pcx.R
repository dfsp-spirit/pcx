
#' @title Read bitmap file in PCX format.
#'
#' @param filepath character string, path to the file including extension
#'
#' @param hdr logical, whether to return full list with header
#'
#' @param hdr_only logical, whether to read only the header
#'
#' @return array with color data, or pcx instance (named list) if `hdr` is `TRUE`
#'
#' @examples
#' \dontrun{
#'    pcxf = '~/data/q2_pak0_extracted/models/items/quaddama/skin.pcx';
#'    pcx = read.pcx(pcxf);
#'    plot(pcx);   # show the image using the built-in plot method
#'    # show palette:
#'    plot(1:256, col=rgb(pcx$palette, maxColorValue = 255));
#' }
#'
#' @export
read.pcx <- function(filepath, hdr = TRUE, hdr_only = FALSE) {
  fh = file(filepath, "rb");
  on.exit({ close(fh) });

  endian = 'little';

  pcx = list();
  header = list();

  header$ident = readBin(fh, integer(), n = 1, size = 1, endian = endian);
  if(header$ident != 10L) {
    stop("File not in PCX format.");
  }

  header$paintbrush_version = readBin(fh, integer(), n = 1, size = 1, endian = endian);
  header$encoding_type = readBin(fh, integer(), n = 1, size = 1, endian = endian); # 0 = none, 1 = runlength enc.
  header$bitpix = readBin(fh, integer(), n = 1, size = 1, endian = endian); # bits per pixel, defines number of possible colors in image. 1 = 2, 2 = 4, 4 = 16, 8 = 256.

  header$minx = readBin(fh, integer(), n = 1, size = 2, endian = endian);
  header$miny = readBin(fh, integer(), n = 1, size = 2, endian = endian);
  header$maxx = readBin(fh, integer(), n = 1, size = 2, endian = endian);
  header$maxy = readBin(fh, integer(), n = 1, size = 2, endian = endian);
  header$res_horizontal = readBin(fh, integer(), n = 1, size = 2, endian = endian); # DPI
  header$res_vertical = readBin(fh, integer(), n = 1, size = 2, endian = endian); # DPI
  header$ega_palette = readBin(fh, integer(), n = 16 * 3L, size = 1, endian = endian, signed = FALSE); # the EGA palette, used for 16-color images (pitpix = 3).
  header$reserved1 = readBin(fh, integer(), n = 1, size = 1, endian = endian);
  header$num_channels = readBin(fh, integer(), n = 1, size = 1, endian = endian);
  header$bytes_per_channels_line = readBin(fh, integer(), n = 1, size = 2, endian = endian);
  header$palette_mode = readBin(fh, integer(), n = 1, size = 2, endian = endian); # 1 = color/monochrome, 2=grayscale

  # The next 2 fields are only present for later format versions (paintbrush_version >= 4). In earlier versions, the reserved2 field is 4 bytes longer. Check whether they make sense before using them.
  header$screen_size_horizontal = readBin(fh, integer(), n = 1, size = 2, endian = endian); # horizontal screen resolution of source system
  header$screen_size_vertical = readBin(fh, integer(), n = 1, size = 2, endian = endian); # vertical
  header$reserved2 = readBin(fh, integer(), n = 54, size = 1, endian = endian);

  img_width = header$maxx - header$minx + 1L;
  img_height = header$maxy - header$miny + 1L;

  header$width = img_width;
  header$height = img_height;
  header$derived = list();

  #cat(sprintf("img_dim = %d x %d\n", img_width, img_height));
  class(header) = c(class(header), 'pcxheader');

  guessed_graphics_mode = guess.graphics.mode(header);
  bytes_per_scan_line = header$bytes_per_channels_line * header$num_channels;

  # The raw decoded scanline data is stored per byte. For 8 bits per pixel there
  # is one byte per pixel; for 1/2/4 bits per pixel, several pixels are packed
  # into each byte (8 / bitpix pixels per byte). The dimensions below are in bytes.
  img_data = array(NA_integer_, dim = c(header$bytes_per_channels_line, img_height, header$num_channels));

  # The following is the length of an UNENCODED scanline in bytes:
  scan_line_num_bytes = bytes_per_scan_line;

  bb = 8L;  # padding setting: the byte block size, lines are padded to be a multiple of the bb.
  scanline_padding_size = (scan_line_num_bytes * (bb / header$bitpix)) - img_width;
  header$derived$scanline_padding_size = scanline_padding_size;
  header$derived$guessed_graphics_mode = guessed_graphics_mode;

  #cat(sprintf("'%s': bitpix = %d,  scanline_padding_size = %d\n", filepath, header$bitpix, scanline_padding_size));
  #if(scanline_padding_size != 0L) {
  #  cat(sprintf("'%s': scan_line_num_bytes = %d,  img_width = %d\n", filepath, scan_line_num_bytes, img_width));
  #}

  if(hdr_only) {
    return(header);
  }

  pcx$header = header;
  seek(fh, where = 128L, origin = "start");

  num_zero_repeats_total = 0L;
  num_skipped_padding_total = 0L;
  num_bytes_read_per_line = c();
  num_bytes_expanded_per_line = c();


  # Read and decompress color data
  for(scanline_index in 1:img_height) {
    row_pixel_index = 1L;              # byte position within the current channel plane.
    channel_index = 1L;                # current channel plane (1..num_channels).
    bytes_read_this_line = 0L;         # bytes read from the file for this scanline.
    bytes_expanded_this_channel = 0L;  # bytes expanded for the current channel plane.
    bytes_expanded_this_line = 0L;     # total bytes expanded for this scanline.
    num_skipped_padding = 0L;          # padding bytes encountered for this scanline.

    while(bytes_expanded_this_line < bytes_per_scan_line) {

      raw_value = readBin(fh, integer(), n = 1L, size = 1L, signed = FALSE);
      bytes_read_this_line = bytes_read_this_line + 1L;
      if(length(raw_value) < 1L) {
        cat(sprintf("Reached end of file, but expected more data at byte %d of %d [channel %d of %d, line %d of %d].\n", bytes_read_this_line, header$bytes_per_channels_line, channel_index, header$num_channels, scanline_index, img_height));
        break; # last line may be shorter.
      }

      if(raw_value > 192L) { # repeat
        repeat_times = raw_value - 192L;
        repeat_color = readBin(fh, integer(), n = 1L, size = 1L, signed = FALSE);
        bytes_read_this_line = bytes_read_this_line + 1L;
      } else {
        repeat_times = 1L;
        repeat_color = raw_value;
      }

      if(length(repeat_color) < 1L) {
        cat(sprintf("Reached end of file, but expected repeat color at byte %d of %d [channel %d of %d, line %d of %d].\n", bytes_read_this_line, header$bytes_per_channels_line, channel_index, header$num_channels, scanline_index, img_height));
        break;  # last line may be shorter than bytes_per_channels_line
      }

      # Expand the run into the byte-level scanline data. Every expanded byte
      # counts towards the total scanline size, including 8 bpp padding bytes.
      for(l in 1:repeat_times) {
        if(bytes_expanded_this_line >= bytes_per_scan_line) {
          break;   # safety: do not expand beyond the expected scanline size.
        }
        if(row_pixel_index <= header$bytes_per_channels_line) {
          if(header$bitpix == 8L && row_pixel_index > img_width) {
            num_skipped_padding = num_skipped_padding + 1L;   # 8 bpp padding byte.
          }
          img_data[row_pixel_index, scanline_index, channel_index] = repeat_color;
        }
        row_pixel_index = row_pixel_index + 1L;
        bytes_expanded_this_channel = bytes_expanded_this_channel + 1L;
        bytes_expanded_this_line = bytes_expanded_this_line + 1L;

        if(bytes_expanded_this_channel == header$bytes_per_channels_line) {
          # This channel plane of the scanline is complete; move to the next one.
          # The pixel index is reset, as each channel plane starts at the first pixel.
          channel_index = channel_index + 1L;
          row_pixel_index = 1L;
          bytes_expanded_this_channel = 0L;
        }
      }
    }
    num_skipped_padding_total = num_skipped_padding_total + num_skipped_padding;
    num_bytes_read_per_line = c(num_bytes_read_per_line, bytes_read_this_line);
    num_bytes_expanded_per_line = c(num_bytes_expanded_per_line, bytes_expanded_this_line);
  }

  pcx$header$debug = list("num_skipped_padding_total"=num_skipped_padding_total, 'num_bytes_read_per_line'=num_bytes_read_per_line, 'num_bytes_expanded_per_line'=num_bytes_expanded_per_line, 'num_zero_repeats_total'=num_zero_repeats_total);

  is_indexed = is.pcx.indexed(pcx$header);
  guessed_graphics_mode = guess.graphics.mode(pcx$header);

  # Unpack the raw bytes to per-pixel values. For 8 bpp each byte is one pixel;
  # for 1/2/4 bpp, several pixels are packed into each byte.
  img_data_bitpix = pcx.unpack.pixels(img_data, bitpix = pcx$header$bitpix, width = img_width, height = img_height, num_channels = header$num_channels);

  # check for VGA palette at end of file
  if(is_indexed && guessed_graphics_mode == 'VGA') {
    seek(fh, where = -(768L +1L), origin = "end");
    palette_check = readBin(fh, integer(), n = 1L, size = 1L);
    if(palette_check == 12L) {
      pcx$header$has_palette_at_end = TRUE;
      palette = array(rep(0L, (256 * 4L)), dim = c(256L, 4L));
      for(i in 1:256) {
        for(j in 1:3) {  # the 4th entry is 'reserved', it is NOT to be read from the file.
          palette[i,j] = readBin(fh, integer(), n = 1L, size = 1L, signed = FALSE);
        }
      }
      pcx$palette = palette;
      pcx$palette_rgb = palette[,1:3];

      # Apply the palette: map each pixel's 0-based index to its RGB color.
      pcx$colors = pcx.apply.palette(img_data_bitpix, pcx$palette_rgb, width = img_width, height = img_height);
    } else {
      pcx$header$has_palette_at_end = FALSE;
      # Indexed image without a palette stored at the end: fall back to the
      # raw pixel values.
      pcx$colors = img_data_bitpix;
    }
  }

  # This is no indexed VGA image, but we may need to apply the CGA/EGA palette from the header.
  if(is_indexed && guessed_graphics_mode %in% c('CGA', 'EGA')) {
    cat(sprintf("Computing header CGA/EGA palette for indexed non-VGA image (guessed: %s).\n", guessed_graphics_mode));

    palette = compute.header.palette.colors(pcx$header, gfx_mode = guessed_graphics_mode, raw_image_data = img_data_bitpix);
    if(! is.null(palette)) {
      # Normalize the palette to one row per color; it may be returned as
      # 3 (RGB channels) x n (colors).
      if(nrow(palette) == 3L && ncol(palette) != 3L) {
        palette = t(palette);
      }
      pcx$colors = pcx.apply.palette(img_data_bitpix, palette, width = img_width, height = img_height);
    }
  }

  if(! is_indexed) {
    pcx$colors = img_data_bitpix;
  }

  pcx$data = img_data;
  class(pcx) = c(class(pcx), 'pcx');
  return(pcx);
}




#' @title Compute the colors for the CGA/EGA palette from the header.
#'
#' @param pcxheader a PCX header instance
#'
#' @param gfx_mode the graphics mode, one of 'CGA', 'EGA', or 'AUTO' to guess the mode from the data.
#'
#' @param raw_image_data the raw image data as stored in the file, decoded (extracted from the RLE) but without further modification like application of a palette, optional. Can be used to check the validity of the computed palette if given.
#'
#' @return integer matrix, the palette colors.
#' @export
compute.header.palette.colors <- function(pcxheader, gfx_mode = 'AUTO', raw_image_data = NULL) {

  if(! gfx_mode %in% c('AUTO', 'CGA', 'EGA')) {
    stop("Parameter 'gfx_mode' must be one of 'AUTO', 'CGA', or 'EGA'.");
  }
  if(gfx_mode == 'AUTO') {
    gfx_mode = guess.graphics.mode(pcxheader);
  }
  if(! gfx_mode %in% c('CGA', 'EGA')) {
    warning(sprintf("The PCX image seems to use %s mode, cannot use header CGA/EGA palette.\n", gfx_mode));
    return(NULL);
  }

  ega = ega.palette.default16();
  cga_palette0_dark_ega_indices = c(1L, 4L, 6L, 8L);      # black, cyan, magenta, light gray.
  cga_palette0_bright_ega_indices = c(1L, 4L, 6L, 16L);   # black, cyan, magenta, white.
  cga_palette1_dark_ega_indices = c(1L, 3L, 5L, 7L);      # black, green, red, yellow.
  cga_palette1_bright_ega_indices = c(1L, 3L, 5L, 15L);   # black, green, red, bright yellow.
  #cga_palette2_dark_ega_indices = c(3L, 4L, 7L);   # unoffical palette 2, currently not used. see colorburst.
  #cga_palette2_bright_ega_indices = c(11L, 12L, 15L);

  if(gfx_mode == 'CGA') {

    # Check whether the image data could be indexed CGA with 4 colors.
    if(! is.null(raw_image_data)) {
      #print(raw_image_data);
      if(max(raw_image_data, na.rm = TRUE) >= 4L) {
        warning(sprintf("Raw image data contains max value '%d', it does not look like an indexed CGA image: expected max value 4.\n", max(raw_image_data, na.rm = TRUE)));
      }
    }

    # Prefer the palette stored in the header's ega_palette field: it contains
    # one RGB triplet per color (2^bitpix colors). Some encoders leave it empty
    # and rely on the CGA mode bits instead, so fall back to the derived palette
    # in that case.
    num_colors = as.integer(2L ** pcxheader$bitpix);   # 2 or 4 for CGA.
    if(any(pcxheader$ega_palette[1:(num_colors * 3L)] != 0L)) {
      return(matrix(pcxheader$ega_palette[1:(num_colors * 3L)], ncol = 3L, byrow = TRUE));
    }

    # The upper 4 bits of the first byte define the palette background color (its first color).
    # The integer value represented by them is an index into the default EGA palette. The other 2 bytes of
    # the first triplet are ignored.
    background_color_bytes = pcxheader$ega_palette[1:3];
    default_ega_palette_index = bitwShiftR(background_color_bytes[1], 4L);
    palette_background_color = ega.palette.default16()$colors[, default_ega_palette_index];
    num_colors_max = (2 * pcxheader$num_channels) ** pcxheader$bitpix;
    if(num_colors_max == 2L) {
      return(cbind(palette_background_color, c(ega.palette.default16()$colors[, 1L]))); # set 2nd color to black.
    } else { # 4 color mode.
      if(pcxheader$palette_mode > 0L) {
        # file uses the old way of setting status bits.
        status_byte = pcxheader$ega_palette[4];
        #bit_colorburst = as.integer(intToBits(status_byte)[8]);  # we ignore colorburst, see references.
        bit_palette = as.integer(intToBits(status_byte)[7]);
        bit_intensity = as.integer(intToBits(status_byte)[6]);
        if(bit_palette == 0L) {
         # use palette 0
          if(bit_intensity == 1L) {
            return(ega$colors[,cga_palette0_bright_ega_indices]);
          } else {
            return(ega$colors[,cga_palette0_dark_ega_indices]);
          }
        } else { # use palette 1
          if(bit_intensity == 1L) {
            return(ega$colors[,cga_palette1_bright_ega_indices]);

          } else {
            return(ega$colors[,cga_palette1_dark_ega_indices]);
          }
        }
      } else {
        # the file uses the new way
        byte_2nd_entry_green = pcxheader$ega_palette[5];
        byte_2nd_entry_blue = pcxheader$ega_palette[6];
        if(byte_2nd_entry_green > byte_2nd_entry_blue) {
          if(byte_2nd_entry_green > 200) {
            bit_intensity = 1L;
            return(ega$colors[,cga_palette0_bright_ega_indices]);
          } else {
            bit_intensity = 0L;
            return(ega$colors[,cga_palette0_dark_ega_indices]);
          }
        } else {
          if(byte_2nd_entry_green > 200) {
            bit_intensity = 1L;
            return(ega$colors[,cga_palette1_bright_ega_indices]);
          } else {
            bit_intensity = 0L;
            return(ega$colors[,cga_palette1_dark_ega_indices]);
          }
        }
      }
    }
  } else if(gfx_mode == 'EGA') {

    # Check whether the image data could be indexed EGA with 16 colors.
    if(! is.null(raw_image_data)) {
      if(max(raw_image_data, na.rm = TRUE) >= 16L) {
        warning(sprintf("Raw image data contain max value %d, does not look like an indexed EGA image: expected max value 15.\n", max(raw_image_data, na.rm = TRUE)));
      }
    }

    if(pcxheader$paintbrush_version %in% c(0L, 3L)) {
      return(ega.palette.default16()$colors);
    } else {
      # read palette from header.
      if(pcxheader$bitpix == 4L) {
        return(matrix(pcxheader$ega_palette[1:(16*3)], ncol=3, byrow=TRUE));
      } else if(pcxheader$bitpix == 3L) {
        return(matrix(pcxheader$ega_palette[1:(8*3)], ncol=3, byrow=TRUE));
      } else {
        warning(sprintf("Cannot interprete EGA palette for image with %d bits per pixel (expected 3 or 4).\n", pcxheader$bitpix));
        return(NULL);
      }
    }
  }
}


#' @title S3 print function for pcx header.
#'
#' @param x a pcx.header instance.
#'
#' @param ... extra args, not used.
#'
#' @export
print.pcxheader <- function(x, ...) {
  pcx = list('data' = NULL, 'header'=x);
  class(pcx) = c(class(pcx), 'pcx');
  print(pcx);
}


#' @title Convert a pcx image to a raster object for plotting.
#'
#' @description Convert a pcx image to a base R \code{raster} object (a matrix of colors)
#'   for plotting with \code{plot} / \code{plot.raster} or \code{rasterImage}, without
#'   requiring any additional packages.
#'
#' @param x a pcx instance.
#'
#' @return a \code{raster} object (matrix of colors) representing the image, with
#'   \code{height} rows and \code{width} columns.
#'
#' @noRd
#' @importFrom grDevices as.raster rgb
pcx.as.raster <- function(x) {
  if(! inherits(x, 'pcx')) {
    stop("Parameter 'x' must be a pcx instance.");
  }
  colors = x$colors;
  if(is.null(colors)) {
    stop("The pcx object has no color data ('colors') to plot.");
  }
  height = x$header$height;
  if(length(dim(colors)) == 3L) {
    if(dim(colors)[3] >= 3L) {
      # RGB(A): reshape width x height x channels to height x width x 3, scale to 0..1.
      rgb_arr = aperm(colors[,,1:3, drop = FALSE], c(2L, 1L, 3L)) / 255.;
      return(grDevices::as.raster(rgb_arr));
    } else {
      # single channel
      gray_mat = matrix(drop(colors), nrow = height, byrow = TRUE) / 255.;
      return(grDevices::as.raster(gray_mat));
    }
  } else {
    # e.g. 1 bit per pixel images: data is a vector of 0/1 values.
    gray_mat = matrix(colors, nrow = height, byrow = TRUE) / max(colors, na.rm = TRUE);
    return(grDevices::as.raster(gray_mat));
  }
}


#' @title S3 plot function for pcx image.
#'
#' @param x a pcx instance.
#'
#' @param ... extra args, passed to \code{plot.raster}.
#'
#' @export
#' @importFrom graphics plot
plot.pcx <- function(x, ...) {
  raster_obj = pcx.as.raster(x);
  old_mar = graphics::par("mar");
  graphics::par(mar = c(0, 0, 0, 0));   # plot the image full-bleed, without margins.
  on.exit(graphics::par(mar = old_mar));
  graphics::plot(raster_obj, interpolate = FALSE, ...);
}


#' @title Determine from PCX header whether the image is indexed, i.e., whether it uses a fixed palette.
#'
#' @param pcxheader a PCX header instance
#'
#' @return logical, whether the image is indexed.
#'
#' @keywords internal
is.pcx.indexed <- function(pcxheader) {
  is_indexed = FALSE;
  if(pcxheader$num_channels == 1L) {
    if(pcxheader$bitpix %in% c(2L, 4L, 8L)) {
      is_indexed = TRUE;
    }
  }
  return(is_indexed);
}


#' @title S3 print function for pcx image.
#'
#' @param x a pcx instance.
#'
#' @param ... extra args, not used.
#'
#' @export
print.pcx <- function(x, ...) {
  cat(sprintf("%d-bit PCX bitmap image, dimension %d x %d pixels, %d channels. Format version %d.\n", (x$header$num_channels * x$header$bitpix), x$header$width, x$header$height, x$header$num_channels, x$header$paintbrush_version));

  str_encoding_type = "INVALID";
  if(x$header$encoding_type == 1L) {
    str_encoding_type = 'Runlength';
  } else if(x$header$encoding_type == 2L) {
    str_encoding_type = 'No';
  }

  is_indexed = is.pcx.indexed(x$header);
  num_colors_max = (2 * x$header$num_channels) ** x$header$bitpix;
  guessed_graphics_mode = guess.graphics.mode(x$header);

  if(is_indexed) {
    if(x$header$palette_mode == 1L) {
      str_palette_mode = "color/monochrome";
    } else if(x$header$palette_mode == 2L) {
      str_palette_mode = "grayscale";
    } else {
      str_palette_mode = "unspecified";
    }
    cat(sprintf("Indexed with %s palette type: %d different colors possible, assuming %s mode. %s encoding.\n", str_palette_mode, num_colors_max, guessed_graphics_mode, str_encoding_type));
  } else {
    cat(sprintf("Not indexed: %d different colors possible, assuming %s mode. %s encoding.\n", num_colors_max, guessed_graphics_mode, str_encoding_type));
  }
}


#' @title Guess graphics mode from header.
#'
#' @param pcxheader PCX header instance
#'
#' @return one of 'CGA', 'EGA', or 'VGA'.
#'
#' @keywords internal
guess.graphics.mode <- function(pcxheader, raw_image_data = NULL) {
  num_colors_max = (2 * pcxheader$num_channels) ** pcxheader$bitpix;

  max_raw_image_data_value = NULL;
  if(! is.null(raw_image_data)) {
    max_raw_image_data_value = max(raw_image_data, na.rm = TRUE);
  }

  if(pcxheader$bitpix < 8L) {
    if(num_colors_max %in% c(2L, 4L)) {
      guessed_graphics_mode = 'CGA';
    } else if(num_colors_max %in% c(8L, 16L)) {
      guessed_graphics_mode = 'EGA';
    } else {
      warning(sprintf("Detected image with %d bits per pixel per channel, %d channels and %d colors max. Guessing EGA mode.\n", pcxheader$bitpix, pcxheader$num_channels, num_colors_max));
      guessed_graphics_mode = 'EGA';
    }
  } else { # bitpix >= 8
    guessed_graphics_mode = 'VGA';
    if(num_colors_max < 256L) {
      warning(sprintf("Detected image with %d bits per pixel per channel, %d channels and %d colors max. Guessing VGA mode.\n", pcxheader$bitpix, pcxheader$num_channels, num_colors_max));
    }
  }
  return(guessed_graphics_mode);
}


#' @title Get default 16 colors 6-bit EGA palette.
#'
#' @return named list with entries (1) `info`: data.frame with entries `index`, `color_names`, and `color_code_decimal` and (2) `colors`: 16x3 integer matrix representing RGB colors, in range 0-255.
#'
#' @note EGA allowed one to create palettes by selecting 16 colors out of 64 possible ones. This is the default palette, see the \code{info$color_code_decimal} field to see which of the 64 colors were selected.
#'
#' @keywords internal
#' @importFrom grDevices col2rgb
ega.palette.default16 <- function() {
  color_names = c('black', 'blue', 'green', 'cyan', 'red', 'magenta', 'yellow', 'light gray',
                  'dark gray', 'bright blue', 'bright green', 'bright cyan', 'bright red', 'bright magenta', 'bright yellow', 'white');
  color_code_decimal = c(0L, 1L, 2L, 3L, 4L, 5L, 20L, 7L,
                         56L, 57L, 58L, 59L, 60L, 61L, 62L, 63L);
  info_df = data.frame('index' = seq.int(0, 15), 'name' = color_names, 'color_code_decimal' = color_code_decimal);

  col_matrix = grDevices::col2rgb(c('#000000', '#0000AA', '#00AA00', '#00AAAA', '#AA0000', '#AA00AA', '#AA5500', '#AAAAAA',
                         '#555555', '#AAAAFF', '#55FF55', '#55FFFF', '#FF55FF', '#FF5555', '#FFFF55', '#FFFFFF'));

  return(list('info' = info_df, 'colors' = col_matrix));
}

