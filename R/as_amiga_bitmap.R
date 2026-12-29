#' Coerce Objects to an Amiga Bitmap
#' @param x Object to convert (`raster`, color matrix, `amiga_bitmap`, or `amiga_iff_ilbm`).
#' @param ... Additional arguments passed to S3 methods.
#' @return An `amiga_bitmap` S3 object.
#' @export
as_amiga_bitmap <- function(x, ...) UseMethod("as_amiga_bitmap")

#' @rdname as_amiga_bitmap
#' @export
as_amiga_bitmap.amiga_bitmap <- function(x, ...) x

#' @rdname as_amiga_bitmap
#' @export
as_amiga_bitmap.amiga_iff_ilbm <- function(x, ...) {
  rows <- chunk_map(x)
  hit <- rows$node_id[rows$chunk_type == "BODY" & rows$field_name == "Data"]
  if (length(hit) == 0L) stop("No BODY chunk found in ILBM object.", call. = FALSE)
  interpret(x, hit[1L])
}

#' Convert a Raster or Color Matrix to an Amiga Bitmap
#'
#' @param x A `raster` object (`grDevices::as.raster()`) or matrix of R color strings.
#' @param depth Integer bitplane depth (`1`–`8`, or `24` for `"direct"`).
#' @param mode Character display mode: `"indexed"`, `"ehb"`, `"ham6"`,
#'   `"ham8"`, or `"direct"`.
#' @param palette Optional character vector of hex colors. If `NULL`, an optimal
#'   palette is generated automatically.
#' @param dither Error-diffusion dithering kernel: `"none"`, `"floyd-steinberg"`,
#'   `"jjn"`, `"stucki"`, `"atkinson"`, `"burkes"`, `"sierra"`,
#'   `"two-row-sierra"`, or `"sierra-lite"`.
#' @param color_bits Hardware color precision (`12L` or `24L`).
#' @param background Background color used to flatten semi-transparent pixels.
#' @param pixel_aspect Target pixel height-to-width ratio (default `1.0`).
#' @param rescale Logical; if `TRUE` and `pixel_aspect != 1`, resample rows by
#'   `1 / pixel_aspect` so the image keeps its visual proportions.
#' @param quantizer TODO.
#' @param metric Perceptual color distance metric (default `"lab"` TODO options).
#' @param weight_power Frequency weighting exponent in `[0, 1]` for quantization.
#' @param compression Character compression flag stored on the bitmap (`"none"` or `"byterun1"`).
#' @return An `amiga_bitmap` S3 object.
#' @rdname as_amiga_bitmap
#' @export
as_amiga_bitmap.default <- function(x,
                            depth = 4L,
                            mode = c("indexed", "ehb", "ham6", "ham8", "direct"),
                            palette = NULL,
                            dither = c("none", "floyd-steinberg", "jjn", "stucki",
                                       "atkinson", "burkes", "sierra",
                                       "two-row-sierra", "sierra-lite"),
                            color_bits = 12L,
                            background = "#000000",
                            pixel_aspect = 1.0,
                            rescale = FALSE,
                            quantizer = c("auto", "median-cut", "kmeans", "ham-kmeans"),
                            metric = c("sqrt-rgb", "lab", "rgb"),
                            weight_power = 0,
                            compression = c("none", "byterun1"),
                            ...) {
  mode        <- match.arg(mode)
  dither      <- match.arg(dither)
  metric      <- match.arg(metric)
  quantizer   <- match.arg(quantizer)
  compression <- match.arg(compression)
  
  mat <- if (inherits(x, "raster")) {
    as.matrix(x)
  } else  {
    as.matrix(grDevices::as.raster(x))
  }
  if (isTRUE(rescale) && !isTRUE(all.equal(pixel_aspect, 1.0))) {
    new_h <- max(1L, as.integer(round(nrow(mat) / pixel_aspect)))
    row_idx <- as.integer(round(seq(1, nrow(mat), length.out = new_h)))
    mat <- mat[row_idx, , drop = FALSE]
  }
  
  rgba  <- grDevices::col2rgb(as.vector(mat), alpha = TRUE)
  bg    <- grDevices::col2rgb(background)[, 1L]
  alpha <- rgba[4L, ] / 255.0
  
  r <- as.integer(round(rgba[1L, ] * alpha + bg[1L] * (1.0 - alpha)))
  g <- as.integer(round(rgba[2L, ] * alpha + bg[2L] * (1.0 - alpha)))
  b <- as.integer(round(rgba[3L, ] * alpha + bg[3L] * (1.0 - alpha)))
  
  rgb_mat <- matrix(
    bitwOr(bitwOr(bitwShiftL(r, 16L), bitwShiftL(g, 8L)), b),
    nrow = nrow(mat), ncol = ncol(mat)
  )
  
  pal_arg <- if (is.null(palette)) {
    character(0)
  } else {
    rgb_p <- grDevices::col2rgb(palette)
    sprintf("#%02X%02X%02X", rgb_p[1L, ], rgb_p[2L, ], rgb_p[3L, ])
  }
  
  enc <- cpp_encode_bitmap(
    rgb_mat      = rgb_mat,
    mode         = mode,
    depth        = as.integer(depth),
    palette      = pal_arg,
    dither       = dither,
    color_bits   = as.integer(color_bits),
    quantizer    = quantizer,
    metric       = metric,
    weight_power = as.numeric(weight_power)
  )
  
  out_depth <- switch(mode, ham6 = 6L, ham8 = 8L, ehb = 6L, direct = 24L, as.integer(depth))
  new_amiga_bitmap(
    data         = enc$data,
    depth        = out_depth,
    mode         = mode,
    palette      = enc$palette,
    pixel_aspect = as.numeric(pixel_aspect),
    compression  = compression
  )
}


#' Quantize Colors from a Raster or Color Matrix
#'
#' Generates an optimal Amiga color palette using perceptual Median-Cut
#' clustering in CIELAB space, snapped to OCS/ECS 12-bit (`0x0RGB`) or
#' AGA 24-bit precision.
#'
#' @param x A `raster` object (`grDevices::as.raster()`) or a matrix/vector of
#'   R color strings.
#' @param n_colors Integer target number of palette colors (e.g., `4`, `16`, `32`).
#' @param color_bits Hardware color precision: `12L` (OCS/ECS 4-bit/channel,
#'   default) or `24L` (AGA 8-bit/channel).
#' @param quantizer TODO
#' @param metric Perceptual color distance metric (currently `"lab"` TODO options).
#' @param background Background color used to composite semi-transparent pixels
#'   before quantization (default `"#000000"`).
#' @param weight_power Frequency weighting exponent in `[0, 1]` for quantization.
#' @return Character vector of hex RGB strings (`"#RRGGBB"`).
#' @export
quantize_palette <- function(x,
                             n_colors = 16L,
                             color_bits = 12L,
                             quantizer = c("median-cut", "kmeans", "ham-kmeans"),
                             metric = c("sqrt-rgb", "lab", "rgb"),
                             background = "#000000",
                             weight_power = 0) {
  metric <- match.arg(metric)
  quantizer <- match.arg(quantizer)
  color_bits <- as.integer(color_bits)
  if (!color_bits %in% c(12L, 24L)) {
    stop("`color_bits` must be 12 or 24.", call. = FALSE)
  }
  if (!is.numeric(weight_power) || length(weight_power) != 1L ||
      is.na(weight_power) || weight_power < 0 || weight_power > 1) {
    stop("`weight_power` must be a single number between 0 and 1.", call. = FALSE)
  }
  
  rgba <- grDevices::col2rgb(as.vector(x), alpha = TRUE)
  bg <- grDevices::col2rgb(background)[, 1L]
  alpha <- rgba[4L, ] / 255.0
  
  r <- as.integer(round(rgba[1L, ] * alpha + bg[1L] * (1.0 - alpha)))
  g <- as.integer(round(rgba[2L, ] * alpha + bg[2L] * (1.0 - alpha)))
  b <- as.integer(round(rgba[3L, ] * alpha + bg[3L] * (1.0 - alpha)))
  
  packed_rgb <- bitwOr(bitwOr(bitwShiftL(r, 16L), bitwShiftL(g, 8L)), b)
  cpp_quantize_palette(packed_rgb, as.integer(n_colors), color_bits, quantizer, metric, weight_power)
}
