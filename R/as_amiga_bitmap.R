#' Quantise Colours from a Raster or Colour Matrix
#'
#' Generates an optimal Amiga colour palette using Median-Cut or
#' k-means clustering, snapped to OCS/ECS 12-bit (0x0RGB) or
#' AGA 24-bit precision.
#'
#' @param x A `raster` object (`grDevices::as.raster()`) or a matrix/vector of
#'   R colour strings.
#' @param n_colours Integer target number of palette colours (e.g., `4`, `16`, `32`).
#' @param colour_bits Hardware colour precision: `12L` (OCS/ECS 4-bit/channel,
#'   default) or `24L` (AGA 8-bit/channel).
#' @param quantiser Character palette quantisation algorithm: `"median-cut"`
#' (default), `"kmeans"`, or `"ham-kmeans"`.
#' @param metric Character colour distance metric used during quantisation and
#'  dithering: "sqrt-rgb"(default),"lab"(CIELAB), or"rgb".
#' @param background Background colour used to composite semi-transparent pixels
#'   before quantisation (default `"#000000"`).
#' @param weight_power Frequency weighting exponent in `[0, 1]` for quantisation.
#' @returns Character vector of hex RGB strings (`"#RRGGBB"`).
#' @examples
#' mat <- matrix(c("#000000", "#FF0000", "#00FF00", "#0000FF"), 2, 2)
#' pal <- quantise_palette(mat, n_colours = 2L)
#' @export
quantise_palette <- function(x,
                             n_colours = 16L,
                             colour_bits = 12L,
                             quantiser = c("median-cut", "kmeans", "ham-kmeans"),
                             metric = c("sqrt-rgb", "lab", "rgb"),
                             background = "#000000",
                             weight_power = 0) {
  metric <- match.arg(metric)
  quantiser <- match.arg(quantiser)
  colour_bits <- as.integer(colour_bits)
  if (!colour_bits %in% c(12L, 24L)) {
    stop("`colour_bits` must be 12 or 24.", call. = FALSE)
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
  cpp_quantise_palette(packed_rgb, as.integer(n_colours), colour_bits, quantiser, metric, weight_power)
}

#' Convert a Raster or Colour Matrix to an Amiga Bitmap
#'
#' @param x Object to convert (`raster`, colour matrix, `amiga_bitmap`, or `amiga_iff_ilbm`).
#' @param depth Integer bitplane depth (`1`–`8`, or `24` for `"direct"`).
#' @param mode Character display mode: `"indexed"`, `"ehb"`, `"ham6"`,
#'   `"ham8"`, or `"direct"`.
#' @param palette Optional character vector of hex colours. If `NULL`, an optimal
#'   palette is generated automatically.
#' @param dither Error-diffusion dithering kernel: `"none"`, `"floyd-steinberg"`,
#'   `"jjn"`, `"stucki"`, `"atkinson"`, `"burkes"`, `"sierra"`,
#'   `"two-row-sierra"`, or `"sierra-lite"`.
#' @inheritParams new_amiga_bitmap
#' @param rescale Logical; if `TRUE` and `pixel_aspect != 1`, resample rows by
#'   `1 / pixel_aspect` so the image keeps its visual proportions.
#' @param quantiser Character palette quantisation algorithm: `"auto"`
#'  (default; selects `"ham-kmeans"` for `"ham6"`/`"ham8"` modes and
#'  `"median-cut"` otherwise),`"median-cut"`, `"kmeans"`, or `"ham-kmeans"`.
#' @inheritParams quantise_palette
#' @returns An `amiga_bitmap` S3 object.
#' @param ... Additional arguments passed to S3 methods.
#' @examples
#' mat <- matrix(c("#000000", "#FF0000", "#00FF00", "#0000FF"), 2, 2)
#' pal <- quantise_palette(mat, n_colours = 2L)
#' bmp <- as_amiga_bitmap(mat, depth = 1L, palette = pal)
#' @include bitmap.R
#' @export
as_amiga_bitmap <- function(x, ...) UseMethod("as_amiga_bitmap")

#' @rdname as_amiga_bitmap
#' @param which Integer index or character field name/path selecting which
#'   embedded `amiga_bitmap` to extract when `x` is an `amiga_raw` object
#'   containing multiple bitmaps (default `1L`).
#' @export
as_amiga_bitmap.amiga_raw <- function(x, which = 1L, ...) {
  cmap <- chunk_map(x)
  bmp_rows <- cmap[cmap$var_interpreter == "amiga_bitmap" & cmap$byte_length > 0L, , drop = FALSE]
  if (nrow(bmp_rows) == 0L) {
    stop(sprintf("Object of class '%s' does not contain an embedded bitmap.", class(x)[1L]), call. = FALSE)
  }
  idx <- as.integer(which)[1L]
  if (is.na(idx) || idx < 1L || idx > nrow(bmp_rows)) {
    stop(sprintf("'which' must be between 1 and %d.", nrow(bmp_rows)), call. = FALSE)
  }
  res <- interpret(x, bmp_rows$node_id[idx])
  if (!inherits(res, "amiga_bitmap")) {
    stop("Extracted field is not an 'amiga_bitmap' object.", call. = FALSE)
  }
  res
}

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

#' @rdname as_amiga_bitmap
#' @export
as_amiga_bitmap.default <- function(x,
                            depth = 4L,
                            mode = c("indexed", "ehb", "ham6", "ham8", "direct"),
                            palette = NULL,
                            dither = c("none", "floyd-steinberg", "jjn", "stucki",
                                       "atkinson", "burkes", "sierra",
                                       "two-row-sierra", "sierra-lite"),
                            pixel_aspect = 1.0,
                            rescale = FALSE,
                            colour_bits = 12L,
                            quantiser = c("auto", "median-cut", "kmeans", "ham-kmeans"),
                            metric = c("sqrt-rgb", "lab", "rgb"),
                            background = "#000000",
                            weight_power = 0,
                            compression = c("none", "byterun1"),
                            ...) {
  mode        <- match.arg(mode)
  dither      <- match.arg(dither)
  metric      <- match.arg(metric)
  quantiser   <- match.arg(quantiser)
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
    colour_bits   = as.integer(colour_bits),
    quantiser    = quantiser,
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
